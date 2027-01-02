package okay.prolog.code

import okay.effects.json.Json
import java.nio.file.{Files, Path}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

/** SYMDEX'S INDEX OF ONE CHECKOUT, over its MCP door on a process's input and output: one question at a time, each with
 * its own answer, one process until `close`. A `Left` is something not found out: never an empty answer */
final class Symdex private (p: Process) extends AutoCloseable:
  private val lines = LinkedBlockingQueue[Option[String]]()
  Checkout.daemon {
    val in = java.io.BufferedReader(java.io.InputStreamReader(p.getInputStream, "UTF-8"))
    try Iterator.continually(in.readLine()).takeWhile(_ != null).foreach(l => lines.put(Some(l)))
    finally lines.put(None)
  }
  // not read, a full pipe would stop it
  Checkout.daemon { p.getErrorStream.readAllBytes(); () }
  private val out = p.getOutputStream
  private var id = 0

  /** the answers to a goal of Datalog over the index, each its names and values */
  def query(goal: String, rules: String = ""): Either[String, Vector[Map[String, String]]] = for
    json <- asked(goal, rules)
    found <- json.field("answers").map(_.list.toVector).toRight(s"symdex: no answers in ${json.render.take(200)}")
    _ <- Either.cond(found.size < Symdex.Limit, (), s"$goal has more than ${Symdex.Limit} answers: ask a narrower one")
  yield found.map { case Json.Obj(fs) => fs.collect { case (n, Json.Str(v)) => n -> v }.toMap; case _ => Map.empty }

  /** the sources edited since they were compiled, all of them: of these the index speaks as they were. An answer with
   * nothing in it names them; `status`, written for a reader, names the first ten */
  def edited: Either[String, Vector[String]] =
    asked("none(M)", "none(M) :- in_module(S, M), not in_module(S, M).")
      .map(_.field("edited").toVector.flatMap(_.list).collect { case Json.Str(f) => f })

  private def asked(goal: String, rules: String): Either[String, Json] = for
    text <- tool("query", Json.obj("goal" -> Json.Str(goal), "rules" -> Json.Str(rules),
      "limit" -> Json.num(Symdex.Limit), "format" -> Json.Str("json")))
    json <- scala.util.Try(Json.fromText(text)).toEither.left.map(_ => s"symdex: ${text.take(200)}")
    _ <- json.field("error").toLeft(()).left.map { case Json.Str(s) => s; case e => e.render }
  yield json

  /** what a tool of symdex writes */
  def tool(name: String, args: Json): Either[String, String] =
    ask("tools/call", Json.obj("name" -> Json.Str(name), "arguments" -> args)).flatMap { r =>
      val text = r.field("content").toList.flatMap(_.list).flatMap(_.field("text"))
        .collect { case Json.Str(t) => t }.mkString("\n")
      Either.cond(!r.field("isError").contains(Json.Bool(true)), text, s"symdex: ${text.take(200)}")
    }

  def close(): Unit = p.destroy()

  private def send(j: Json): Unit = { out.write((j.render + "\n").getBytes("UTF-8")); out.flush() }
  private def ask(method: String, params: Json): Either[String, Json] =
    id += 1
    try
      send(Json.obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.num(id), "method" -> Json.Str(method),
        "params" -> params))
      answer(id, System.nanoTime() + 60_000_000_000L)
    catch case e: java.io.IOException => Left(s"symdex is gone: ${e.getMessage}")
  @annotation.tailrec
  private def answer(id: Int, until: Long): Either[String, Json] =
    lines.poll(math.max(0, until - System.nanoTime()), TimeUnit.NANOSECONDS) match
      case null => Left("symdex did not answer in a minute")
      case None => { lines.put(None); Left("symdex ended without an answer") }
      case Some(line) =>
        scala.util.Try(Json.fromText(line)).toOption.filter(_.field("id").contains(Json.num(id))) match
          case Some(j) => j.field("result").toRight(s"symdex: ${j.render.take(200)}")
          case None => answer(id, until)

object Symdex:
  private val Limit = 5000
  private val bin = Path.of(sys.props("user.home"), ".symdex/current/symdex/bin/symdex")

  /** the installed symdex, started on a checkout */
  def at(root: Path): Either[String, Symdex] =
    if !Files.isExecutable(bin) then Left(s"symdex is not installed: no $bin")
    else try of(ProcessBuilder(bin.toString, "serve", "--root", root.toString, "--lean").directory(root.toFile).start())
    catch case e: java.io.IOException => Left(s"symdex could not be started: ${e.getMessage}")

  /** a process that speaks as symdex does; one that does not is ended */
  def of(p: Process): Either[String, Symdex] =
    val s = Symdex(p)
    s.ask("initialize", Json.obj("protocolVersion" -> Json.Str("2024-11-05"), "capabilities" -> Json.obj(),
      "clientInfo" -> Json.obj("name" -> Json.Str("okay-prolog"), "version" -> Json.Str("0.1.0")))).map { _ =>
        s.send(Json.obj("jsonrpc" -> Json.Str("2.0"), "method" -> Json.Str("notifications/initialized")))
        s
      }.left.map { why => s.close(); why }
