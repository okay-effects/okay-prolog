package okay.prolog.code

import okay.effects.json.Json
import okay.scala3.*
import java.nio.file.{Files, Path}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.collection.mutable

/** A CHECKOUT ON THIS MACHINE: git, and symdex over its MCP door, one process for as long as this is open */
final class Checkout(root: Path) extends AutoCloseable:
  import Checkout.*

  /** the handler of `Code`. One program sees one state of the files: what was asked is not asked again */
  def on[R[_], Rest[_], A](p: A ! R)(using Split[Code, R, Rest]): A ! Rest =
    val asked = mutable.HashMap.empty[(String, String), Either[String, Vector[Map[String, String]]]]
    lazy val edited = behind
    lazy val sources = tracked.map(_.filter(f => source.matches(f) && !aside.exists(f"/$f".contains(_))))
    lazy val changed = differ
    handle(p, Handler.tail[Code, Rest, A, A](pure)([X] => (op: Code[X]) => op match
      case Code.Ask(goal, rules) => asked.getOrElseUpdate((goal, rules), query(goal, rules))
      case Code.Edited => edited
      case Code.Sources => sources
      case Code.Changed => changed
      case Code.Text(symbol) => tool("source", Json.obj("query" -> Json.Str(symbol), "maxLines" -> Json.num(200)))
        .filterOrElse(!_.contains("nothing named"), s"nothing named '$symbol' in the index")))

  private def query(goal: String, rules: String): Either[String, Vector[Map[String, String]]] = for
    text <- tool("query", Json.obj("goal" -> Json.Str(goal), "rules" -> Json.Str(rules), "limit" -> Json.num(Limit),
      "format" -> Json.Str("json")))
    json <- scala.util.Try(Json.fromText(text)).toEither.left.map(_ => s"symdex: ${text.take(200)}")
    _ <- json.field("error").toLeft(()).left.map { case Json.Str(s) => s; case e => e.render }
    found <- json.field("answers").map(_.list.toVector).toRight(s"symdex: no answers in ${text.take(200)}")
    _ <- Either.cond(found.size < Limit, (), s"$goal has more than $Limit answers: ask a narrower one")
  yield found.map { case Json.Obj(fs) => fs.collect { case (n, Json.Str(v)) => n -> v }.toMap; case _ => Map.empty }

  private def behind = tool("status", Json.obj()).map(
    _.linesIterator.dropWhile(!_.contains("edited since they were compiled")).drop(1)
      .takeWhile(_.startsWith("  ")).map(_.trim).toVector)

  private val untracked = Vector("ls-files", "--others", "--exclude-standard", "-z")
  private def tracked = for a <- git("ls-files", "-z"); b <- git(untracked*) yield
    (a ++ b).distinct.filter(f => Files.exists(root.resolve(f)))
  private def differ = for a <- git("diff", "--name-only", "--relative", "-z", "HEAD"); b <- git(untracked*) yield
    (a ++ b).distinct.sorted
  private def git(args: String*): Either[String, Vector[String]] =
    try
      val p = ProcessBuilder(("git" +: args)*).directory(root.toFile).start()
      p.getOutputStream.close()
      daemon { p.getErrorStream.readAllBytes(); () }
      val out = String(p.getInputStream.readAllBytes(), "UTF-8")
      Either.cond(p.waitFor(30, TimeUnit.SECONDS) && p.exitValue == 0,
        out.split('\u0000').toVector.filter(_.nonEmpty), s"git ${args.head} failed")
    catch case e: java.io.IOException => Left(s"git could not be started: ${e.getMessage}")

  private lazy val symdex: Either[String, Symdex] =
    if !Files.isExecutable(bin) then Left(s"symdex is not installed: no $bin")
    else try Symdex.open(ProcessBuilder(bin.toString, "serve", "--root", root.toString, "--lean")
      .directory(root.toFile).start())
    catch case e: java.io.IOException => Left(s"symdex could not be started: ${e.getMessage}")
  private def tool(name: String, args: Json) = { used = true; symdex.flatMap(_.tool(name, args)) }
  private var used = false
  override def close(): Unit = if used then symdex.foreach(_.close())

object Checkout:
  private val Limit = 5000
  private val source = """.*\.(scala|java)""".r
  /** the build's own sources and files kept as data are no part of the program */
  private val aside = Vector("/project/", "/resources/")
  private val bin = Path.of(sys.props("user.home"), ".symdex/current/symdex/bin/symdex")
  private[code] def daemon(body: => Unit): Unit =
    val t = Thread(() => try body catch case _: java.io.IOException => ())
    t.setDaemon(true)
    t.start()

/** symdex's MCP door on a process's input and output: one question at a time */
private final class Symdex(p: Process):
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

  private def send(j: Json): Unit = { out.write((j.render + "\n").getBytes("UTF-8")); out.flush() }
  private[code] def ask(method: String, params: Json): Either[String, Json] =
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

  def tool(name: String, args: Json): Either[String, String] =
    ask("tools/call", Json.obj("name" -> Json.Str(name), "arguments" -> args)).flatMap { r =>
      val text = r.field("content").toList.flatMap(_.list).flatMap(_.field("text"))
        .collect { case Json.Str(t) => t }.mkString("\n")
      Either.cond(!r.field("isError").contains(Json.Bool(true)), text, s"symdex: ${text.take(200)}")
    }
  def close(): Unit = p.destroy()

private object Symdex:
  def open(p: Process): Either[String, Symdex] =
    val s = Symdex(p)
    s.ask("initialize", Json.obj("protocolVersion" -> Json.Str("2024-11-05"), "capabilities" -> Json.obj(),
      "clientInfo" -> Json.obj("name" -> Json.Str("okay-prolog"), "version" -> Json.Str("0.1.0")))).map(_ => s)
