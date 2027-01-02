package okay.prolog.code

import okay.effects.json.Json
import okay.scala3.*
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import scala.collection.mutable

/** A CHECKOUT ON THIS MACHINE: git, and symdex over its MCP door, one process for as long as this is open. A
 * program that asks the index for longer than `seconds` is told so at each question more: what is left is not known */
final class Checkout(root: Path, symdex: Path => Either[String, Symdex] = Symdex.at, seconds: Int = 40)
    extends AutoCloseable:
  import Checkout.*

  /** the handler of `Code`. One program sees one state of the files: what was asked is not asked again */
  def on[R[_], Rest[_], A](p: A ! R)(using Split[Code, R, Rest]): A ! Rest =
    val asked = mutable.HashMap.empty[(String, String), Either[String, Vector[Map[String, String]]]]
    val until = System.nanoTime() + seconds * 1_000_000_000L
    def index(goal: String, rules: String) =
      if System.nanoTime() >= until then Left(s"$seconds s of questions to the index are over: ask a narrower goal")
      else opened.flatMap(_.query(goal, rules))
    lazy val edited = opened.flatMap(_.edited)
    lazy val sources = tracked.map(_.filter(f => source.matches(f) && !aside.exists(f"/$f".contains(_))))
    lazy val changed = differ
    handle(p, Handler.tail[Code, Rest, A, A](pure)([X] => (op: Code[X]) => op match
      case Code.Ask(goal, rules) => asked.getOrElseUpdate((goal, rules), index(goal, rules))
      case Code.Edited => edited
      case Code.Sources => sources
      case Code.Changed => changed
      case Code.Text(symbol) => opened.flatMap(_.tool("source",
          Json.obj("query" -> Json.Str(symbol), "maxLines" -> Json.num(200))))
        .filterOrElse(!_.contains("nothing named"), s"nothing named '$symbol' in the index")
        // lines of another definition perhaps: a model shown them would judge what it was not asked of
        .filterOrElse(!_.linesIterator.exists(_.startsWith("  EDITED SINCE IT WAS COMPILED")),
          s"the file of $symbol was edited since it was compiled")))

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

  private var used = false
  private lazy val opened = { used = true; symdex(root) }
  override def close(): Unit = if used then opened.foreach(_.close())

object Checkout:
  private val source = """.*\.(scala|java)""".r
  /** the build's own sources and files kept as data are no part of the program */
  private val aside = Vector("/project/", "/resources/")
  private[code] def daemon(body: => Unit): Unit =
    val t = Thread(() => try body catch case _: java.io.IOException => ())
    t.setDaemon(true)
    t.start()
