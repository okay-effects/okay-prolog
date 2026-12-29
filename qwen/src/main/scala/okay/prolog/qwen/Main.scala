package okay.prolog.qwen

import okay.effects.json.Json
import okay.llm.{HttpBackend, Llm}
import okay.llm.qwen.Tokenizer
import okay.prolog.*
import okay.prolog.llm.Reader
import okay.scala3.*
import java.nio.file.{Files, Path}

/** `compile <book.txt> <out dir>`: a text, its passages apart by empty lines, read by the model, judged, packed for
 * Qwen3 and Qwen4. `ask <package dir> <question>`: the model runs it. `goal <package dir> <goal>`: with no model */
object Main:
  private def env(k: String, or: String) = sys.env.getOrElse(k, or)
  private def model = HttpBackend(env("LLM_URL", "http://127.0.0.1:8090/v1"),
    env("LLM_MODEL", "plain/mlx-community/Qwen4-35B-A3B-oQ4e-mtp"))
  private def tokenizer(repo: String): Option[Tokenizer] =
    val dir = Path.of(sys.props("user.home"), ".cache/huggingface/hub",
      s"models--${repo.replace("/", "--")}", "snapshots")
    Option.when(Files.isDirectory(dir))(
      Files.list(dir).findFirst.map(_.resolve("tokenizer.json")).filter(Files.exists(_)))
      .flatMap(o => if o.isPresent then Some(Tokenizer.fromJson(Json.fromText(Files.readString(o.get)))) else None)
  private val hosts = Vector("qwen3" -> "mlx-community/Qwen3-0.6B-4bit",
    "qwen4" -> "mlx-community/Qwen4-35B-A3B-oQ4e-mtp")

  def main(args: Array[String]): Unit = args.toVector match
    case Vector("compile", file, out) =>
      val passages = Files.readString(Path.of(file)).split("\n\\s*\n").toVector.map(_.trim).filter(_.nonEmpty)
        .zipWithIndex.map((t, i) => Passage(s"$file, ${i + 1}", t))
      val book = run(Llm.on(model)(Reader.by[Llm + Read, Llm, Book](Compile.book[Llm + Read](passages))))
      println(book.text)
      book.refused.foreach(r => println(s"% refused (${r.why}): ${r.sentence}"))
      Files.createDirectories(Path.of(out))
      Files.writeString(Path.of(out, "book.pl"), book.text)
      Package.of(book.rules) match
        case Left(why) => println(s"% no weights: $why"); sys.exit(1)
        case Right(p) => hosts.foreach { (host, repo) =>
          p.save(Path.of(out, host), host, tokenizer(repo))
          println(s"% $out/$host: ${p.ground.atoms.size} facts and ${p.ground.rules.size} rules as weights, " +
            s"${Files.size(Path.of(out, host, "model.safetensors")) / 1024} KB; " +
            s"by the solver: ${p.ground.outside.keys.mkString(", ")}") }
    case Vector("ask", dir, question) =>
      val (answer, log) = run(Llm.on(model)(Functions.converse[Llm](loaded(dir), question)))
      log.foreach(l => println(s"  $l"))
      println(if log.isEmpty then s"(the model's own words, the program was not asked) $answer" else answer)
    case Vector("goal", dir, goal) =>
      Parse.term(goal).fold(println, g => println(Functions.said(g, loaded(dir).answer(g))))
    case _ =>
      println("compile <book.txt> <out dir> | ask <package dir> <question> | goal <package dir> <goal>")
      sys.exit(2)

  private def loaded(dir: String): Package = Package.load(Path.of(dir)).fold(w => sys.error(w), identity)
