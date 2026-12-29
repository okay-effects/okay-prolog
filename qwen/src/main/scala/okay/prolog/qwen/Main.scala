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
    case Vector("read", file, out) =>
      val book = Path.of(file).getFileName.toString.takeWhile(_ != '.')
      val passages = ("\n" + Files.readString(Path.of(file))).split("\n# ").toVector.drop(2)
        .map(t => t.split("\nRetrieved from")(0)).filter(_.length > 30).map(Passage(book, _))
      // each reading loses something else, and the judge keeps the wrong out: read `READS` times, all kept
      val all = Vector.fill(env("READS", "2").toInt)(passages).flatten
      val made = run(Llm.on(model)(Reader.by[Llm + Read, Llm, Book](Compile.book[Llm + Read](all))))
      Files.writeString(Path.of(out), made.text + made.refused.map(r =>
        s"% refused (${r.why}): ${r.sentence.replace("\n", " ")}\n").mkString)
    case Vector("join", a, b, out) =>
      val as = run(Llm.on(model)(Exam.aliases[Llm](rules(a) ++ rules(b), println)))
      Files.writeString(Path.of(out), as.map(al => s"${al.a}\t${al.b}\t${al.why.kind}\t${al.why.what}\n").mkString)
    case Vector("exam", a, b, joined, questions) => exam(rules(a), rules(b), joined, questions)
    case Vector("ask", dir, question) =>
      val (answer, log) = run(Llm.on(model)(Functions.converse[Llm](loaded(dir), question)))
      log.foreach(l => println(s"  $l"))
      println(if log.isEmpty then s"(the model's own words, the program was not asked) $answer" else answer)
    case Vector("goal", dir, goal) =>
      Parse.term(goal).fold(println, g => println(Functions.said(g, loaded(dir).answer(g))))
    case _ =>
      println("compile <book.txt> <out dir> | ask <package dir> <question> | goal <package dir> <goal>")
      sys.exit(2)

  private def rules(file: String): Rules = Rules.parse(Files.readString(Path.of(file))).fold(w => sys.error(w),
      identity)
  private def lines(file: String) = Files.readString(Path.of(file)).linesIterator.map(_.split("\t")).toVector

  private def exam(a: Rules, b: Rules, joined: String, questions: String): Unit =
    val as = lines(joined).map(l => Alias(l(0), l(1), Assumption(l(2), l(3))))
    val runs = Vector("a" -> Joined(a, as), "b" -> Joined(b, as), "both, no names joined" -> Joined(a ++ b),
      "both" -> Joined(a ++ b, as))
    val names = Joined(a ++ b).quantities.map(_._1).distinct
    val marks = lines(questions).map { q =>
      val r = run(Llm.on(model)(Exam.read[Llm](names, q(2))))
      println(s"\n[${q(0)}, ${q(1)}] ${q(2)}")
      println(s"  asked ${r.target}, known ${r.known.map((n, v) => s"$n = ${Term.show(v)}").mkString(", ")}")
      val none = (Vector.empty[(String, String, String)], Map.empty[Assumption, Boolean])
      runs.foldLeft(none) { case ((done, before), (name, j)) =>
        val (found, verdicts) = run(Llm.on(model)(Exam.answers[Llm](j, r, q(2), before)))
        val right = okay.calc.Quantity.parse(q(1))
        def is(x: okay.calc.Quantity, y: okay.calc.Quantity) = x.dim == y.dim &&
          (x.value - y.value).toBigDecimal.abs <= x.value.toBigDecimal.abs * BigDecimal("0.01")
        val mark = if found.isEmpty then "none" else if found.size > 1 then "several"
          else if right.exists(is(_, found.head.value)) then "right" else "wrong"
        println(s"  $name: $mark")
        found.foreach { f =>
          println(s"    ${f.steps.mkString("; ")}")
          val trust = f.because.filter(_.kind != "stated")
          if trust.nonEmpty then println(s"      on trust: ${trust.mkString("; ")}") }
        (done :+ (q(0), name, mark), verdicts) }._1 }.flatten
    println()
    for (need, name) <- marks.map(m => (m._1, m._2)).distinct do
      val counts = marks.filter(m => m._1 == need && m._2 == name).groupBy(_._3).map((k, v) => s"${v.size} $k")
      println(s"needs $need, run on $name: ${counts.mkString(", ")}")

  private def loaded(dir: String): Package = Package.load(Path.of(dir)).fold(w => sys.error(w), identity)
