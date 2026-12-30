package okay.prolog.qwen

import okay.effects.json.Json
import okay.llm.{HttpBackend, Llm}
import okay.llm.qwen.Tokenizer
import okay.prolog.*
import okay.prolog.llm.{Exam, Functions, Practice, Reader}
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
      val book = run(Llm.on(model)(Reader.by[Llm + Read, Llm, Book](Compile.book[Llm + Read](passages, Constants.si))))
      println(book.text)
      book.refused.foreach(r => println(s"% refused (${r.why}): ${r.sentence}"))
      Files.createDirectories(Path.of(out))
      Files.writeString(Path.of(out, "book.pl"), book.text)
      pack(book.rules, out)
    case Vector("read", file, out) =>
      val book = Path.of(file).getFileName.toString.takeWhile(_ != '.')
      val passages = ("\n" + Files.readString(Path.of(file))).split("\n# ").toVector.drop(2)
        .map(t => t.split("\nRetrieved from")(0)).filter(_.length > 30).map(Passage(book, _))
      // each reading loses something else, and the judge keeps the wrong out: read `READS` times, all kept
      val all = Vector.fill(env("READS", "2").toInt)(passages).flatten
      val made = run(Llm.on(model)(Reader.by[Llm + Read, Llm, Book](Compile.book[Llm + Read](all, Constants.si))))
      Files.writeString(Path.of(out), made.text + made.refused.map(r =>
        s"% refused (${r.why}): ${r.sentence.replace("\n", " ")}\n").mkString)
    case Vector("join", a, b, out) =>
      val one = run(Llm.on(model)(Exam.join[Llm](rules(a) ++ rules(b), println)))
      Files.writeString(Path.of(out), one.text)
    // what `join` does without a model: the conditions of the laws, the kinds, the changes
    case Vector("ready", in, out) => Files.writeString(Path.of(out), Joined.ready(rules(in)).text)
    case Vector("exam", a, b, joined, questions) => exam(rules(a), rules(b), rules(joined), questions)
    case Vector("practice", program, count, seed, out) =>
      val made = run(Llm.on(model)(Practice.pairs[Llm](rules(program), count.toInt, seed.toInt, println)))
      Files.writeString(Path.of(out), made.map(_.json).mkString("", "\n", "\n"))
      println(s"% $out: ${made.size} pairs")
    // how the pairs' questions are read by the model there is, with its additions or without; and, of a program,
    // whether it answers the same to what was read: two names of one quantity are no mistake, a value lost is
    case Vector("reading", pairs, program*) =>
      val joined = program.headOption.map(rules(_).joined)
      def known(j: Json) = j("known").list.map(k => k("name").string -> k("value").string).toSet
      def answers(j: Json) = joined.map(_.ways(j("target").string, known(j).flatMap((n, v) =>
        okay.calc.Quantity.parse(v).map(n -> _)).toMap, Set.empty, Vector.empty).found.map(_.value))
      def same(xs: Vector[okay.calc.Quantity], ys: Vector[okay.calc.Quantity]) =
        xs.forall(x => ys.exists(Joined.near(x, _))) && ys.forall(y => xs.exists(Joined.near(_, y)))
      val marks = Files.readString(Path.of(pairs)).linesIterator.map(Json.fromText)
        .map(j => j("prompt").string -> j("answer").string).filter(_._1.startsWith("Read the question")).toVector.map {
          (prompt, answer) =>
            val names = prompt.linesIterator.find(_.startsWith("The names: ")).get.drop(11).split(", ").toVector
            val question = prompt.substring(prompt.indexOf("The question: ") + 14)
            val r = run(Llm.on(model)(Exam.read[Llm](names, question,
              joined.fold((_: String, _: okay.calc.Quantity) => true)(j => Exam.fitting(j.quantities)))))
            val right = Json.fromText(answer)
            val got = Json.fromText(r.json)
            val (t, k) = (right("target") == got("target"), known(right) == known(got))
            val a = for x <- answers(right); y <- answers(got) yield
              if same(x, y) then "same" else if y.isEmpty then "none"
              else if y.exists(v => x.exists(Joined.near(v, _))) then "among" else "other"
            if !t || !k then println(s"$question\n  right $answer\n  read  ${r.json}" +
              r.unread.map(u => s"\n  could not be read: $u").mkString + a.map(x => s"\n  answers: $x").mkString)
            (t, k, a) }
      println(s"${marks.size} questions: read whole ${marks.count(m => m._1 && m._2)}, what is asked " +
        s"${marks.count(_._1)}, what is known ${marks.count(_._2)}" + (if joined.isEmpty then "" else
          Vector("same", "among", "none", "other").map(x => s"$x ${marks.count(_._3.contains(x))}")
            .mkString("; answers: ", ", ", "")))
    case Vector("pack", program, out) => pack(rules(program), out)
    case Vector("ask", dir, question) =>
      val said = run(Llm.on(model)(Functions.ask[Llm](loaded(dir), question)))
      said.log.foreach(l => println(s"  $l"))
      println(if said.own then s"(the model's own words, not the program's) ${said.text}" else said.text)
    case Vector("goal", dir, goal) =>
      Parse.term(goal).fold(println, { g =>
        val a = loaded(dir).answer(g)
        println(Functions.said(g, a))
        shown(a) })
    case _ =>
      println("compile <book.txt> <out dir> | ask <package dir> <question> | goal <package dir> <goal>")
      sys.exit(2)

  private def pack(rules: Rules, out: String): Unit =
    Package.of(rules) match
      case Left(why) => println(s"% no weights: $why"); sys.exit(1)
      case Right(p) => hosts.foreach { (host, repo) =>
        p.save(Path.of(out, host), host, tokenizer(repo))
        println(s"% $out/$host: ${p.ground.atoms.size} facts and ${p.ground.rules.size} rules as weights, " +
          s"${Files.size(Path.of(out, host, "model.safetensors")) / 1024} KB; " +
          s"by the solver: ${p.ground.outside.keys.mkString(", ")}") }

  private def rules(file: String): Rules = Rules.parse(Files.readString(Path.of(file))).fold(w => sys.error(w),
      identity)
  private def lines(file: String) = Files.readString(Path.of(file)).linesIterator.map(_.split("\t")).toVector

  /** the questions put to each book alone, to both with no names joined, and to the joined program */
  private def exam(a: Rules, b: Rules, joined: Rules, questions: String): Unit =
    val names = joined.same
    val runs = Vector("a" -> Joined.ready(a).copy(same = names), "b" -> Joined.ready(b).copy(same = names),
      "both, no names joined" -> Joined.ready(a ++ b).copy(same = Vector.empty), "both" -> joined)
    val quantities = Joined(a ++ b).quantities.map(_._1).distinct
    val marks = lines(questions).flatMap { q =>
      val r = run(Llm.on(model)(Exam.read[Llm](quantities, q(2), Exam.fitting(Joined(a ++ b).quantities))))
      println(s"\n[${q(0)}, ${q(1)}] ${q(2)}")
      println(s"  asked ${r.target}, known ${r.known.map((n, v) => s"$n = ${Term.show(v)}").mkString(", ")}" +
        (if r.unread.isEmpty then "" else s"; not read: ${r.unread.mkString("; ")}"))
      val none = (Vector.empty[(String, String, String)], Map.empty: Exam.Told)
      runs.foldLeft(none) { case ((done, before), (name, program)) =>
        val (told, answers) = run(Llm.on(model)(Exam.answer(program, r, q(2), before)))
        val values = answers.ways.map(_.values("Value")).collect { case Term.Num(v) => v }
        val right = Exam.value(q(1))
        def is(x: okay.calc.Quantity, y: okay.calc.Quantity) = x.dim == y.dim &&
          (x.value - y.value).toBigDecimal.abs <= x.value.toBigDecimal.abs * BigDecimal("0.01")
        val mark = if values.isEmpty then "none" else if values.size > 1 then
            if right.exists(x => values.exists(is(x, _))) then "several, the right one among them" else "several"
          else if right.exists(is(_, values.head)) then "right" else "wrong"
        println(s"  $name: $mark")
        shown(answers)
        (done :+ (q(0), name, mark), told) }._1 }
    println()
    for (need, name) <- marks.map(m => (m._1, m._2)).distinct do
      val counts = marks.filter(m => m._1 == need && m._2 == name).groupBy(_._3).map((k, v) => s"${v.size} $k")
      println(s"needs $need, run on $name: ${counts.mkString(", ")}")

  /** the steps of each way and its conditions, for a person */
  private def shown(a: Answers): Unit = a.ways.filter(_.steps.nonEmpty).foreach { w =>
    println(s"    ${w.steps.mkString("; ")}")
    val trust = w.because.filter(_.kind == "said")
    if trust.nonEmpty then println(s"      on trust: ${trust.map(_.what).mkString("; ")}") }

  private def loaded(dir: String): Package = Package.load(Path.of(dir)).fold(w => sys.error(w), identity)
