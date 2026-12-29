package okay.prolog.qwen

import okay.calc.Quantity
import okay.effects.json.Json
import okay.llm.Llm
import okay.prolog.*
import okay.prolog.llm.Reader
import okay.scala3.*

/** TWO BOOKS JOINED AND EXAMINED: the names of one put to those of the other, and questions run on each book and on
 * both */
object Exam:
  /** the names that are one quantity: for each name the model chooses among all it could be. `same` counts if each of
   * the
   * two was chosen for the other, for nothing checks it later; what only one side says is an `if`, checked at each
   * use */
  def aliases[R[_]](r: Rules, said: String => Unit)(using In[Llm, R]): Vector[Alias] ! R =
    def words(name: String) = r.solvers.values.filter(_.term.toString.contains(s"$name:"))
      .flatMap(d => d.from.map(s => s"\"${s.quote}\"")).toVector.distinct.take(2).mkString("; ")
    def list(key: String, names: Vector[String]) = s"\"$key\":{\"type\":\"array\",\"items\":{\"enum\":[" +
      names.map(n => s"\"$n\"").mkString(",") + "]}}"
    Joined.candidates(r).foldLeft(pure[Vector[(String, String, String, String)],
        R](Vector.empty)) { case (acc, (x, ys)) =>
      acc.flatMap { got =>
        val question = s"The quantity `$x` of a physics book: ${words(x)}\n\n" +
          "Other names, measured in the same unit:\n" +
          ys.map(y => s"- `$y`: ${words(y)}").mkString("\n") +
          s"\n\nWhich of them are `$x` in other words? `same`: only another name of the very same quantity. " +
          "`if`: another " +
          s"quantity, but what the one is counts as the other under a condition " +
          "(the water in a jug is the water poured out, " +
          "if it was full at first and is empty now; the money paid is the price, if nothing was taken off). " +
          "A common unit alone is no reason. `why` says the condition: if what.\n" +
          "Reply as {\"why\":\"…\",\"same\":[],\"if\":[]}, `why` in a few words."
        val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"}," + list("same", ys) + "," +
          list("if", ys) + "},\"required\":[\"why\",\"same\",\"if\"],\"additionalProperties\":false}"
        Llm.complete[R](Reader.held(Reader.say(question, 400), "names", schema)).map { f =>
          val j = Json.fromText(f.reply.content)
          def of(k: String) = j(k).list.toVector.map(_.string)
          said(s"$x: same ${of("same").mkString(", ")}; if ${of("if").mkString(", ")} (${j("why").string})")
          got ++ of("same").map((x, _, "same", j("why").string)) ++
            of("if").filterNot(of("same").contains).map((x, _, "if", j("why").string)) } } }
      .map { all =>
        val by = all.map((x, y, k, why) => (x, y) -> (k, why)).toMap
        by.toVector.sortBy(_._1).collect { case ((x, y), (k, why)) if x < y || !by.contains((y, x)) =>
          val k2 = by.get((y, x)).fold("none")(_._1)
          val kind = if k == "same" && k2 == "same" then "same" else "if"
          Alias(x, y, Assumption(kind,
              if kind == "same" then s"$x is $y: $why" else s"the number for $x is that for $y"))
        } ++ Joined.changes(r) }

  /** WHAT AN ANSWER STANDS ON IS PUT TO THE QUESTION: each condition and each law used is asked of once, whether it
   * holds
   * there, and what does not is taken away, until the answers left stand on what was not denied. A verdict that cannot
   * be read is a no: nothing may stand on it. `verdicts` go on to the next program asked the same question */
  def answers[R[_]](j: Joined, reading: Reading, question: String, verdicts: Map[Assumption, Boolean] = Map.empty)(
      using In[Llm, R]): (Vector[Found], Map[Assumption, Boolean]) ! R =
    val denied = verdicts.collect { case (a, false) => a }.toSet
    val found = j.find(reading.target, reading.known, denied = denied)
    found.flatMap(_.because).distinct.find(a => a.kind != "same" && !verdicts.contains(a)) match
      case None => pure((found, verdicts))
      case Some(a) =>
        val law = j.rules.solvers.values.filter(_.from.exists(s => s.kind == a.kind && s.quote == a.what))
          .map(d => d.sign match { case Term.Struct(_, args) => args.last.toString; case t => t.toString })
          .mkString(", ")
        val text = s"A question of physics: $question\n\n" + (if a.kind == "if" then
          s"May it be taken in this question that: ${a.what}?" else
          s"Does this law hold for what happens in this question: \"${a.what}\" $law?") +
          "\nDo not solve the question. Say `no` only if what the question tells is against it.\n" +
          "Reply as {\"why\":\"…\",\"answer\":\"yes\"}, the reason in a few words."
        val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"},\"answer\":{\"enum\":" +
          "[\"yes\",\"no\"]}},\"required\":[\"why\",\"answer\"],\"additionalProperties\":false}"
        Llm.complete[R](Reader.held(Reader.say(text, 200), "holds", schema)).flatMap(f =>
          answers(j, reading, question, verdicts +
          (a -> scala.util.Try(Json.fromText(f.reply.content)("answer").string == "yes").getOrElse(false))))

  /** a question read: what is asked and what is known, each a choice among the books' quantities */
  final case class Reading(target: String, known: Map[String, Quantity])
  def read[R[_]](names: Vector[String], question: String)(using In[Llm, R]): Reading ! R =
    val quoted = (names :+ "none").map(n => s"\"$n\"").mkString(",")
    val schema = "{\"type\":\"object\",\"properties\":{\"known\":{\"type\":\"array\",\"items\":{\"type\":\"object\"," +
      s"\"properties\":{\"name\":{\"enum\":[$quoted]},\"value\":{\"type\":\"string\"}}," +
      "\"required\":[\"name\",\"value\"]," +
      s"\"additionalProperties\":false}},\"target\":{\"enum\":[$quoted]}},\"required\":[\"known\",\"target\"]," +
      "\"additionalProperties\":false}"
    val text = "Read the question: the values it gives and the one it asks for. Do not solve it, and do not add " +
      "values it does not say. `none` is for what is not among the names.\n" +
      s"The names: ${names.mkString(", ")}\n" +
      "Reply as {\"known\":[{\"name\":\"…\",\"value\":\"5 kg\"}],\"target\":\"…\"}\n\n" +
      s"The question: $question"
    Llm.complete[R](Reader.held(Reader.say(text, 400), "reading", schema)).map { f =>
      val j = Json.fromText(f.reply.content)
      val target = j("target").string
      // the asked quantity at another moment is not the asked one
      Reading(target, j("known").list.toVector.filter(k => !Set("none", target)(k("name").string))
        .flatMap(k => Quantity.parse(k("value").string).map(k("name").string -> _)).toMap) }
