package okay.prolog.qwen

import okay.calc.Quantity
import okay.effects.json.Json
import okay.llm.Llm
import okay.prolog.*
import okay.prolog.llm.Reader
import okay.scala3.*

/** TWO BOOKS JOINED AND EXAMINED: the names of one put to those of the other, and questions run on each book and on both */
object Exam:
  /** whether two names are one quantity, asked of the model with the books' words by each: its word is an assumption */
  def aliases[R[_]](a: Rules, b: Rules, said: String => Unit)(using In[Llm, R]): Vector[Alias] ! R =
    def words(r: Rules, name: String) = r.solvers.values.filter(d => d.term.toString.contains(s"$name:"))
      .flatMap(d => d.from.map(s => s"\"${s.quote}\"")).toVector.distinct.take(3).mkString("; ")
    Joined.candidates(a, b).foldLeft(pure[Vector[Alias], R](Vector.empty))((acc, pair) => acc.flatMap { got =>
      val (x, y) = pair
      val question = s"In one book `$x` is used so: ${words(a, x)}\nIn another `$y` is used so: ${words(b, y)}\n" +
        s"May the number for `$x` be put in the place of `$y` in the other book's formula, for the same body and the " +
        "same process? `same`: always. `if`: only under a condition; say it. `no`: they are different quantities, " +
        "though measured in one unit.\nReply as {\"why\":\"…\",\"answer\":\"same\"}, the reason in a few words."
      val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"},\"answer\":{\"enum\":" +
        "[\"same\",\"if\",\"no\"]}},\"required\":[\"why\",\"answer\"],\"additionalProperties\":false}"
      Llm.complete[R](Reader.held(Reader.say(question, 200), "same", schema)).map { f =>
        val j = Json.fromText(f.reply.content)
        said(s"$x ~ $y: ${j("answer").string} (${j("why").string})")
        if j("answer").string == "no" then got
        else got :+ Alias(x, y, Assumption(j("answer").string, s"$x for $y: ${j("why").string}")) } })

  /** a question read: what is asked and what is known, each a choice among the books' quantities */
  final case class Reading(target: String, known: Map[String, Quantity])
  def read[R[_]](names: Vector[String], question: String)(using In[Llm, R]): Reading ! R =
    val quoted = (names :+ "none").map(n => s"\"$n\"").mkString(",")
    val schema = "{\"type\":\"object\",\"properties\":{\"known\":{\"type\":\"array\",\"items\":{\"type\":\"object\"," +
      s"\"properties\":{\"name\":{\"enum\":[$quoted]},\"value\":{\"type\":\"string\"}},\"required\":[\"name\",\"value\"]," +
      s"\"additionalProperties\":false}},\"target\":{\"enum\":[$quoted]}},\"required\":[\"known\",\"target\"]," +
      "\"additionalProperties\":false}"
    val text = "Read the question: the values it gives and the one it asks for. Do not solve it, and do not add " +
      "values it does not say. `none` is for what is not among the names.\n" +
      s"The names: ${names.mkString(", ")}\nReply as {\"known\":[{\"name\":\"…\",\"value\":\"5 kg\"}],\"target\":\"…\"}\n\n" +
      s"The question: $question"
    Llm.complete[R](Reader.held(Reader.say(text, 400), "reading", schema)).map { f =>
      val j = Json.fromText(f.reply.content)
      Reading(j("target").string, j("known").list.toVector.filter(_("name").string != "none")
        .flatMap(k => Quantity.parse(k("value").string).map(k("name").string -> _)).toMap) }
