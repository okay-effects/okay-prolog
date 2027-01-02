package okay.prolog.code

import okay.effects.json.Json
import okay.llm.Llm
import okay.prolog.*
import okay.prolog.llm.Reader
import okay.scala3.*

/** A QUESTION ABOUT CODE IN WORDS: the model chooses a goal among those offered and copies the name out of the
 * question; the program answers, in its own words */
object Question:
  /** what is asked, the goal, whether it wants a name */
  private final case class Offer(key: String, about: String, goal: String, named: Boolean = true)
  private val offers = Vector(
    Offer("calls_it", "which definitions call or use the one named, directly", "calls(Who, %)"),
    Offer("it_calls", "what the one named calls or uses, directly", "calls(%, What)"),
    Offer("affected", "what may break or change if the one named is changed, through any number of calls",
      "affects(%, What)"),
    Offer("tests", "which tests reach the one named", "tests_for(%, Test)"),
    Offer("implementers", "what implements, extends or overrides the one named", "implementers(%, What)"),
    Offer("where", "in which file the one named is defined", "defined_in(%, File)"),
    Offer("unused", "methods nobody calls in the file named", "unused(What, %)"),
    Offer("rerun", "which tests to run after the edits not committed yet", "rerun(Test)", named = false),
    Offer("untested", "what was edited and no test reaches", "untested(What)", named = false))

  /** the goal, or why there is none */
  def read[R[_]](question: String)(using In[Llm, R]): Either[String, Term] ! R =
    val text = s"A question about the code of a program:\n$question\n\nWhich of these does it ask?\n" +
      offers.map(o => s"- ${o.key}: ${o.about}").mkString("\n") +
      "\n- none: something else\n\n`name`: the definition or the file it asks about, copied from the question letter " +
      "for letter (`Orders.total`, `Use.scala`), empty if it names none. Reply as {\"asks\":\"…\",\"name\":\"…\"}."
    val schema = "{\"type\":\"object\",\"properties\":{\"asks\":{\"enum\":[" +
      (offers.map(_.key) :+ "none").map(k => s"\"$k\"").mkString(",") +
      "]},\"name\":{\"type\":\"string\"}},\"required\":[\"asks\",\"name\"],\"additionalProperties\":false}"
    Llm.complete[R](Reader.held(Reader.say(text, 100), "goal", schema)).map { f =>
      scala.util.Try {
        val j = Json.fromText(f.reply.content)
        (j("asks").string, j("name").string.trim)
      }.toEither.left.map(_ => "the question could not be read").flatMap((asks, name) =>
        offers.find(_.key == asks) match
          case None => Left("the program does not answer such a question")
          case Some(o) if !o.named => Parse.term(o.goal)
          case Some(_) if name.isEmpty || !question.contains(name) => Left("the question names nothing to look for")
          case Some(o) => Parse.term(o.goal.replace("%", Term.text(name)))) }

  /** THE ANSWER IN THE PROGRAM'S WORDS: what was found, where it was read, what it takes on trust */
  def told(goal: Term, a: Answers, most: Int = 40): String =
    def way(w: Answer) =
      val values = if w.values.isEmpty then "yes" else w.values.toVector.sortBy(_._1).map((n, v) => s"$n = $v")
        .mkString(", ")
      val at = w.quotes.filter(_.kind == "proved").map(_.quote).distinct.take(3)
      values + (if at.isEmpty then "" else s"   ${at.mkString(", ")}")
    // the same trust is said once, not at each line
    val groups = a.ways.take(most).groupBy(_.because.map(_.toString)).toVector.sortBy(_._1.size).map((because, ws) =>
      ws.map(way).mkString("\n") + (if because.isEmpty then "" else because.mkString("\n  if: ", "\n  if: ", "")))
    val rest = Option.when(a.ways.size > most)(s"… and ${a.ways.size - most} more").toVector
    val open = if a.open.isEmpty then Vector.empty else Vector(s"not looked at: ${a.open.take(5).mkString("; ")}")
    (s"$goal: ${a.verdict match
        case Verdict.No => "no, nothing"
        case Verdict.Unknown => "not known"
        case _ => s"${a.ways.size} found"}" +: (groups ++ rest ++ open)).mkString("\n")
