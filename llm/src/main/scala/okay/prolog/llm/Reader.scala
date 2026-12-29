package okay.prolog.llm

import okay.effects.json.Json
import okay.llm.{Ask, Llm, Sampling}
import okay.prolog.*
import okay.scala3.*

/** A LANGUAGE MODEL READS THE BOOK: the handler of `Read` over okay-llm's `Llm` */
object Reader:
  val card: String =
    """You turn a passage of a book into sentences of a small Prolog. Write only sentences, each ending with a full
      |stop, nothing else, no code fence, no labels. Every sentence carries the passage's own words,
      |copied letter for letter:
      |
      |% a fact
      |planet(mars) @ stated("Mars is a planet").
      |% a rule
      |orbits(X, sun) :- planet(X) @ stated("Every planet goes round the sun").
      |% a formula: each of its values with its unit, `value:"unit"`
      |:- solver(density(density:"kg/m^3", mass:"kg", volume:"m^3"),
      |  formula("density = mass / volume")) @ stated("Density is mass divided by volume").
      |% an example: a goal, as it would be asked, with the answer in its place
      |density(2[kg/m^3], 6[kg], 3[m^3]) @ example("6 kg in 3 cubic metres have a density of 2 kg/m3").
      |
      |- Names are lowercase English words of the passage, joined by _. Variables begin with a capital letter.
      |- Every variable of a rule's head is also in its body. A body is goals joined by commas; `not goal` denies.
      |- A formula is written once, as a solver, never as a rule. Its values are full words, not letters or units, and
      |  the formula uses the same words.
      |- The full stop comes after the quote, at the very end of the sentence.
      |- A number with a unit is 36[km]. Never compute: the numbers are the passage's.
      |- A worked example, or a conclusion the passage draws from its rules, is an example: the goal with the book's
      |  answer in it, nothing left to find, its quote other words than the rule's.
      |- What cannot be said so is left out.""".stripMargin

  private def task(p: Passage, known: Vector[Key], refused: Vector[Refused]): String =
    s"$card\n\n" + (if known.isEmpty then "" else s"Predicates there are already: ${known.mkString(", ")}\n\n") +
      s"The passage:\n${p.text}\n" + (if refused.isEmpty then "" else
        "\nThese sentences were refused. Write each again, mended, or leave it out:\n" +
          refused.map(r => s"${r.sentence}   % ${r.why}").mkString("\n"))

  /** the sentences of a reply, each up to the full stop that ends its line */
  def sentences(reply: String): Vector[String] =
    val lines = reply.linesIterator.map(_.trim).filterNot(l => l.isEmpty || l.startsWith("```") || l.startsWith("%"))
    val (done, rest) = lines.foldLeft((Vector.empty[String], "")) { case ((out, open), l) =>
      val s = if open.isEmpty then l else s"$open $l"
      if s.endsWith(".") then (out :+ s, "") else (out, s) }
    if rest.isEmpty then done else done :+ rest

  def say(text: String, maxTokens: Int): Ask = Ask(Vector(Json.obj("role" -> Json.Str("user"),
    "content" -> Json.Str(text))), maxTokens = maxTokens, sampling = Sampling(temperature = Some(0.0)))

  def by[R[_], Rest[_], A](p: A ! R)(using Split[Read, R, Rest], In[Llm, Rest]): A ! Rest =
    handle(p, Handler.general[Read, Rest, A, A](pure)([X] => (op: Read[X], k: X => A ! Rest) => op match
      case Read.Propose(passage, known, refused) =>
        Llm.complete[Rest](say(task(passage, known, refused), 1500)).flatMap(f => k(sentences(f.reply.content)))))

  /** the model as the world's `llm` and `choose` */
  def world[Rest[_]](using In[Llm, Rest]): Worlds.Handles[Rest] = Worlds.model[Rest]((question, options) =>
    val text = if options.isEmpty then question + "\nAnswer in a few words."
      else s"$question\nAnswer with one of these, letter for letter, or none:\n${options.mkString("\n")}"
    Llm.complete[Rest](say(text, 200)).map(f => Some(f.reply.content.trim).filter(_.nonEmpty)))
