package okay.prolog.llm

import okay.calc.{Dim, Quantity}
import okay.effects.json.Json
import okay.llm.Llm
import okay.prolog.*
import okay.scala3.*
import scala.util.Random

/** WHAT A MODEL IS TRAINED ON TO KNOW A BOOK (specs/concept.md §6.4): what it is asked and what it is to answer */
final case class Pair(prompt: String, answer: String):
  def json: String = Json.obj("prompt" -> Json.Str(prompt), "answer" -> Json.Str(answer)).render

/**
 * PAIRS MADE OF THE PROGRAM ITSELF, for weights that are added to a model (okay-mlx's PLE rows, a LoRA). The right
 * answer is never a model's: a goal is made by the program, and is one its laws answer; the model only puts it into
 * words, and words that lose a number or add one are thrown away. So the questions the model reads wrong are there with
 * their right reading. And each sentence of the program is paired with the book's words it was read from: the language.
 */
object Practice:
  def pairs[R[_]](rules: Rules, count: Int, seed: Int, said: String => Unit)(using In[Llm, R]): Vector[Pair] ! R =
    val names = rules.joined.quantities.map(_._1).distinct
    goals(rules, count, seed).zipWithIndex.foldLeft(pure[Vector[Pair], R](Vector.empty)) { case (acc, (g, i)) =>
      acc.flatMap(all => worded[R](g, languages(i % languages.size)).map {
        case Some(q) => said(s"${g.goal}\n  $q"); all :+ Pair(Exam.asked(names, q), g.json)
        case None => said(s"${g.goal}\n  no words that keep its numbers"); all }) }
      .map(_ ++ sentences(rules))

  private val languages = Vector("English", "Russian", "English", "Ukrainian")

  /** the book's words and the sentence of the language read from them */
  def sentences(rules: Rules): Vector[Pair] =
    val laws = rules.solvers.values.toVector.flatMap(d => (d.from, d.solver) match
      case (Some(s), f: Formula) => Some(s.quote -> s"${f.left} = ${f.right}")
      case _ => None)
    val clauses = rules.clauses.flatMap(c => c.from.map(_.quote -> c.copy(from = None).term.toString))
    (laws ++ clauses).filter(_._1.nonEmpty).distinctBy(_._1).sortBy(_._1)
      .map((quote, sentence) => Pair(s"$write\n$quote", sentence))
  val write: String = "Write these words of a book in its Prolog:"

  /** goals the laws answer: a quantity of a law, and of its other quantities each is known, or found by another law */
  def goals(rules: Rules, count: Int, seed: Int): Vector[Exam.Reading] =
    val rnd = Random(seed)
    val laws = rules.solvers.toVector.sortBy(_._1.toString).map(_._2.solver).collect { case f: Formula => f }
    def value(d: Dim) = Quantity(Quantity.parse(numbers(rnd.nextInt(numbers.size))).get.value, d)
    /** the known of a way to `target`; `met`: what is being found, asked for nothing on the way */
    def way(target: (String, Dim), met: Set[String], deep: Int): Option[Map[String, Quantity]] =
      rnd.shuffle(laws.filter(l => l.places.contains(target) && !l.places.exists(p => met(p._1)))).headOption.map { l =>
        l.places.filter(p => p != target && !p._2.isNone).foldLeft(Map.empty[String, Quantity])((known, p) =>
          val further = if deep > 0 && rnd.nextInt(3) == 0 then way(p, met + target._1, deep - 1) else None
          further.fold(known.updated(p._1, value(p._2)))(_ ++ known)) }
    val quantities = laws.flatMap(_.places).filterNot(_._2.isNone).distinct
    Iterator.continually(quantities(rnd.nextInt(quantities.size))).take(if quantities.isEmpty then 0 else count * 20)
      .flatMap(t => way(t, Set.empty, 1).map(Exam.Reading(t._1, _)))
      .filter(r => r.known.nonEmpty && !r.known.contains(r.target) &&
        rules.joined.ways(r.target, r.known, Set.empty, Vector.empty).found.nonEmpty)
      .distinctBy(r => (r.target, r.known.keySet)).take(count).toVector
  private val numbers = Vector("2", "3", "4", "5", "8", "10", "12", "20", "25", "40", "50", "100")

  private def worded[R[_]](g: Exam.Reading, language: String)(using In[Llm, R]): Option[String] ! R =
    val known = g.known.toVector.sortBy(_._1).map((n, q) => s"- ${n.replace('_', ' ')}: ${Functions.shown(q)}")
    val text = s"Write one exercise of a physics textbook in $language: a short situation with things in it, two " +
      s"sentences at most. It gives these values and no other:\n${known.mkString("\n")}\nIt asks for: " +
      s"${g.target.replace('_', ' ')}. Say each value in the words of the situation, the numbers in digits. Do not " +
      "solve it, give no formula and no hint. Reply with the exercise alone."
    Llm.complete[R](Reader.say(text, 200)).map { f =>
      val said = f.reply.content.trim.replaceAll("\\s+", " ")
      def found(s: String) = number.findAllIn(s).map(_.replace(',', '.')).toVector.sorted
      Option.when(said.nonEmpty && !said.contains('_') && !said.contains('=') &&
        found(said) == g.known.values.toVector.flatMap(q => found(Functions.shown(q).takeWhile(_ != ' '))).sorted)(
        said) }
  private val number = "(?:^|\\b)[0-9]+(?:[.,][0-9]+)?".r
