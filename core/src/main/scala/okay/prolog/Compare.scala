package okay.prolog

import okay.calc.{Dim, Quantity, Rational, Units}

/** A CONDITION THAT COMPARES QUANTITIES as a book says it, "if u is much less than c": who reads chooses the two
 * quantities and one of these words, and the comparison is written by code. The words must be the book's */
object Compare:
  /** what is "much less" when it is computed: less than a tenth. There what a formula of low speeds leaves out is under
   * one part in a hundred */
  private final case class Relation(op: String, times: String, words: Vector[String])
  private val far = Vector("much", "far", "low", "slow", "small", "negligib", "near", "close", "≪", "<<")
  private val relations: Map[String, Relation] = Map(
    "far_below" -> Relation("<", "1/10 * ", far),
    "below" -> Relation("<", "", Vector("less", "below", "under", "small", "slower", "low", "<")),
    "above" -> Relation(">", "", Vector("greater", "more", "above", "over", "large", "exceed", "faster", "high", ">")),
    "far_above" -> Relation(">", "10 * ", Vector("much", "far", "high", "large", "≫", ">>")))
  val names: Vector[String] = Vector("far_below", "below", "above", "far_above")

  /** whether a sentence may say where a law ends */
  def mayEnd(line: String): Boolean =
    val said = line.toLowerCase.split("[^a-z≪]+").toSet
    Vector("much", "low", "small", "slow", "near", "close", "negligible", "≪", "approximation").exists(said)

  /** as it is proposed: the relation, its two quantities, the book's words */
  def said(relation: String, what: String, than: String, words: String): Term =
    Term.Struct(relation, Vector(Term.atom(what), Term.atom(than), Term.Text(words)))

  /** the comparison, if the words quoted say one and the two quantities are measured alike; `dims`: those known */
  def read(t: Term, dims: Map[String, Dim]): Option[Either[String, (Term, String)]] = t match
    case Term.Struct(r, Vector(Term.Struct(a, Vector()), Term.Struct(b, Vector()), Term.Text(words)))
        if relations.contains(r) =>
      // "it breaks down near the speed of light": what holds below a border it may not come near holds far below it
      val nearly = r == "below" && far.exists(words.toLowerCase.contains)
      val Relation(op, times, by) = relations(if nearly then "far_below" else r)
      Some(
        if a == b then Left("a quantity is not compared with itself")
        else if !by.exists(words.toLowerCase.contains) then
          Left(s"the words of its condition do not say that $a is ${r.replace('_', ' ')} $b")
        else if !dims.contains(b) then Left(s"'$b' is no quantity named already")
        else if dims.get(a).exists(_ != dims(b)) then Left(s"'$a' and '$b' are measured differently")
        else Parse.term(s"$a $op $times$b").map(_ -> words))
    case _ => None

  def parts(t: Term): Vector[Term] = t match
    case Term.Struct(",", Vector(a, b)) => parts(a) ++ parts(b)
    case _ => Vector(t)
  /** the parts of a condition that compare, and the others */
  def split(when: Option[Term]): (Vector[Term], Vector[Term]) =
    when.toVector.flatMap(parts).partition {
      case Term.Struct(op, Vector(_, _)) => Solve.comparisons(op)
      case _ => false }
  /** the parts that say how far a law holds: an equality says of which one thing it is */
  def ends(when: Option[Term]): Vector[Term] = split(when)._1.filterNot(equality)
  def equality(t: Term): Boolean = t match
    case Term.Struct("=:=", _) => true
    case _ => false
  /** "THE OBJECT'S SPEED EQUALS THE SPEED OF LIGHT": what is said to equal a constant is compared where it is known,
   * for a model granted it to a proton at 0.6 of it. `names`: the quantities there are, measured as the constant is */
  def constant(said: String, constants: Vector[String], names: String => Vector[String]): Option[Term] =
    def words(s: String) = s.toLowerCase.split("[^a-z]+").toSet.filter(_.nonEmpty)
    constants.flatMap { c =>
      s"(?i)^([^,;:]*?) (?:equals|is equal to|is) (?:the )?${c.replace('_', ' ')}\\b".r.findFirstMatchIn(said)
        .map(m => words(Joined.size(words(m.group(1)).mkString("_")))).flatMap(ws => names(c)
          .filter(n => words(Joined.size(n)).subsetOf(ws)).sortBy(n => (-words(n).size, n)).headOption)
        .map(n => Term.of("=:=", Term.atom(n), Term.atom(c))) }.headOption

  /** the quantities a comparison measures against, and those it measures */
  def border(t: Term): Set[String] = sides(t)._2
  def spoken(t: Term): Set[String] = sides(t)._1
  private def sides(t: Term): (Set[String], Set[String]) =
    def names(t: Term): Set[String] = t match
      case Term.Struct(n, Vector()) => Set(n)
      case Term.Struct(_, args) => args.flatMap(names).toSet
      case _ => Set.empty
    t match
      case Term.Struct(_, Vector(a, b)) => (names(a), names(b))
      case _ => (Set.empty, Set.empty)
  def all(parts: Vector[Term]): Option[Term] = parts.reduceRightOption((a, b) => Term.of(",", a, b))
  /** a comparison nobody can compute is asked in words */
  def asked(t: Term): Term = Joined.holds(t.toString.replace("1 / 10 * ", "1/10 of ").replace('_', ' '))

/** THE CONSTANTS THE UNITS ARE DEFINED BY: exact, and in no book's keeping */
object Constants:
  val si: Rules = Rules.none.copy(defaults = Vector(
    ("speed_of_light", Rational(BigInt(299792458)), "m/s", "the metre is defined by it"),
    ("planck_constant", Rational(BigInt(662607015), BigInt(10).pow(42)), "J*s", "the kilogram is defined by it"),
    ("elementary_charge", Rational(BigInt(1602176634), BigInt(10).pow(28)), "C", "the ampere is defined by it"),
    ("boltzmann_constant", Rational(BigInt(1380649), BigInt(10).pow(29)), "J/K", "the kelvin is defined by it"),
    ("gas_constant", Rational(BigInt("831446261815324"), BigInt(10).pow(14)), "J/(mol*K)",
      "it is the Boltzmann constant for a mole, and both are exact by definition"))
    .map((name, value, unit, why) => Default(name, Quantity(value, Units.parse(unit).get.dim), None,
      Some(Source("said", why, "SI")))))
