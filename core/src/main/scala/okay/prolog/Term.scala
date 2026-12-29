package okay.prolog

import okay.calc.{Quantity, Rational, Units}

/** A TERM: a variable, a number with its unit, a text, a name with its arguments (an atom has none). A name may carry
 * the index of its meaning: `bank#2` (specs/concept.md §4) */
enum Term:
  /** `at` tells the uses of one clause apart; 0 is as written */
  case Var(name: String, at: Int)
  case Num(value: Quantity)
  case Text(value: String)
  case Struct(name: String, args: Vector[Term])

  def vars: Vector[Var] = this match
    case v: Var          => Vector(v)
    case Struct(_, args) => args.flatMap(_.vars).distinct
    case _               => Vector.empty
  def numbers: Vector[Quantity] = this match
    case Num(q)          => Vector(q)
    case Struct(_, args) => args.flatMap(_.numbers)
    case _               => Vector.empty
  def renamed(at: Int): Term = this match
    case Var(n, _)       => Var(n, at)
    case Struct(n, args) => Struct(n, args.map(_.renamed(at)))
    case other           => other
  override def toString: String = Term.show(this, 1250)

/** a predicate: its name and how many arguments it has */
final case class Key(name: String, arity: Int):
  override def toString: String = s"$name/$arity"

object Term:
  def atom(name: String): Term = Struct(name, Vector.empty)
  def of(name: String, args: Term*): Term = Struct(name, args.toVector)
  def number(r: Rational): Term = Num(Quantity(r, okay.calc.Dim.none))
  val nil: Term = atom("[]")
  def list(xs: Seq[Term]): Term = xs.foldRight(nil)((x, rest) => of(".", x, rest))
  /** the elements, when it is a whole list */
  def elements(t: Term): Option[Vector[Term]] = t match
    case Struct("[]", Vector())        => Some(Vector.empty)
    case Struct(".", Vector(x, rest)) => elements(rest).map(x +: _)
    case _                            => None

  /** an operator: its power, and what its two sides may have */
  final case class Op(power: Int, left: Int, right: Int)
  val infix: Map[String, Op] =
    def both(p: Int) = Op(p, p - 1, p - 1)
    def right(p: Int) = Op(p, p - 1, p)
    def left(p: Int) = Op(p, p, p - 1)
    Map("@" -> both(1250), "when" -> both(1225), ":-" -> both(1200), ";" -> right(1100), "->" -> right(1050),
      "," -> right(1000),
      ":" -> right(200), "+" -> left(500), "-" -> left(500), "*" -> left(400), "/" -> left(400), "^" -> right(200)) ++
      Vector("=", "\\=", "is", "<", ">", "=<", ">=", "=:=").map(_ -> both(700))
  val prefix: Map[String, Op] = Map(":-" -> Op(1200, 0, 1199), "not" -> Op(900, 0, 900), "~" -> Op(900, 0, 900),
    "-" -> Op(200, 0, 200))

  private val plain = "[a-z][A-Za-z0-9_]*(#[0-9]+)?".r
  def name(n: String): String =
    if plain.matches(n) || n == "[]" then n else "'" + n.replace("\\", "\\\\").replace("'", "\\'") + "'"
  def text(s: String): String =
    "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\n", "\\n") + "\""
  private val units = Vector("1", "m", "kg", "s", "m/s", "m/s^2", "N", "J", "W", "Pa", "m^2", "m^3", "kg/m^3", "A",
    "V", "ohm", "C", "K", "mol", "Hz").flatMap(u => Units.parse(u).map(_.dim -> u)).distinctBy(_._1).toMap
  def show(q: Quantity): String =
    val n = if q.value.d == 1 then q.value.n.toString else decimal(q.value).getOrElse(s"${q.value.n}/${q.value.d}")
    if q.dim.isNone then n else s"$n[${units.getOrElse(q.dim, q.dim.toString.replace("·", "*"))}]"
  /** its digits, when they end */
  private def decimal(r: Rational): Option[String] =
    def strip(d: BigInt, p: Int): BigInt = if d % p == 0 then strip(d / p, p) else d
    Option.when(strip(strip(r.d, 2), 5) == 1)(
      java.math.BigDecimal(r.n.bigInteger).divide(java.math.BigDecimal(r.d.bigInteger)).toPlainString)

  def show(t: Term, most: Int): String = t match
    case Var(n, at)  => if at == 0 then n else s"${n}_$at"
    case Num(q)      => show(q)
    case Text(s)     => text(s)
    case Struct(".", Vector(_, _)) =>
      def items(t: Term): (Vector[String], Option[Term]) = t match
        case Struct(".", Vector(x, rest)) => val (xs, end) = items(rest); (show(x, 999) +: xs, end)
        case Struct("[]", Vector())       => (Vector.empty, None)
        case other                        => (Vector.empty, Some(other))
      val (xs, end) = items(t)
      s"[${xs.mkString(", ")}${end.fold("")(e => s" | ${show(e, 999)}")}]"
    case Struct(n, Vector(a, b)) if infix.contains(n) =>
      val op = infix(n)
      val sign = n match { case "," => ", "; case ":" | "^" => n; case _ => s" $n " }
      closed(s"${show(a, op.left)}$sign${show(b, op.right)}", op.power > most)
    case Struct(n, Vector(a)) if prefix.contains(n) =>
      closed(s"$n ${show(a, prefix(n).right)}", prefix(n).power > most)
    case Struct(n, Vector()) => name(n)
    case Struct(n, args)     => s"${name(n)}(${args.map(show(_, 999)).mkString(", ")})"
  private def closed(s: String, brackets: Boolean) = if brackets then s"($s)" else s
