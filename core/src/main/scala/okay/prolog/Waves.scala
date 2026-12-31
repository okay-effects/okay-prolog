package okay.prolog

import okay.calc.{Dim, Expr, Quantity, Rational}
import scala.math.*

/** THE SCHRÖDINGER EQUATION ALONG ONE LINE, SOLVED BY NUMBERS: a solver whose answers are facts on demand.
 * - `wave_level(Potential, Mass, N, Energy)`: the N-th energy a bound particle may have, the lowest is 1;
 * - `wave_part(Potential, Mass, N, From, To, P)`: how probably it is found there, on the N-th level;
 * - `wave_through(Potential, Mass, Energy, T)`: how probably a particle that comes from the left passes.
 *
 * The potential is data: `well([piece(From, To, V), …], Left, Right)`, where `Left` and `Right` are what there is
 * beyond the pieces, a `wall` or an energy, and `V` is an energy or `field("k * x^2 / 2", [k = 5[N/m]])`; such a field
 * alone is the whole line.
 *
 * HOW: the line is cut into cells, in each the potential is taken as constant, and there the wave is exact: a sine or
 * an exponential. The number of zeros of the wave of energy E is the number of levels below E, so a level is found by
 * halving and none is passed over. Pieces of a constant potential are exact, a field is cut finer and finer, and what
 * the cuts still change is told as the error */
object Waves:
  val level: Key = Key("wave_level", 4)
  val part: Key = Key("wave_part", 6)
  val through: Key = Key("wave_through", 4)
  val keys: Set[Key] = Set(level, part, through)

  private val hbar = 6.62607015e-34 / (2 * Pi)
  private def dim(unit: String): Dim = Quantity.parse(s"1 $unit").get.dim
  private val (metre, joule, kilogram) = (dim("m"), dim("J"), dim("kg"))
  private val number: Dim = Quantity.parse("1").get.dim

  /** from `a` to `b` the potential `v`; `even`: the same all over */
  private final case class Piece(a: Double, b: Double, v: Double => Double, even: Boolean)
  /** the pieces, and what is beyond them: None is a wall */
  private final case class Line(pieces: Vector[Piece], left: Option[Double], right: Option[Double]):
    def exact: Boolean = pieces.forall(_.even)
    def from: Double = pieces.head.a
    def to: Double = pieces.last.b
  private enum Potential:
    case Pieces(line: Line)
    case Field(v: Double => Double)

  private type Or[A] = Either[String, A]

  def answer(goal: Term.Struct): World.Reply =
    val got: Or[(Double, Double)] = (goal.name, goal.args) match
      case ("wave_level", Vector(v, m, n, _)) =>
        for p <- potential(v); m <- positive(m, kilogram, "the mass"); n <- whole(n)
          r <- numbers(p, m, n, (_, e) => Right(e)) yield r
      case ("wave_part", Vector(v, m, n, a, b, _)) =>
        for p <- potential(v); m <- positive(m, kilogram, "the mass"); n <- whole(n)
          a <- value(a, metre, "where it begins"); b <- value(b, metre, "where it ends")
          _ <- Either.cond(a < b, (), "it ends before it begins")
          r <- numbers(p, m, n, (w, e) => w.part(e, a, b)) yield r
      case ("wave_through", Vector(v, m, e, _)) =>
        for p <- potential(v); m <- positive(m, kilogram, "the mass"); e <- value(e, joule, "the energy")
          line <- p match
            case Potential.Pieces(l) => Right(l)
            case Potential.Field(_) => Left("what comes from far away needs an even potential there")
          r <- finer(line.exact, c => new Wave(line, m, c, Vector.empty).through(e)) yield r
      case _ => Left(s"no wave is asked by $goal")
    got.fold(World.Reply.unknown, (x, error) =>
      val unit = if goal.name == "wave_level" then joule else number
      World.Reply(Vector(World.Known(Term.Struct(goal.name, goal.args.init :+ Term.Num(Quantity(rational(x), unit))),
        Vector(Assumption("rounded", s"the wave equation solved by numbers, ${told(error)}"))))))

  private def told(error: Double): String = s"right to about 1 part in 10^${floor(-log10(max(error, 1e-10))).toInt}"
  private def rational(x: Double): Rational =
    Rational.parse(BigDecimal(x).round(java.math.MathContext(12)).bigDecimal.toPlainString).get

  // ---- what is asked

  private def value(t: Term, d: Dim, what: String): Or[Double] = t match
    case Term.Num(q) if q.dim == d || (q.value.isZero && q.dim.isNone) => Right(q.value.toBigDecimal.toDouble)
    case other => Left(s"$what is not measured as it should be: $other")
  private def positive(t: Term, d: Dim, what: String): Or[Double] =
    value(t, d, what).filterOrElse(_ > 0, s"$what is not above zero")
  private def whole(t: Term): Or[Int] = value(t, number, "the number of the level")
    .filterOrElse(n => n >= 1 && n <= 1000 && n == rint(n), "the levels are counted 1, 2, 3, …").map(_.toInt)

  private def potential(t: Term): Or[Potential] = t match
    case Term.Struct("field", _) => field(t).map(Potential.Field(_))
    case Term.Struct("well", Vector(ps, l, r)) =>
      for
        pieces <- Term.elements(ps).filter(_.nonEmpty).toRight("a list of pieces was expected").flatMap(each(_)(piece))
        _ <- pieces.zip(pieces.drop(1)).find((x, y) => abs(x.b - y.a) > 1e-9 * abs(x.b - x.a))
          .map(_ => "the pieces do not join").toLeft(())
        left <- beyond(l)
        right <- beyond(r)
      yield Potential.Pieces(Line(pieces, left, right))
    case other => Left(s"$other is no potential: a well or a field was expected")
  private def beyond(t: Term): Or[Option[Double]] =
    if t == Term.atom("wall") then Right(None) else value(t, joule, "the energy beyond").map(Some(_))
  private def piece(t: Term): Or[Piece] = t match
    case Term.Struct("piece", Vector(a, b, v)) =>
      for
        a <- value(a, metre, "where a piece begins")
        b <- value(b, metre, "where a piece ends")
        _ <- Either.cond(a < b, (), "a piece ends before it begins")
        p <- v match
          case Term.Struct("field", _) => field(v).map(Piece(a, b, _, false))
          case _ => value(v, joule, "the energy of a piece").map(e => Piece(a, b, _ => e, true))
      yield p
    case other => Left(s"piece(From, To, Energy) was expected, found $other")
  private def each[A, B](xs: Vector[A])(f: A => Or[B]): Or[Vector[B]] =
    xs.foldLeft[Or[Vector[B]]](Right(Vector.empty))((acc, x) => acc.flatMap(all => f(x).map(all :+ _)))
  /** `field("k * x^2 / 2", [k = 5[N/m]])`: an energy, by where it is, `x` */
  private def field(t: Term): Or[Double => Double] = t match
    case Term.Struct("field", Vector(Term.Text(text), ps)) =>
      for
        named <- Term.elements(ps).toRight("a list of `name = value` was expected").flatMap(each(_) {
          case Term.Struct("=", Vector(Term.Struct(n, Vector()), Term.Num(q))) => Right(n -> q)
          case other => Left(s"name = value was expected, found $other") })
        e <- Expr.parse(text)
        d <- Expr.dim(e, named.map((n, q) => n -> q.dim).toMap + ("x" -> metre))
        _ <- Either.cond(d == joule, (), s"\"$text\" is no energy")
        f <- function(e, named.map((n, q) => n -> q.value.toBigDecimal.toDouble).toMap)
      yield f
    case other => Left(s"field(\"energy by x\", [name = value]) was expected, found $other")
  private def function(e: Expr, at: Map[String, Double]): Or[Double => Double] =
    def two(a: Expr, b: Expr)(f: (Double, Double) => Double) =
      for x <- function(a, at); y <- function(b, at) yield (t: Double) => f(x(t), y(t))
    def one(a: Expr)(f: Double => Double) = function(a, at).map(x => (t: Double) => f(x(t)))
    e match
      case Expr.Var("x") => Right(identity)
      case Expr.Var(n) => at.get(n).map(v => (_: Double) => v).toRight(s"$n is not told")
      case Expr.Num(v) => { val x = v.toBigDecimal.toDouble; Right(_ => x) }
      case Expr.Lit(q) => { val x = q.value.toBigDecimal.toDouble; Right(_ => x) }
      case Expr.Add(a, b) => two(a, b)(_ + _)
      case Expr.Sub(a, b) => two(a, b)(_ - _)
      case Expr.Mul(a, b) => two(a, b)(_ * _)
      case Expr.Div(a, b) => two(a, b)(_ / _)
      case Expr.Pow(a, k) => one(a)(pow(_, k))
      case Expr.PowE(a, b) => two(a, b)(pow)
      case Expr.Sqrt(a) => one(a)(sqrt)
      case Expr.Call("pi", _) => Right(_ => Pi)
      case Expr.Call("abs", Vector(a)) => one(a)(abs)
      case Expr.Call("exp", Vector(a)) => one(a)(exp)
      case Expr.Call("sin", Vector(a)) => one(a)(sin)
      case Expr.Call("cos", Vector(a)) => one(a)(cos)
      case other => Left(s"$other is not known to the solver of waves")

  // ---- how fine

  /** a value and the error left: cut twice and four times as fine, the error of the cuts goes with their square */
  private def finer(exact: Boolean, at: Int => Or[Double]): Or[(Double, Double)] =
    if exact then at(1).map(_ -> 1e-10)
    else for a <- at(400); b <- at(800); c <- at(1600)
      (r, s) = (b + (b - a) / 3, c + (c - b) / 3)
      error = if s == 0 then abs(r) else abs((s - r) / s)
      _ <- Either.cond(!error.isNaN && error < 1e-3, (), "the numbers do not settle, however fine the line is cut")
    yield s -> error

  private def numbers(p: Potential, m: Double, n: Int, of: (Wave, Double) => Or[Double]): Or[(Double, Double)] =
    def at(line: Line)(cuts: Int) = { val w = new Wave(line, m, cuts, Vector.empty); w.level(n).flatMap(of(w, _)) }
    p match
      case Potential.Pieces(line) => finer(line.exact, at(line))
      case Potential.Field(v) => reach(v, m, n).flatMap(l => finer(false, at(boxed(v, l))))
  private def boxed(v: Double => Double, l: Double) = Line(Vector(Piece(-l, l, v, false)), None, None)
  /** HOW FAR A FIELD MUST BE FOLLOWED: walls so far off that putting them twice as far changes nothing. The first guess
   * is where the field is as strong as a wave of that length */
  private def reach(v: Double => Double, m: Double, n: Int): Or[Double] =
    def strong(l: Double) = v(l) + v(-l) - 2 * v(l * 1e-6) > hbar * hbar / (m * l * l)
    val scale = (-20 to 20).map(pow(10, _)).find(strong).toRight("the field holds nothing")
    // the cells stay as wide as they were: what changes is due to the walls alone
    def at(l: Double, cuts: Int) = new Wave(boxed(v, l), m, cuts, Vector.empty).level(n)
    def go(l: Double, left: Int): Or[Double] =
      for near <- at(l, 500); far <- at(2 * l, 1000)
        r <- if abs(far - near) <= 1e-8 * abs(far - v(l * 1e-6)) then Right(l)
          else if left == 0 then Left("the field holds no such level")
          else go(2 * l, left - 1)
      yield r
    scale.flatMap(go(_, 12))

  // ---- the wave

  /** where a wave has got to: its height, its slope, and by which power of e both were made smaller */
  private final case class At(u: Double, s: Double, scale: Double)

  private final class Wave(line: Line, m: Double, cuts: Int, marks: Vector[Double]):
    private val c = 2 * m / (hbar * hbar)
    private final case class Cell(a: Double, b: Double, v: Double):
      def h: Double = b - a
    private val cells: Vector[Cell] = line.pieces.flatMap { p =>
      val count = if p.even then 1 else max(cuts * ((p.b - p.a) / (line.to - line.from)), 8.0).toInt
      val edges = ((0 to count).map(i => p.a + (p.b - p.a) * i / count) ++ marks.filter(x => x > p.a && x < p.b))
        .distinct.sorted
      edges.zip(edges.drop(1)).map((a, b) => Cell(a, b, p.v((a + b) / 2))) }
    private val lowest = cells.map(_.v).min

    /** through one cell, and the zeros met on the way */
    private def step(at: At, v: Double, h: Double, e: Double): (At, Int) =
      val q = c * (e - v)
      if q * h * h > 1e-12 then
        val k = sqrt(q)
        val (co, si) = (cos(k * h), sin(k * h))
        val phase = atan2(at.u * k, at.s)
        (even(At(at.u * co + at.s / k * si, -at.u * k * si + at.s * co, at.scale), h),
          (floor((phase + k * h) / Pi) - floor(phase / Pi)).toInt)
      else
        val k = sqrt(max(-q, 0))
        val fall = exp(-2 * k * h)
        // e^(kh) is taken out: beyond a high barrier no number would hold it
        val (co, si) = ((1 + fall) / 2, if k * h < 1e-6 then h else (1 - fall) / 2 / k)
        val u = at.u * co + at.s * si
        (even(At(u, at.u * k * k * si + at.s * co, at.scale + k * h), h),
          if at.u * u < 0 || (u == 0 && at.u != 0) then 1 else 0)
    private def even(at: At, h: Double): At =
      val size = abs(at.u) + abs(at.s) * h
      if size == 0 || (size > 1e-6 && size < 1e6) then at else At(at.u / size, at.s / size, at.scale + log(size))

    private def fall(e: Double, v: Double) = sqrt(max(c * (v - e), 0))
    private def start(beyond: Option[Double], e: Double) = beyond.fold(At(0, 1, 0))(v => At(1, fall(e, v), 0))
    /** how many levels are below `e` */
    private def below(e: Double): Int =
      val (at, zeros) = cells.foldLeft((start(line.left, e), 0)) { case ((at, n), cell) =>
        val (next, more) = step(at, cell.v, cell.h, e); (next, n + more) }
      // beyond the last piece it may cross once more, before it grows for ever
      zeros + line.right.fold(0)(v => if (at.s + fall(e, v) * at.u) * at.u < 0 then 1 else 0)

    def level(n: Int): Or[Double] =
      val brim = (line.left ++ line.right).minOption
      val unit = Pi * Pi / (c * (line.to - line.from) * (line.to - line.from))
      val top = brim.fold(Iterator.iterate(lowest + unit * n * n)(e => lowest + 2 * (e - lowest))
        .take(200).find(below(_) >= n))(b => Some(b).filter(b => b > lowest && below(b) >= n))
      top.toRight(brim.fold(s"no level $n was found")(b =>
        s"it holds ${if b > lowest then below(b) else 0} levels, and no level $n")).map { t =>
        var (lo, hi) = (lowest, t)
        for _ <- 1 to 200 if hi - lo > 1e-15 * abs(hi - lowest) do
          val mid = lo + (hi - lo) / 2
          if below(mid) >= n then hi = mid else lo = mid
        lo + (hi - lo) / 2 }

    /** the square of the wave over a cell, by its height and slope where the cell begins */
    private def square(at: At, cell: Cell, e: Double): Double =
      val (q, h) = (c * (e - cell.v), cell.h)
      if q * h * h > 1e-8 then
        val k = sqrt(q)
        val phase = atan2(at.u * k, at.s)
        (at.u * at.u + at.s * at.s / q) / 2 * (h - (sin(2 * (phase + k * h)) - sin(2 * phase)) / (2 * k))
      else if q * h * h > -1e-8 then at.u * at.u * h + at.u * at.s * h * h + at.s * at.s * h * h * h / 3
      else
        val k = sqrt(-q)
        val (p, r) = ((at.u + at.s / k) / 2, (at.u - at.s / k) / 2)
        // the part that grows and the part that falls
        p * p * expm1(2 * k * h) / (2 * k) - r * r * expm1(-2 * k * h) / (2 * k) + 2 * p * r * h

    /** how much of the wave of the level `e` is between `a` and `b`: from both ends towards the middle, for a wave that
     * must die away cannot be followed to where it does */
    def part(e: Double, a: Double, b: Double): Or[Double] =
      // cells so narrow that no exponential runs over, and cut where the stretch begins and ends
      val narrow = line.pieces.flatMap { p =>
        val many = if !p.even then 1 else min(1 + (sqrt(c * abs(e - p.v(p.a))) * (p.b - p.a)).toInt, 2000)
        (1 until many).map(i => p.a + (p.b - p.a) * i / many) }
      new Wave(line, m, cuts, narrow ++ Vector(a, b)).within(e, a, b)
    private def within(e: Double, a: Double, b: Double): Or[Double] =
      val there = cells.scanLeft(start(line.left, e))((at, cell) => step(at, cell.v, cell.h, e)._1)
      // the same from the right, in a mirror
      val back = cells.scanRight(start(line.right, e))((cell, at) => step(at, cell.v, cell.h, e)._1)
        .map(at => at.copy(s = -at.s))
      // they meet where the wave is strong from both sides: deep in the well
      val meet = cells.indices.drop(1).maxByOption(i => c * (e - max(cells(i - 1).v, cells(i).v)) * 1e-9 +
        abs(there(i).u * back(i).u) / (size(there(i), e) * size(back(i), e))).getOrElse(0)
      val (x, y) = (there(meet), back(meet))
      val off = abs(x.u * y.s - x.s * y.u) / (size(x, e) * size(y, e)) / sqrt(c * (e - lowest))
      def weight(from: At, of: At) = exp(2 * (from.scale - of.scale)) / (size(of, e) * size(of, e))
      val left = cells.zipWithIndex.take(meet).map((cell, i) => cell -> square(there(i), cell, e) * weight(there(i), x))
      // a cell is told by its beginning also where the wave came from the right
      val right = cells.zipWithIndex.drop(meet).map((cell, i) => cell -> square(back(i), cell, e) * weight(back(i), y))
      def tail(beyond: Option[Double], at: At, of: At, upTo: Double) = beyond.fold(0.0) { v =>
        val k = fall(e, v)
        if k == 0 || upTo <= 0 then 0.0 else at.u * at.u / (2 * k) * -expm1(-2 * k * upTo) * weight(at, of) }
      val all = (left ++ right).map(_._2).sum + tail(line.left, there.head, x, Double.PositiveInfinity) +
        tail(line.right, back.last, y, Double.PositiveInfinity)
      val here = (left ++ right).collect { case (cell, w) if cell.a >= a && cell.b <= b => w }.sum +
        tail(line.left, there.head, x, line.from - a) - tail(line.left, there.head, x, line.from - b) +
        tail(line.right, back.last, y, b - line.to) - tail(line.right, back.last, y, a - line.to)
      if off > 1e-4 then Left("two levels are too near to one another to tell their waves apart")
      else Either.cond(all > 0 && !all.isInfinite, min(max(here / all, 0), 1), "the wave could not be followed")
    /** the height a wave would have at its strongest, if it went on as a sine */
    private def size(at: At, e: Double) = sqrt(at.u * at.u + at.s * at.s / (c * (e - lowest)))

    /** A PARTICLE COMES FROM THE LEFT: the wave that goes away on the right is followed back to what came */
    def through(e: Double): Or[Double] = (line.left, line.right) match
      case (Some(l), Some(r)) if e > l && e > r =>
        val (kl, kr) = (sqrt(c * (e - l)), sqrt(c * (e - r)))
        // its two parts, a cosine and a sine; both backwards, in a mirror
        def back(at: At) = cells.foldRight(at)((cell, at) => step(at, cell.v, cell.h, e)._1)
        val (re, im) = (back(At(1, 0, 0)), back(At(0, -kr, 0)))
        val top = max(re.scale, im.scale)
        def of(at: At) = { val f = exp(at.scale - top); (at.u * f, -at.s * f) }
        val ((u, us), (w, ws)) = (of(re), of(im))
        // what came: (wave + slope / (i k)) / 2
        val came = (pow(u + ws / kl, 2) + pow(w - us / kl, 2)) / 4
        Right(kr / kl / came * exp(-2 * top))
      case (Some(_), Some(_)) => Left("with so little energy it is not free on both sides")
      case _ => Left("nothing passes a wall")
