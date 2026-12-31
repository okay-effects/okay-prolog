package okay.prolog

import okay.scala3.*
import scala.math.*

/** the solver of waves against what is known without it: the levels and the passages that have a formula */
class WavesSuite extends munit.FunSuite:
  private val h = 6.62607015e-34
  private val hbar = h / (2 * Pi)
  private val m = 9.1093837e-31
  private val nm = 1e-9
  private def n(x: Double, unit: String) = s"${BigDecimal(x).bigDecimal.toPlainString}[$unit]"
  private def ask(goal: String, rules: String = ""): Answers =
    run(Solve.ask[Pure](Rules.parse(rules).fold(w => fail(w), identity),
      Parse.term(goal).fold(w => fail(w), identity))((_, _) => pure(World.Reply.unknown("nobody"))))
  private def value(a: Answers): Double = a.ways match
    case Vector(w) => w.values("V") match
      case Term.Num(q) => q.value.toBigDecimal.toDouble
      case other => fail(s"a number was expected: $other")
    case ways => fail(s"one answer was expected: $ways, ${a.open}")
  private def near(got: Double, want: Double, part: Double = 1e-7)(using munit.Location): Unit =
    assert(abs(got - want) <= part * abs(want), s"$got, and not $want")

  private def level(v: String, k: Int) = s"wave_level($v, ${n(m, "kg")}, $k, V)"
  private def piece(a: Double, b: Double, v: Double) = s"piece(${n(a, "m")}, ${n(b, "m")}, ${n(v, "J")})"
  private def well(pieces: String, left: String = "wall", right: String = "wall") = s"well([$pieces], $left, $right)"
  private val box = well(piece(0, nm, 0))
  private def part(v: String, k: Int, a: Double, b: Double) =
    s"wave_part($v, ${n(m, "kg")}, $k, ${n(a, "m")}, ${n(b, "m")}, V)"
  private val spring = 50.0
  private val field = s"""field("1/2 * k * x^2", [k = ${n(spring, "N/m")}])"""
  private val quantum = hbar * sqrt(spring / m)

  test("a box: h^2 n^2 / (8 m L^2), and no level passed over") {
    for k <- Vector(1, 2, 3, 10, 100) do near(value(ask(level(box, k))), k * k * h * h / (8 * m * nm * nm))
    // cut in two it is the same box
    near(value(ask(level(well(s"${piece(0, 0.3 * nm, 0)}, ${piece(0.3 * nm, nm, 0)}"), 7))),
      49 * h * h / (8 * m * nm * nm))
  }

  test("an oscillator: hbar w (n - 1/2), its walls found by the solver") {
    for k <- Vector(1, 2, 5, 20) do near(value(ask(level(field, k))), quantum * (k - 0.5), 1e-5)
  }

  test("a well of finite depth: its levels satisfy its own equation, and there are as many as it holds") {
    val depth = 3e-19
    val v = well(piece(0, nm, 0), n(depth, "J"), n(depth, "J"))
    // k L = n pi - 2 asin(k / k0)
    val k0 = sqrt(2 * m * depth) / hbar
    val many = ceil(k0 * nm / Pi).toInt
    for i <- 1 to many do
      val k = sqrt(2 * m * value(ask(level(v, i)))) / hbar
      near(k * nm + 2 * asin(k / k0), i * Pi)
    val more = ask(level(v, many + 1))
    assertEquals((more.verdict, more.ways.size), (Verdict.Unknown, 0))
    assert(more.open.exists(_.contains(s"it holds $many levels")), more.open.toString)
  }

  test("where it is found: halves by symmetry, a part by its formula, the tails of a finite well") {
    for k <- 1 to 4 do near(value(ask(part(box, k, 0, nm / 2))), 0.5)
    near(value(ask(part(box, 1, 0, nm / 4))), 0.25 - 1 / (2 * Pi))
    near(value(ask(part(field, 1, 0, 1))), 0.5, 1e-5)
    // within the place where a slow body would turn back: erf(1)
    val turn = sqrt(hbar / sqrt(spring * m))
    near(value(ask(part(field, 1, -turn, turn))), 0.8427007929, 1e-4)
    val depth = 3e-19
    val v = well(piece(0, nm, 0), n(depth, "J"), n(depth, "J"))
    val e = value(ask(level(v, 1)))
    val (k, q) = (sqrt(2 * m * e) / hbar, sqrt(2 * m * (depth - e)) / hbar)
    // cos inside, an exponential outside
    val c = pow(cos(k * nm / 2), 2) / q
    val inside = nm / 2 + sin(k * nm) / (2 * k)
    near(value(ask(part(v, 1, 0, nm))), inside / (inside + c))
    near(value(ask(part(v, 1, nm, 1))), c / 2 / (inside + c))
    near(value(ask(part(v, 1, -1, 1))), 1)
  }

  test("through a barrier: the known formula, below its top and above it, thin and thick") {
    val top = 8e-19
    for (e, a) <- Vector((4e-19, 0.2 * nm), (4e-19, 2 * nm), (1.2e-18, 0.5 * nm), (7.9e-19, nm)) do
      val v = well(piece(0, a, top), "0[J]", "0[J]")
      val q = sqrt(2 * m * abs(top - e)) / hbar
      val s = if e < top then sinh(q * a) else sin(q * a)
      near(value(ask(s"wave_through($v, ${n(m, "kg")}, ${n(e, "J")}, V)")),
        1 / (1 + top * top * s * s / (4 * e * abs(top - e))))
    // a step: 4 k q / (k + q)^2
    val r = sqrt(0.5)
    val step = well(piece(0, nm, 0), "0[J]", n(2e-19, "J"))
    near(value(ask(s"wave_through($step, ${n(m, "kg")}, ${n(4e-19, "J")}, V)")),
      4 * r / pow(1 + r, 2))
  }

  test("what cannot be told is said to be unknown, with the reason, and is never a no") {
    for (goal, why) <- Vector(
        level("""field("k * x", [k = 1[N]])""", 1) -> "field",
        level("""field("k * x^2", [k = 1[N]])""", 1) -> "is no energy",
        level(box, 0) -> "counted 1, 2, 3",
        s"wave_level($box, 1[m], 1, V)" -> "the mass",
        s"wave_through($box, 1[kg], 1[J], V)" -> "nothing passes a wall",
        level(well(piece(0, nm, 0), "0[J]", "0[J]"), 1) -> "no level 1") do
      val a = ask(goal)
      assertEquals((a.verdict, a.ways.size), (Verdict.Unknown, 0), goal)
      assert(a.open.exists(_.contains(why)), s"$goal: ${a.open}")
  }

  test("it is an effect as any other: its numbers are said to be rounded, and a handler may stand before it") {
    val goal = level(box, 1)
    assertEquals(ask(goal).ways.head.because.map(_.kind), Vector("rounded"))
    assertEquals(value(ask(s"with(lab, $goal)", "lab:wave_level(P, M, N, V) :- V = 12[J].")), 12.0)
  }
