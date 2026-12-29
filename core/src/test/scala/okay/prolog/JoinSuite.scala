package okay.prolog

import okay.calc.Quantity

class JoinSuite extends munit.FunSuite:
  private def rules(s: String): Rules = Rules.parse(s).fold(w => fail(w), identity)
  private val a = rules(""":- solver(work(work:"J", force:"N", way:"m"), formula("work = force * way")) @ stated("w", "A").""")
  private val b = rules("""
    :- solver(motion(energy:"J", mass:"kg", speed:"m/s"), formula("energy = 1/2 * mass * speed^2")) @ proved("e", "B").""")
  private val known = Map("force" -> "100 N", "way" -> "4 m", "mass" -> "50 kg").map((n, q) => n -> Quantity.parse(q).get)
  private val same = Alias("work", "energy", Assumption("said", "work is energy"))

  test("what neither book gives alone, both give, once their names meet; and it says from where and on what trust") {
    for (r, as) <- Vector((a, Vector(same)), (b, Vector(same)), (a ++ b, Vector.empty)) do
      assertEquals(Joined(r, as).find("speed", known), Vector.empty)
    val f = Joined(a ++ b, Vector(same)).find("speed", known).head
    assertEquals(Term.show(f.value), "4[m/s]")
    assertEquals(f.books, Set("A", "B"))
    assertEquals(f.because, Vector(Assumption("stated", "w"), Assumption("said", "work is energy")))
    assertEquals(f.steps.size, 3)
  }

  test("two books that disagree are both heard") {
    val c = rules(""":- solver(push(work:"J", force:"N", way:"m"), formula("work = 2 * force * way")) @ stated("x", "C").""")
    assertEquals(Joined(a ++ c).find("work", known).map(f => Term.show(f.value)).toSet, Set("400[J]", "800[J]"))
  }

  test("two laws of one quantity are both kept, the same law once") {
    val p = "power:\"W\""
    val x = rules(s""":- solver(power($p, work:"J", time:"s"), formula("power = work / time")).""")
    val y = rules(s""":- solver(power($p, force:"N", speed:"m/s"), formula("power = force * speed")).""")
    val both = x ++ y ++ x ++ y
    assertEquals(both.solvers.keySet, Set(Key("power", 3), Key("power_by_force_speed", 3)))
    assertEquals(Rules.parse(both.text), Right(both))
  }

  test("only names of one dimension are asked about") {
    assertEquals(Joined.candidates(a, b), Vector("work" -> "energy"))
  }
