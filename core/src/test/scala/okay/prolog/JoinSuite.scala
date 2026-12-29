package okay.prolog

import okay.calc.Quantity

class JoinSuite extends munit.FunSuite:
  private def rules(s: String): Rules = Rules.parse(s).fold(w => fail(w), identity)
  private val a = rules(""":- solver(work(work:"J", force:"N", way:"m"),
    formula("work = force * way")) @ stated("w", "A").""")
  private val b = rules("""
    :- solver(motion(energy:"J", mass:"kg", speed:"m/s"),
      formula("energy = 1/2 * mass * speed^2")) @ proved("e", "B").""")
  private val known = Map("force" -> "100 N", "way" -> "4 m", "mass" -> "50 kg").map((n, q) =>
      n -> Quantity.parse(q).get)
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
    val c = rules(""":- solver(push(work:"J", force:"N", way:"m"),
      formula("work = 2 * force * way")) @ stated("x", "C").""")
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

  test("only names of one dimension, never met in one law, are asked about") {
    assertEquals(Joined.candidates(a ++ b), Vector("energy" -> Vector("work"), "work" -> Vector("energy")))
    val c = rules(""":- solver(change(change:"J", work:"J", energy:"J"), formula("change = work - energy")).""")
    assertEquals(Joined.candidates(a ++ b ++ c), Vector.empty)
  }

  test("a chain that gives one quantity two values is no answer, and what is denied is not used") {
    val c = rules(""":- solver(loss(loss:"J", energy:"J"), formula("loss = -1 * energy")) @ stated("l", "C").""")
    val loss = Alias("loss", "work", Assumption("if", "all is lost"))
    val j = Joined(a ++ b ++ c, Vector(same, loss))
    val all = j.find("energy", known - "mass")
    assertEquals(all.map(f => Term.show(f.value)).toSet, Set("400[J]", "-400[J]"))
    assertEquals(j.find("energy", known - "mass", denied = Set(loss.why)).map(f => Term.show(f.value)),
        Vector("400[J]"))
    assert(all.forall(f => f.at.values.map(Term.show).toSet.size <= 4))
  }

  test("an angle no question gives is supposed 0, and says so; given or denied, it is not") {
    val r = rules(""":- solver(work(work:"J", force:"N", way:"m", angle:"1"),
      formula("work = force * way * cos(angle)")).""")
    val some = known - "mass"
    val f = Joined(r).find("work", some)
    assertEquals(f.map(x => Term.show(x.value)), Vector("400[J]"))
    assertEquals(f.head.because.map(_.kind), Vector("if"))
    assertEquals(Joined(r).find("work", some, denied = f.head.because.toSet), Vector.empty)
    assertEquals(Joined(r).find("work", some + ("angle" -> Quantity.parse("0").get)).head.because, Vector.empty)
  }

  test("a change is the quantity itself where it begins from nothing") {
    val c = rules(""":- solver(work(work:"J", change_in_energy:"J"), formula("work = change_in_energy")).""")
    assertEquals(Joined.changes(b ++ c).map(x => (x.a, x.b, x.why.kind)), Vector(("change_in_energy", "energy", "if")))
  }
