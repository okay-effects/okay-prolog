package okay.prolog

import okay.scala3.*

class JoinSuite extends munit.FunSuite:
  private def rules(s: String): Rules = Rules.parse(s).fold(w => fail(w), identity)
  private val a = rules(""":- solver(work(work:"J", force:"N", way:"m"),
    formula("work = force * way")) @ stated("w", "A").""")
  private val b = rules("""
    :- solver(motion(energy:"J", mass:"kg", speed:"m/s"),
      formula("energy = 1/2 * mass * speed^2")) @ proved("e", "B").""")
  private val same = rules(""":- same(work, energy) @ said("work is energy").""")
  private val push = "force = 100[N], way = 4[m]"

  /** the goal asked, `yes` the conditions the world grants, `no` those it denies; the rest nobody answers */
  private def ask(r: Rules, goal: String, yes: Set[String] = Set.empty, no: Set[String] = Set.empty,
      asked: String => Unit = _ => ()): Answers =
    run(Solve.ask[Pure](r, Parse.term(goal).fold(w => fail(w), identity))((g, _) => g match
      case Term.Struct("holds", Vector(Term.Text(c))) =>
        asked(c)
        pure(if yes(c) then World.Reply.of(g) else if no(c) then World.Reply(Vector.empty)
          else World.Reply.unknown(s"nobody knows whether $c"))
      case _ => pure(World.Reply.unknown("nobody"))))
  private def values(a: Answers) = a.ways.map(w => Term.show(w.values("V"), 999)).toSet

  test("what neither book gives alone, both give, once their names meet; and it says from where and on what trust") {
    val goal = s"find(speed, [$push, mass = 50[kg]], V)"
    for r <- Vector(a ++ same, b ++ same, a ++ b) do
      val none = ask(r, goal)
      assertEquals((none.verdict, none.open), (Verdict.Unknown, Vector("speed is not found from force, mass, way")))
    val got = ask(a ++ b ++ same, goal)
    assertEquals(values(got), Set("4[m/s]"))
    assertEquals(got.ways.head.quotes.map(_.book).toSet, Set("A", "B", ""))
    assertEquals(got.ways.head.because.filter(_.kind != "rounded"),
      Vector(Assumption("stated", "w"), Assumption("said", "work is energy")))
  }

  test("a program with conditions, names and defaults, printed, reads back the same") {
    val r = rules("""
      :- effect(holds/1, said).
      :- solver(loss(loss:"J", energy:"J"), formula("loss = -1 * energy")) when holds("all is lost") @ stated("l", "C").
      :- same(loss, work) when (holds("a"), not holds("b")).
      :- default(angle = 0) when holds("one direction") @ said("d").
      :- default(gravity = 9.8[m/s^2]).
      dry(X) :- stone(X) when not rain @ stated("a stone is dry when it does not rain").
      goes(X) when green(X).
    """)
    assertEquals(rules(r.text), r)
    assertEquals(r.clauses.map(_.body.toString), Vector("not rain, stone(X)", "green(X)"))
    assert(Rules.parse(":- effect(p/1, said) when q.").isLeft)
    assert(Rules.parse(":- same(x, y) when q(Z).").isLeft)
  }

  private val lossy = a ++ b ++ same ++ rules("""
    :- effect(holds/1, said).
    :- solver(loss(loss:"J", energy:"J"), formula("loss = -1 * energy")) when holds("all is lost") @ proved("l", "C").
    :- same(loss, work).""")
  test("a condition is a goal: granted, denied or not known, it decides what is used, and is asked once") {
    val goal = s"find(energy, [$push], V)"
    val count = scala.collection.mutable.Buffer.empty[String]
    val granted = ask(lossy, goal, yes = Set("all is lost"), asked = count += _)
    assertEquals(values(granted), Set("400[J]", "-400[J]"))
    assertEquals(count.toVector, Vector("all is lost"))
    assert(granted.ways.exists(_.because.exists(b => b.kind == "said" && b.what.contains("all is lost"))))
    val denied = ask(lossy, goal, no = Set("all is lost"))
    assertEquals((values(denied), denied.open), (Set("400[J]"), Vector.empty))
    // nobody knows: not used, and said
    val open = ask(lossy, goal)
    assertEquals((values(open), open.open), (Set("400[J]"), Vector("nobody knows whether all is lost")))
  }

  test("a way whose condition fails gives place to another way to the same value") {
    val r = rules("""
      :- effect(holds/1, said).
      :- same(x, y) when holds("short").
      :- same(x, z).
      :- same(z, y).
      :- solver(p(y:"m", w:"m"), formula("w = 2 * y")).
      :- solver(q(z:"m", u:"m"), formula("u = 3 * z")).""")
    assertEquals(values(ask(r, "find(w, [x = 1[m]], V)", no = Set("short"))), Set("2[m]"))
  }

  test("conditions are answered by the program's own clauses and handlers too, and a law alone keeps its condition") {
    val r = rules("""
      :- effect(holds/1, said).
      :- solver(fall(way:"m", speed:"m/s", time:"s"), formula("way = speed * time")) when steady.
      steady :- holds("the speed does not change").
      calm:holds(C).""")
    for goal <- Vector("find(way, [speed = 2[m/s], time = 3[s]], V)", "fall(V, 2[m/s], 3[s])") do
      assertEquals(ask(r, goal).verdict, Verdict.Unknown, goal)
      assertEquals(ask(r, goal, no = Set("the speed does not change")).ways, Vector.empty, goal)
      assertEquals(ask(r, goal, yes = Set("the speed does not change")).verdict, Verdict.Assuming, goal)
      val calm = ask(r, s"with(calm, $goal)")
      assertEquals((calm.verdict, values(calm)), (Verdict.Proved, Set("6[m]")), goal)
  }

  test("a value asked of: the one found, or no; and what is not said rightly is not a no") {
    assertEquals(ask(a, s"find(work, [$push], 400[J])").verdict, Verdict.Assuming)
    assertEquals(ask(a, s"find(work, [$push], 401[J])").ways.head.because.map(_.kind), Vector("stated", "rounded"))
    assertEquals(ask(a, s"find(work, [$push], 500[J])").verdict, Verdict.No)
    for g <- Vector("find(X, [], V)", "find(work, [force = Y], V)", "find(work, known, V)",
        "find(work, [way = 1[m], way = 2[m]], V)") do assertEquals(ask(a, g).verdict, Verdict.Unknown, g)
  }

  test("find is a goal among goals: in a clause, over facts, under findall") {
    val r = a ++ rules("""
      box(small, 2[N]). box(big, 5[N]).
      effort(B, V) :- box(B, F), find(work, [force = F, way = 10[m]], V).""")
    assertEquals(ask(r, "findall(V, effort(B, V), L)").ways.map(_.values("L").toString), Vector("[20[J], 50[J]]"))
  }

  test("near names meet by their bits only when asked, and say so") {
    val r = a ++ b ++ rules(""":- meaning(work, "0110"). :- meaning(energy, "0111").""")
    val goal = s"find(energy, [$push], V)"
    assertEquals(ask(r, goal).verdict, Verdict.Unknown)
    val got = ask(r, s"near(3, $goal)")
    assertEquals(values(got), Set("400[J]"))
    assertEquals(got.ways.head.because.map(_.kind), Vector("stated", "near"))
    assertEquals(ask(r, s"near(4, $goal)").verdict, Verdict.Unknown)
  }

  test("two books that disagree are both heard") {
    val c = rules(""":- solver(push(work:"J", force:"N", way:"m"),
      formula("work = 2 * force * way")) @ stated("x", "C").""")
    assertEquals(values(ask(a ++ c, s"find(work, [$push], V)")), Set("400[J]", "800[J]"))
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

  test("a change is not the length it is a difference of, by any of its names; and names that say so contradict") {
    val spring = rules("""
      :- solver(squeeze(squeeze:"m", rest:"m", now:"m"), formula("squeeze = rest - now")) @ proved("s", "A").
      :- solver(energy(energy:"J", stiffness:"N/m", change:"m"), formula("energy = 1/2 * stiffness * change^2"))
        @ proved("e", "B").
      :- same(change, squeeze) @ said("one").
      :- same(change, rest) when holds("a").
      :- same(change, now) when holds("b").
      :- same(change, height) when holds("c").""")
    assertEquals(Joined.contradiction(spring), None)
    val r = Joined.ready(spring)
    assertEquals(r.same.map(_.b), Vector("squeeze", "height"))
    val goal = "find(energy, [stiffness = 40[N/m], squeeze = 2[m]], V)"
    assertEquals(values(ask(r, goal, yes = Set("c"))), Set("80[J]"))
    // the change is the squeeze, and the squeeze is the length now: the law of it says no
    val false_ = Same("now", "change", None, None)
    assertEquals(Joined.contradiction(spring.copy(same = spring.same :+ false_)).map(_.toSet),
      Some(Set(spring.same.head, false_)))
  }

  test("no chain of names, each granted alone, makes two quantities of one law one") {
    val r = rules("""
      :- effect(holds/1, said).
      :- solver(change(change:"m", rest:"m", now:"m"), formula("change = rest - now")).
      :- solver(speed(speed:"m/s", way:"m", time:"s"), formula("speed = way / time")).
      :- same(change, way) when holds("a").
      :- same(way, rest) when holds("b").
      :- same(way, now) when holds("c").
      :- same(way, height) when holds("d").""")
    val all = Set("a", "b", "c", "d")
    assertEquals(values(ask(r, "find(change, [way = 2[m]], V)", yes = all)), Set("2[m]"))
    // the height is the way, and the way the rest or the now; the change, 1 m, is neither of them by way of the way
    assertEquals(values(ask(r, "find(now, [change = 1[m], height = 3[m]], V)", yes = all)), Set("2[m]", "3[m]"))
  }

  test("names tell the kinds: a change is of the one kind that changes, where that is granted") {
    val r = Joined.ready(rules("""
      :- solver(work(work:"J", change_in_total_energy:"J"), formula("work = change_in_total_energy"))
        @ proved("w", "A").
      :- solver(lift(potential_energy_gravity:"J", weight:"N", height:"m"),
        formula("potential_energy_gravity = weight * height")) @ proved("p", "B").
      :- solver(motion(kinetic_energy_translational:"J", mass:"kg", speed:"m/s"),
        formula("kinetic_energy_translational = 1/2 * mass * speed^2")) @ proved("k", "B")."""))
    assertEquals(r.same.map(s => Set(s.a, s.b)).toSet, Set(Set("change_in_total_energy", "potential_energy_gravity"),
      Set("change_in_total_energy", "kinetic_energy_translational")))
    val lifted = "the only total energy that changes is the potential energy gravity, and the potential energy " +
      "gravity is zero at the beginning"
    val goal = "find(work, [weight = 10[N], height = 3[m]], V)"
    assertEquals(values(ask(r, goal, yes = Set(lifted))), Set("30[J]"))
    assertEquals(ask(r, goal, no = Set(lifted)).verdict, Verdict.Unknown)
  }

  test("a law's own condition is asked with the law, once made ready however often") {
    val r = Joined.ready(rules(""":- solver(fall(gain:"J", loss:"J"), formula("gain = -1 * loss"))
      when holds("no motor") @ stated("the gain is the negative loss")."""))
    val asked = scala.collection.mutable.Buffer.empty[String]
    ask(r, "find(gain, [loss = 1[J]], V)", asked = asked += _)
    assertEquals(asked.toVector, Vector("the law gain = -1 * loss (the gain is the negative loss) applies to what " +
      "happens, which it does only if: no motor"))
    assertEquals(Joined.ready(r), r)
  }

  test("a condition that compares quantities is computed, not asked, and divides two laws at a border") {
    val r = rules("""
      :- effect(holds/1, said).
      :- default(light = 300000000[m/s]).
      :- solver(energy(energy:"J", mass:"kg", speed:"m/s"), formula("energy = 1/2 * mass * speed^2"))
        when speed < 1/10 * light @ proved("slow", "A").
      :- solver(energy_fast(energy:"J", mass:"kg", speed:"m/s", light:"m/s"),
        formula("energy = mass * light^2 * (1 / sqrt(1 - speed^2 / light^2) - 1)"))
        when (speed >= 1/10 * light, holds("no field")) @ proved("fast", "B").""")
    assertEquals(rules(r.text), r)
    val asked = scala.collection.mutable.Buffer.empty[String]
    def at(speed: String, yes: Set[String] = Set("no field")) =
      ask(r, s"find(energy, [mass = 2[kg], speed = $speed[m/s]], V)", yes = yes, asked = asked += _)
    assertEquals((values(at("10")), asked.toVector), (Set("100[J]"), Vector.empty))
    assertEquals(at("10").ways.head.because, Vector.empty)
    assert(at("10").ways.head.steps.exists(_.contains("speed < ")), at("10").ways.head.steps.toString)
    // 0.6 of light: the factor is 1.25
    assertEquals((values(at("180000000")), asked.toVector), (Set("45000000000000000[J]"), Vector("no field")))
    assertEquals(at("180000000", yes = Set.empty).verdict, Verdict.Unknown)
    // the unknown speed is found first, then looked at
    assertEquals(values(ask(r, "find(speed, [mass = 2[kg], energy = 100[J]], V)", yes = Set("no field"))
      ).map(_.takeWhile(_ != '[')), Set("10"))
    // the law called by itself keeps to it too
    assertEquals(ask(r, "energy(V, 2[kg], 10[m/s])").ways.size, 1)
  }

  test("a comparison with what is not known is not a yes") {
    val r = rules(""":- solver(energy(energy:"J", mass:"kg", speed:"m/s"), formula("energy = 1/2 * mass * speed^2"))
      when speed < 1/10 * light.""")
    for g <- Vector("find(energy, [mass = 2[kg], speed = 1[m/s]], V)", "energy(V, 2[kg], 1[m/s])") do
      assertEquals(ask(r, g).verdict, Verdict.Unknown, g)
    // a value taken only on a condition settles nothing by itself
    val onTrust = r ++ rules(""":- effect(holds/1, said).
      :- default(light = 300000000[m/s]) when holds("empty space").""")
    assertEquals(ask(onTrust, "find(energy, [mass = 2[kg], speed = 1[m/s]], V)").verdict, Verdict.Unknown)
  }

  private val fast = Constants.si ++ rules("""
    :- effect(holds/1, said).
    :- solver(kinetic_energy(kinetic_energy:"J", mass:"kg", velocity:"m/s", speed_of_light:"m/s"),
      formula("kinetic_energy = mass * speed_of_light^2 * (1 / sqrt(1 - velocity^2 / speed_of_light^2) - 1)"))
      @ proved("K", "R").
    :- solver(kinetic_energy(kinetic_energy:"J", mass:"kg", velocity:"m/s"),
      formula("kinetic_energy = 1/2 * mass * velocity^2")) when velocity < 1/10 * speed_of_light
      @ proved("low", "R").""")
  private val old = rules(""":- solver(motion(energy_of_motion:"J", mass:"kg", velocity:"m/s"),
    formula("energy_of_motion = mass * velocity^2 / 2")) @ proved("half", "E").
    :- same(kinetic_energy, energy_of_motion).""")

  test("a law one book holds always ends where another book says it does") {
    val r = Joined.narrowed(fast ++ old)
    assertEquals(r.solvers.values.count(_.when.exists(_.toString.contains("<"))), 2)
    assertEquals(rules(r.text), r)
    def speed(v: String) = values(ask(r, s"find(energy_of_motion, [mass = 2[kg], velocity = $v[m/s]], V)"))
    // far below the border both laws say one thing, and the simple one is told; a little below it, the exact one
    assertEquals(speed("10"), Set("100[J]"))
    val middle = ask(r, "find(energy_of_motion, [mass = 2[kg], velocity = 20000000[m/s]], V)")
    assertEquals(middle.ways.size, 1)
    assert(!middle.ways.head.steps.exists(_.contains("<")), middle.ways.head.steps.toString)
    // beyond it only the exact one: with the old book alone the answer was half of light squared
    assertEquals(ask(r, "find(energy_of_motion, [mass = 2[kg], velocity = 239833966.4[m/s]], V)").ways.size, 1)
    // another formula is not narrowed
    val other = Joined.narrowed(fast ++ rules(old.text.replace("/ 2", "/ 3")))
    assertEquals(other.solvers.values.count(_.when.exists(_.toString.contains("<"))), 1)
  }

  test("a solver is an effect, its answers facts: a handler of the language stands before it, and may keep them") {
    val r = b ++ rules("""
      memo:find(T, K, V) :- (recall(found(T, K, B)) -> V = B ; find(T, K, V), remember(found(T, K, V))).
      book:motion(E, M, S) :- E = 7[J].
      :- effect(recall/1, exact). :- effect(remember/1, exact).""")
    val once = "find(energy, [mass = 2[kg], speed = 10[m/s]], V)"
    def kept(goal: String) = run(
      okay.scala3.std.State.run[Worlds.Kept, okay.scala3.std.State % Worlds.Kept, Pure, Answers](
      Vector.empty)(Solve.ask[okay.scala3.std.State % Worlds.Kept](r, Parse.term(goal).toOption.get)(
        Worlds.all(Worlds.memory))))
    val (memory, twice) = kept(s"with(memo, ($once, ${once.replace("V)", "W)")}))")
    assertEquals(twice.ways.map(w => (w.values("V").toString, w.values("W").toString)),
      Vector(("100[J]", "100[J]")))
    assertEquals(memory.size, 1)
    // the law was joined once: the second time it was a fact
    assertEquals(twice.ways.head.steps.size, 1)
    assertEquals(kept(s"$once, ${once.replace("V)", "W)")}")._2.ways.head.steps.size, 2)
    assertEquals(kept("with(book, motion(V, 2[kg], 10[m/s]))")._2.ways.map(_.values("V").toString), Vector("7[J]"))
  }

  private val waves = """
    :- solver(level(mass:"kg", width:"m", number:"1", energy:"J"), facts([mass, width])).
    :- solver(photon(energy:"J", planck:"J*s", frequency:"s^-1"), formula("energy = planck * frequency"))
      @ proved("E = h f", "Q").
    :- solver(density(mass:"kg", heft:"kg/m", width:"m"), formula("mass = heft * width")) @ proved("m", "Q").
    :- default(planck = 6[J*s])."""
  private val box = """
    quantum(1). quantum(2).
    level(M, W, N, E) :- quantum(N), E is 6[J*s]^2 * N^2 / (8 * M * W^2) @ proved("the levels of a box", "S")."""

  test("find joins whatever answers with facts: clauses, a handler, a program outside, a model") {
    val r = rules(waves + box)
    assertEquals(rules(r.text), r)
    val known = "mass = 1[kg], width = 1[m]"
    // each level is a fact, its number with its energy: 36 * n^2 / 8
    assertEquals(ask(r, s"find(frequency, [$known], V)").ways.map(_.values("V").toString).toSet,
      Set("0.75[Hz]", "3[Hz]"))
    val second = ask(r, s"find(frequency, [$known, number = 2], V)")
    assertEquals(second.ways.map(_.values("V").toString), Vector("3[Hz]"))
    assertEquals(second.verdict, Verdict.Proved)
    assertEquals(second.ways.head.quotes.map(_.book).toSet, Set("S", "Q"))
    // what it needs may itself be found first: the mass by a formula
    assertEquals(ask(r, "find(energy, [heft = 1[kg/m], width = 1[m], number = 1], V)").ways.map(_.values("V").toString),
      Vector("4.5[J]"))
    // asked by itself it is the predicate it was
    assertEquals(ask(r, "level(1[kg], 1[m], 1, E)").ways.map(_.values("E").toString), Vector("4.5[J]"))
    // another may stand in its place
    val other = r ++ rules("lab:level(M, W, N, E) :- N = 1, E = 12[J].")
    assertEquals(ask(other, s"with(lab, find(frequency, [$known], V))").ways.map(_.values("V").toString),
      Vector("2[Hz]"))
  }

  test("a solver outside is asked once, trusted as it is declared; if it does not know, neither does find") {
    val r = rules(waves + ":- effect(level/4, said).")
    val goal = Parse.term("find(frequency, [mass = 1[kg], width = 1[m]], V)").toOption.get
    var asked = 0
    def by(reply: World.Reply) = run(Solve.ask[Pure](r, goal) { (_, _) => asked += 1; pure(reply) })
    val got = by(World.Reply.of(Parse.term("level(1[kg], 1[m], 1, 12[J])").toOption.get))
    assertEquals((got.verdict, got.ways.map(_.values("V").toString), asked), (Verdict.Assuming, Vector("2[Hz]"), 1))
    assertEquals(got.ways.head.because.map(_.kind), Vector("said"))
    val none = by(World.Reply.unknown("the solver is not there"))
    assertEquals(none.verdict, Verdict.Unknown)
    assert(none.open.exists(_.contains("the solver is not there")), none.open.toString)
    for (bad, why) <- Vector("facts([size])" -> "not among", "facts(mass)" -> "expected",
        "facts([mass, width, number, energy])" -> "nothing is left") do
      assert(Rules.parse(waves.replace("facts([mass, width])", bad)).left.exists(_.contains(why)), bad)
  }

  test("a whole is none of its parts nor a kind of one; the border of a law reaches its kinds") {
    val r = Joined.ready(fast ++ rules("""
      :- solver(total(total_energy:"J", rest_energy:"J", kinetic_energy:"J"),
        formula("total_energy = rest_energy + kinetic_energy")) @ proved("E", "R").
      :- solver(rest(rest_energy:"J", mass:"kg", speed_of_light:"m/s"),
        formula("rest_energy = mass * speed_of_light^2")) @ proved("E0", "R").
      :- solver(old(kinetic_energy_translational:"J", mass:"kg", velocity:"m/s"),
        formula("kinetic_energy_translational = mass * velocity^2 / 2")) @ proved("half", "E")."""))
    def pair(a: String, b: String) = r.same.exists(s => Set(s.a, s.b) == Set(a, b))
    assert(pair("kinetic_energy", "kinetic_energy_translational"), r.same.toString)
    assert(!pair("total_energy", "kinetic_energy_translational"), r.same.toString)
    // the old law's name is another, and it ends where the same formula does
    assertEquals(r.solvers.values.count(_.when.exists(_.toString.contains("<"))), 2)
    val all = r.same.flatMap(_.when).collect { case Term.Struct("holds", Vector(Term.Text(c))) => c }.toSet
    // at 0.6 of light: 1.25 - 1 of the rest energy, and no other value
    val quick = ask(r, "find(kinetic_energy, [mass = 1[kg], velocity = 179875474.8[m/s]], V)", yes = all)
    assertEquals(values(quick).size, 1)
    // a comparison said of the speed is of the velocity too
    val force = Constants.si ++ rules("""
      :- solver(force(force:"N", mass:"kg", acceleration:"m/s^2"), formula("force = mass * acceleration"))
        when speed < 1/10 * speed_of_light @ proved("F").""")
    assertEquals(values(ask(force, "find(force, [mass = 1[kg], acceleration = 2[m/s^2], velocity = 5[m/s]], V)")),
      Set("2[N]"))
    // the heat may be what is added or what is spent: neither trust goes for the other, and no chain takes both
    val first = Joined.ready(rules("""
      :- solver(law(change_in_inner_energy:"J", energy_added:"J", work_spent:"J"),
        formula("change_in_inner_energy = energy_added - work_spent")) @ proved("U = Q - W").
      :- solver(melt(heat:"J", mass:"kg", latent_heat:"J/kg"), formula("heat = mass * latent_heat")) @ proved("m").
      :- same(heat, energy_added) when holds("added").
      :- same(heat, work_spent) when holds("spent")."""))
    val both = first.same.flatMap(_.when).collect { case Term.Struct("holds", Vector(Term.Text(c))) => c }.toSet
    assertEquals(both, Set("added", "spent"))
    assertEquals(values(ask(first, "find(change_in_inner_energy, [heat = 500[J], work_spent = 200[J]], V)",
      yes = both)), Set("300[J]"))
    // nothing is found by calling the time a change in time
    val clock = Joined.ready(rules(""":- solver(a(change_in_velocity:"m/s", acceleration:"m/s^2", change_in_time:"s"),
      formula("change_in_velocity = acceleration * change_in_time")) @ proved("a").
      :- solver(v(way:"m", velocity:"m/s", time:"s"), formula("way = velocity * time")) @ proved("v")."""))
    val yes = clock.same.flatMap(_.when).collect { case Term.Struct("holds", Vector(Term.Text(c))) => c }.toSet
    assert(yes.nonEmpty)
    assertEquals(ask(clock, "find(change_in_time, [time = 10[s]], V)", yes = yes).verdict, Verdict.Unknown)
  }

  test("a border misread in one reading is not given to a law that counts with it; a whole is not its part on trust") {
    // the Lorentz factor once with "if u is much less than c", which was said of another formula, and once without
    val gamma = """lorentz(factor:"1", velocity:"m/s", speed_of_light:"m/s"),
      formula("factor = 1 / sqrt(1 - velocity^2 / speed_of_light^2)")"""
    val r = Joined.ready(Constants.si ++ rules(s"""
      :- solver($gamma) when velocity < 1/10 * speed_of_light @ proved("f", "R").
      :- solver(${gamma.replace("lorentz(", "lorentz_2(")}) @ proved("f", "R").
      :- solver(half(kinetic_energy:"J", mass:"kg", velocity:"m/s"),
        formula("kinetic_energy = mass * velocity^2 / 2")) when velocity < 1/10 * speed_of_light @ proved("k", "R").
      :- solver(half_2(kinetic_energy:"J", mass:"kg", velocity:"m/s"),
        formula("kinetic_energy = mass * velocity^2 / 2")) @ proved("k", "R")."""))
    assertEquals(values(ask(r, "find(factor, [velocity = 179875474.8[m/s]], V)")), Set("1.25"))
    // what does not count with the speed of light takes the border from the other reading as before
    assertEquals(values(ask(r, "find(kinetic_energy, [mass = 1[kg], velocity = 179875474.8[m/s]], V)")), Set.empty)

    val whole = Joined.ready(rules("""
      :- solver(total(total_energy:"J", rest_energy:"J", kinetic_energy:"J"),
        formula("total_energy = rest_energy + kinetic_energy")) @ proved("E", "R").
      :- solver(done(work:"J", change_in_kinetic_energy:"J"),
        formula("work = change_in_kinetic_energy")) @ proved("w", "R").
      :- same(work, kinetic_energy) when holds("a").
      :- same(work, total_energy) when holds("b").
      :- same(change_in_kinetic_energy, total_energy) when holds("c")."""))
    def pair(a: String, b: String) = whole.same.exists(s => Set(s.a, s.b) == Set(a, b))
    // that the work is the energy is asked as what it says: that there was none at first
    assert(!pair("work", "kinetic_energy") && pair("change_in_kinetic_energy", "kinetic_energy"), whole.same.toString)
    assert(!pair("work", "total_energy") && !pair("change_in_kinetic_energy", "total_energy"), whole.same.toString)
  }

  test("a law holds at the beginning too: a change is computed; where a place is counted from is a choice") {
    val r = Joined.ready(Constants.si ++ rules("""
      :- solver(lorentz(factor:"1", velocity:"m/s", speed_of_light:"m/s"),
        formula("factor = 1 / sqrt(1 - velocity^2 / speed_of_light^2)")) @ proved("f", "R").
      :- solver(kinetic(kinetic_energy:"J", factor:"1", mass:"kg", speed_of_light:"m/s"),
        formula("kinetic_energy = factor * mass * speed_of_light^2 - mass * speed_of_light^2")) @ proved("k", "R").
      :- solver(old(kinetic_energy_translational:"J", mass:"kg", velocity:"m/s"),
        formula("kinetic_energy_translational = mass * velocity^2 / 2")) when velocity < 1/10 * speed_of_light
        @ proved("k", "O").
      :- solver(done(work:"J", change_in_kinetic_energy:"J"),
        formula("work = change_in_kinetic_energy")) @ proved("w", "O").
      :- solver(way(position:"m", initial_position:"m", initial_velocity:"m/s", time:"s", acceleration:"m/s^2"),
        formula("position = initial_position + initial_velocity * time + acceleration * time^2 / 2"))
        @ proved("x", "M").
      :- solver(quick(velocity:"m/s", initial_velocity:"m/s", acceleration:"m/s^2", position:"m",
        initial_position:"m"),
        formula("velocity^2 = initial_velocity^2 + 2 * acceleration * (position - initial_position)"))
        @ proved("v", "M").
      :- solver(push(work:"J", force:"N", displacement:"m"), formula("work = force * displacement")) @ proved("p", "O").
      :- same(work, kinetic_energy) when holds("the number is that")."""))
    assertEquals(Joined.ready(r).text, r.text)
    assertEquals(Rules.parse(r.text), Right(r))
    val all = (r.same.flatMap(_.when) ++ r.defaults.flatMap(_.when)).collect {
      case Term.Struct("holds", Vector(Term.Text(c))) => c }.toSet
    // from 0.6 to 0.8 of light: 5/3 - 5/4 of the rest energy, though every name is granted; and never the whole of it
    val work = ask(r, "find(work, [mass = 1[kg], initial_velocity = 179875474.8[m/s], velocity = 239833966.4[m/s]], V)",
      yes = all)
    assertEquals(work.ways.map(w => w.values("V")).collect { case Term.Num(q) => (q.value.toBigDecimal / BigDecimal(
      "89875517873681764")).setScale(6, BigDecimal.RoundingMode.HALF_UP).toString }.toSet, Set("0.416667"))
    // slowly, by the old law, and by the old law at the beginning; from rest nobody is asked what there was at first
    def whole(a: Answers) = a.ways.map(_.values("V")).collect {
      case Term.Num(q) => q.value.toBigDecimal.toDouble.round }
    assertEquals(whole(ask(r, "find(work, [mass = 2[kg], initial_velocity = 3[m/s], velocity = 5[m/s]], V)",
      yes = all)), Vector(16L))
    val rest = ask(r, "find(work, [mass = 2[kg], initial_velocity = 0[m/s], velocity = 5[m/s]], V)")
    assertEquals(whole(rest), Vector(25L))
    // how far: from where it begins
    assertEquals(values(ask(r, "find(displacement, [initial_velocity = 0[m/s], acceleration = 2[m/s^2], " +
      "time = 5[s]], V)", yes = all)), Set("25[m]"))
    assertEquals(values(ask(r, "find(displacement, [initial_velocity = 10[m/s], velocity = 30[m/s], " +
      "acceleration = 2[m/s^2]], V)", yes = all)), Set("200[m]"))
    // a usual value under another name is no answer
    val named = r.copy(same = r.same :+ Same("height", "initial_position", Some(Joined.holds("b")), None))
    assertEquals(values(ask(named, "find(height, [time = 5[s]], V)", yes = all + "b")), Set.empty)
    // the force of low speeds, by which a ship would get faster than light, gives no answer
    val ship = Constants.si ++ rules("""
      :- effect(holds/1, said).
      :- solver(f(force:"N", mass:"kg", acceleration:"m/s^2"), formula("force = mass * acceleration"))
        when velocity < 1/10 * speed_of_light @ proved("f").
      :- solver(quick(velocity:"m/s", acceleration:"m/s^2", way:"m"), formula("velocity^2 = 2 * acceleration * way"))
        @ proved("v").""")
    def at(way: String) = run(Solve.ask[Pure](ship, Parse.term(s"find(velocity, [force = 1000000[N], " +
      s"mass = 1000[kg], way = $way[m]], V)").toOption.get)((g, _) => pure(World.Reply.of(g))))
    assertEquals(values(at("50000000000000")), Set.empty)
    assertEquals(values(at("2")).size, 1)
    // no mass is less than nothing
    val back = rules(":- solver(f(force:\"N\", mass:\"kg\", acceleration:\"m/s^2\"), " +
      "formula(\"force = mass * acceleration\")) @ proved(\"f\").")
    assertEquals(values(ask(back, "find(mass, [force = -6[N], acceleration = 2[m/s^2]], V)")), Set.empty)
    // no question speaks of what was added
    assert(Joined.added(r)("initial_kinetic_energy") && !Joined.added(r)("initial_velocity"), Joined.added(r).toString)
  }

  test("what laws make opposite is no one quantity on trust; a power at a moment is not the mean one unasked") {
    val r = Joined.ready(rules("""
      :- solver(a(work:"J", change_in_kinetic_energy:"J"), formula("work = change_in_kinetic_energy")) @ proved("w").
      :- solver(b(change_in_kinetic_energy:"J", change_in_potential_energy:"J"),
        formula("change_in_kinetic_energy = -1 * change_in_potential_energy")) @ proved("c").
      :- solver(k(kinetic_energy:"J", mass:"kg", velocity:"m/s"),
        formula("kinetic_energy = mass * velocity^2 / 2")) @ proved("k").
      :- solver(v(velocity:"m/s", initial_velocity:"m/s", acceleration:"m/s^2", time:"s"),
        formula("velocity = initial_velocity + acceleration * time")) @ proved("v").
      :- solver(f(force:"N", mass:"kg", acceleration:"m/s^2"), formula("force = mass * acceleration")) @ proved("f").
      :- solver(p(power:"W", work:"J", time:"s"), formula("power = work / time")) @ proved("p").
      :- solver(q(power:"W", force:"N", velocity:"m/s"), formula("power = force * velocity")) @ proved("q").
      :- same(work, change_in_potential_energy) when holds("x")."""))
    assert(!r.same.exists(s => Set(s.a, s.b) == Set("work", "change_in_potential_energy")), r.same.toString)
    val runner = "find(power, [mass = 80[kg], initial_velocity = 0[m/s], velocity = 5[m/s], time = 2.5[s]], V)"
    val asked = collection.mutable.Set[String]()
    assertEquals(values(ask(r, runner, asked = asked += _)), Set("400[W]"))
    assert(asked.exists(_.contains("not the mean")), asked.toString)
    assertEquals(values(ask(r, runner, yes = asked.toSet)), Set("400[W]", "800[W]"))
    // the time from the power as the mean one, never from both at once
    assertEquals(values(ask(r, "find(time, [power = 400[W], mass = 80[kg], initial_velocity = 0[m/s], " +
      "velocity = 5[m/s]], V)")), Set("2.5[s]"))
    // a velocity told may be the first one or the last: who works out the other from it asks
    val back = "find(initial_velocity, [velocity = 14[m/s], acceleration = 3[m/s^2], time = 4[s]], V)"
    val which = collection.mutable.Set[String]()
    assertEquals(values(ask(r, back, asked = which += _)), Set.empty)
    assert(which.exists(_.contains("the velocity told is the last one")), which.toString)
    assertEquals(values(ask(r, back, yes = which.toSet)), Set("2[m/s]"))
    // where one moment alone is told, nobody is asked
    assertEquals(values(ask(r, "find(power, [mass = 2[kg], acceleration = 4[m/s^2], velocity = 3[m/s]], V)")),
      Set("24[W]"))
    // nothing is granted of the quantities there were at first: what laws do not tell of them is not known
    assert(!r.same.exists(s => s.a.startsWith("initial_") && s.when.nonEmpty), r.same.toString)
  }

  test("a comparison nobody can compute is asked in words") {
    val r = Constants.si ++ rules(""":- effect(holds/1, said).
      :- solver(force(force:"N", mass:"kg", acceleration:"m/s^2"), formula("force = mass * acceleration"))
        when velocity < 1/10 * speed_of_light @ proved("F = ma").""")
    val asked = scala.collection.mutable.Buffer.empty[String]
    val slow = "velocity < 1/10 of speed of light"
    val goal = "find(force, [mass = 2[kg], acceleration = 3[m/s^2]], V)"
    assertEquals((values(ask(r, goal, yes = Set(slow), asked = asked += _)), asked.toVector),
      (Set("6[N]"), Vector(slow)))
    assertEquals(ask(r, goal).verdict, Verdict.Unknown)
    // told the speed, nobody is asked
    val quick = goal.replace("[mass", "[velocity = 200000000[m/s], mass")
    assertEquals(ask(r, quick, yes = Set(slow), asked = asked += _).verdict, Verdict.Unknown)
    assertEquals(asked.size, 1)
  }

  test("made ready: laws no example proves, angles and changes get their conditions, in the program's own text") {
    val r = Joined.ready(b ++ rules("""
      :- solver(work(work:"J", force:"N", way:"m", angle:"1"),
        formula("work = force * way * cos(angle)")) @ stated("w").
      :- solver(gain(work:"J", change_in_energy:"J"), formula("work = change_in_energy")) @ stated("g")."""))
    assertEquals(rules(r.text), r)
    assertEquals(r.solvers.values.filter(_.when.isEmpty).map(_.from.get.quote).toVector, Vector("e"))
    val conditions = (r.solvers.values.flatMap(_.when) ++ r.same.flatMap(_.when) ++ r.defaults.flatMap(_.when))
      .collect { case Term.Struct("holds", Vector(Term.Text(c))) => c }.toSet
    assertEquals(conditions.size, 4)
    val goal = s"find(speed, [$push, mass = 50[kg]], V)"
    assertEquals(values(ask(r, goal, yes = conditions)), Set("4[m/s]"))
    for c <- conditions do assertEquals(ask(r, goal, yes = conditions - c, no = Set(c)).verdict, Verdict.Unknown, c)
    assertEquals(values(ask(r, s"find(work, [$push, angle = 0], V)", yes = conditions)), Set("400[J]"))
  }

  test("a loss is not taken for a gain by calling the work an energy") {
    val r = Joined.ready(rules(":- solver(k(kinetic_energy:\"J\", mass:\"kg\", velocity:\"m/s\"), " +
      "formula(\"kinetic_energy = 1/2 * mass * velocity^2\")) @ proved(\"k\", \"B\"). " +
      ":- solver(w(work:\"J\", change_in_kinetic_energy:\"J\"), formula(\"work = change_in_kinetic_energy\")) " +
      "@ proved(\"w\", \"B\"). :- same(work, kinetic_energy) when holds(\"the number for work is that for it\")."))
    assert(!r.same.exists(s => Set(s.a, s.b) == Set("work", "kinetic_energy")), r.same.toString)
    // it slides at 4 m/s until it stops: only that there was no energy at first gives a value, and that is refused
    val which = collection.mutable.Set[String]()
    val q = "find(change_in_kinetic_energy, [mass = 50[kg], velocity = 4[m/s]], V)"
    assertEquals(values(ask(r, q, asked = which += _)), Set.empty)
    assert(which.exists(_.contains("the kinetic energy is zero at the beginning")), which.toString)
  }

  test("a constant is not worked out, nor a quantity from what was found by it") {
    val r = Joined.ready(Constants.si ++ rules(":- solver(g(gain:\"1\", velocity:\"m/s\", speed_of_light:\"m/s\"), " +
      "formula(\"gain = 1 / sqrt(1 - velocity^2 / speed_of_light^2)\")) @ proved(\"g\", \"B\"). " +
      ":- solver(v(velocity:\"m/s\", acceleration:\"m/s^2\", time:\"s\"), " +
      "formula(\"velocity = acceleration * time\")) @ proved(\"v\", \"B\"). :- solver(p(way:\"m\", velocity:\"m/s\", time:\"s\"), " +
      "formula(\"way = velocity * time / 2\")) @ proved(\"p\", \"B\")."))
    val a = ask(r, "find(way, [acceleration = 2[m/s^2], time = 5[s]], V)")
    assertEquals(values(a), Set("25[m]"))
    assert(!a.ways.exists(_.steps.exists(s => s.contains("gain") || s.contains("speed_of_light ="))), a.toString)
  }

  test("what follows from a law that ends somewhere ends there too; two ways that nearly agree there are one") {
    val waves = """
      :- solver(broglie(wavelength:"m", planck_constant:"J*s", momentum:"kg*m/s"),
        formula("wavelength = planck_constant / momentum")) @ proved("p", "Q").
      :- solver(broglie_v(wavelength:"m", planck_constant:"J*s", mass:"kg", velocity:"m/s"),
        formula("wavelength = planck_constant / (mass * velocity)")) @ proved("mv", "Q")."""
    val r = Joined.ready(Constants.si ++ rules(waves + """
      :- solver(factor(factor:"1", velocity:"m/s", speed_of_light:"m/s"),
        formula("factor = 1 / sqrt(1 - velocity^2 / speed_of_light^2)")) @ proved("f", "R").
      :- solver(heavy(relativistic_mass:"kg", mass:"kg", factor:"1"),
        formula("relativistic_mass = mass * factor")) @ proved("M", "R").
      :- solver(moving(momentum:"kg*m/s", relativistic_mass:"kg", velocity:"m/s"),
        formula("momentum = relativistic_mass * velocity")) @ proved("Mv", "R").
      :- solver(moving_2(momentum:"kg*m/s", mass:"kg", factor:"1", velocity:"m/s"),
        formula("momentum = mass * factor * velocity")) @ proved("mfv", "R").
      :- solver(old(momentum:"kg*m/s", mass:"kg", velocity:"m/s"), formula("momentum = mass * velocity"))
        when velocity < 1/10 * speed_of_light @ proved("mv", "N").
      :- solver(exact(momentum:"kg*m/s", mass:"kg", velocity:"m/s", speed_of_light:"m/s"),
        formula("momentum = mass * velocity / sqrt(1 - velocity^2 / speed_of_light^2)")) @ proved("g", "R")."""))
    // the wave of a momentum has no border: it holds for light too
    val ends = r.solvers.collect { case (k, d) if d.when.exists(_.toString.contains("<")) => k.name }.toSet
    assertEquals(ends, Set("old", "broglie_v"))
    def of(goal: String, v: String) = values(ask(r, s"find($goal, [mass = 1[kg], velocity = $v[m/s]], V)"))
    // at 0.6 of light: 1.25 of the old momentum, and no other by way of the wavelength
    assertEquals(of("momentum", "179875474.8"), Set("224844343.5[m*kg*s^-1]"))
    assertEquals(of("momentum", "1000000").size, 1)
    assertEquals(of("wavelength", "1000000").size, 1)
  }

  test("a quantity taken for another on trust is no second opinion where the laws need none") {
    val r = rules("""
      :- effect(holds/1, said).
      :- solver(photo(energy_of_photon:"J", work_function:"J", kinetic_energy:"J"),
        formula("energy_of_photon = work_function + kinetic_energy")) when holds("light") @ proved("e", "Q").
      :- solver(done(work:"J", kinetic_energy:"J"), formula("work = kinetic_energy")) @ proved("w", "N").
      :- same(work, work_function) when holds("one work").""")
    val goal = "find(kinetic_energy, [energy_of_photon = 4[J], work_function = 3[J]], V)"
    assertEquals(values(ask(r, goal, yes = Set("light", "one work"))), Set("1[J]"))
    // refused, the law leaves the place to the other way
    assertEquals(values(ask(r, goal, yes = Set("one work"), no = Set("light"))), Set("3[J]"))
  }

  test("what a law says to equal a constant is compared where it is known, and asked where it is not") {
    val r = Joined.ready(Constants.si ++ rules("""
      :- solver(light(wavelength:"m", planck_constant:"J*s", mass:"kg", speed_of_light:"m/s"),
        formula("wavelength = planck_constant / (mass * speed_of_light)"))
        when holds("the object's speed equals the speed of light in a vacuum [for light]") @ stated("mc", "Q").
      :- solver(half(kinetic_energy:"J", mass:"kg", velocity:"m/s"),
        formula("kinetic_energy = mass * velocity^2 / 2")) @ proved("k", "N")."""))
    val law = r.solvers.collectFirst { case (k, d) if k.name == "light" => d }.get
    assert(law.when.exists(_.toString.contains("velocity =:= speed_of_light")), law.when.toString)
    assertEquals(rules(r.text), r)
    assertEquals(Joined.ready(r).solvers, r.solvers)
    val asked = scala.collection.mutable.Buffer.empty[String]
    def of(known: String) = ask(r, s"find(wavelength, [mass = 1[kg]$known], V)", yes = r.solvers.values.flatMap(d =>
      Compare.split(d.when)._2).collect { case Term.Struct("holds", Vector(Term.Text(c))) => c }.toSet,
      asked = asked += _)
    // granted by whoever is asked, and still not told of what is known to be slower
    assertEquals(of(", velocity = 179875474.8[m/s]").verdict, Verdict.Unknown)
    assert(asked.isEmpty, asked.toString)
    assertEquals((of(", velocity = 299792458[m/s]").ways.size, of("").ways.size), (1, 1))
    assertEquals(asked.toSet.size, 1)
    assertEquals(Compare.constant("the speed is not equal to the speed of light", Vector("speed_of_light"),
      _ => Vector("velocity")), None)
  }

  test("a sure way is not lost to one that ends; one quantity said to be so is no guess; opposite readings of a case") {
    val light = "the object's speed equals the speed of light in a vacuum"
    val r = Joined.ready(Constants.si ++ rules(s"""
      :- effect(holds/1, said).
      :- solver(rest(rest_energy:"J", mass:"kg", speed_of_light:"m/s"),
        formula("rest_energy = mass * speed_of_light^2")) when holds("it is at rest") @ stated("E0", "R").
      :- solver(any(energy:"J", mass:"kg", speed_of_light:"m/s"), formula("energy = mass * speed_of_light^2"))
        when holds("$light") @ proved("E", "Q").
      :- solver(way(way:"m", velocity:"m/s", time:"s"), formula("way = velocity * time")) @ proved("v", "N").
      :- solver(all(energy:"J", rest_energy:"J"), formula("energy = 1 * rest_energy")) @ proved("e", "R").
      :- solver(wave(wavelength:"m", planck_constant:"J*s", mass:"kg", speed_of_light:"m/s"),
        formula("planck_constant / wavelength = mass * speed_of_light")) when holds("$light") @ stated("mc", "Q").
      :- solver(wave_2(wavelength:"m", planck_constant:"J*s", mass:"kg", speed_of_light:"m/s"),
        formula("wavelength = planck_constant / (mass * speed_of_light)"))
        when holds("${light.replace("equals", "is not equal to")}") @ stated("mc", "Q")."""))
    assertEquals(r.solvers.keySet.map(_.name).filter(_.startsWith("wave")), Set("wave"))
    val all = r.solvers.values.flatMap(d => Compare.split(d.when)._2)
      .collect { case Term.Struct("holds", Vector(Term.Text(c))) => c }.toSet
    assertEquals(ask(r, "find(rest_energy, [mass = 1[kg], velocity = 3[m/s]], V)", yes = all).ways.size, 1)

    val named = rules("""
      :- effect(holds/1, said).
      :- same(x, y) @ said("x is y").
      :- same(x, y) when holds("the only x here is the y").
      :- solver(p(x:"m", w:"m"), formula("x = 2 * w")).
      :- solver(q(y:"m", w:"m", k:"1"), formula("y = k * w")).""")
    // two laws disagree, and that is told
    assertEquals(values(ask(named, "find(y, [w = 1[m], k = 3], V)", yes = Set("the only x here is the y"))),
      Set("2[m]", "3[m]"))
  }

  test("a condition names a quantity with an article or without") {
    val r = rules("""
      :- effect(holds/1, said).
      :- solver(freed(energy_of_photon:"J", work_function:"J", kinetic_energy:"J"),
        formula("energy_of_photon = work_function + kinetic_energy")) when energy_of_the_photon > work_function
        @ proved("e", "Q").""")
    def of(e: Int) = ask(r, s"find(kinetic_energy, [energy_of_photon = $e[J], work_function = 3[J]], V)")
    assertEquals((values(of(4)), of(4).open), (Set("1[J]"), Vector.empty))
    assertEquals(of(3).verdict, Verdict.Unknown)
  }

  test("what is less than nothing is no height, found by a law or under another name") {
    val r = rules(""":- solver(w(work:"J", force:"N", displacement:"m"),
      formula("work = force * displacement")) @ proved("Work is force by displacement", "A").
      :- same(displacement, height) @ said("up").""")
    def found(force: Int) = values(ask(r, s"find(height, [work = 20[J], force = $force[N]], V)"))
    assertEquals(found(10), Set("2[m]"))
    assertEquals(found(-10), Set.empty[String])
  }
