package okay.prolog

import okay.calc.Quantity
import okay.scala3.*

class CompileSuite extends munit.FunSuite:
  private val page = Passage("a page", "The speed is the way divided by the time. A cyclist who goes 36 km in 2 h " +
    "has a speed of 5 m/s. Every whale is a mammal. Every mammal breathes air. Moby is a whale. " +
    "So Moby breathes air. " +
    "A boat floats if its load is light.")
  private val good = Vector(
    """:- solver(speed(speed:"m/s", way:"m", time:"s"), formula("speed = way / time"))
      @ stated("The speed is the way divided by the time").""",
    """speed(5[m/s], 36[km], 2[h]) @ example("goes 36 km in 2 h has a speed of 5 m/s").""",
    """mammal(X) :- whale(X) @ stated("Every whale is a mammal").""",
    """breathes(X, air) :- mammal(X) @ stated("Every mammal breathes air").""",
    """whale(moby) @ stated("Moby is a whale").""",
    """breathes(moby, air) @ example("So Moby breathes air").""",
    """floats(X) :- boat(X), light(X) @ stated("A boat floats if its load is light").""")
  private def compiled(first: Vector[String], then_ : Vector[String] = Vector.empty): Book =
    run(handle(Compile.book[Read](Vector(page)), Handler.tail[Read, Pure, Book, Book](pure)([X] => (op: Read[X]) =>
      op match { case Read.Propose(_, _, refused) => if refused.isEmpty then first else then_ })))

  test("a page becomes a program: its examples prove its rules, the rest is only stated") {
    val b = compiled(good)
    assertEquals(b.refused, Vector.empty)
    assert(b.examples.forall(_.holds), b.examples.toString)
    val kinds = b.rules.clauses.map(c => c.head.name -> c.from.get.kind)
    assertEquals(kinds, Vector("mammal" -> "proved", "breathes" -> "proved", "whale" -> "stated",
      "floats" -> "stated"))
    assertEquals(b.rules.solvers.values.map(_.from.get.kind).toVector, Vector("proved"))
    assertEquals(b.holes, Vector(Key("boat", 1), Key("light", 1)))
    assertEquals(Rules.parse(b.text), Right(b.rules))
    // a use of it says the book's words, and what is taken on its word alone
    val a = Solve.alone(b.rules, Parse.term("breathes(X, air)").toOption.get).ways.head
    assertEquals(a.because, Vector(Assumption("stated", "Moby is a whale")))
    assertEquals(a.quotes.size, 3)
  }

  test("a number is the book's with its unit: one over an hour, a unit of many parts; two moments are said in words") {
    val text = "The decay constant is equal to 0.1h^(-1). k: a constant, 8.988×10^(9) (N·m^(2)/C^(2)). " +
      "For a gas the law is P_1 × V_1 = P_2 × V_2."
    def why(s: String) = run(handle(Compile.book[Read](Vector(Passage("p", text)), mends = 0),
      Handler.tail[Read, Pure, Book, Book](pure)([X] => (op: Read[X]) =>
        op match { case Read.Propose(_, _, _) => Vector(s) }))).refused
    assertEquals(why("decay_constant = 0.1[h^-1] @ stated(\"The decay constant is equal to 0.1h^(-1)\")"), Vector.empty)
    assertEquals(why("coulomb_constant = 8.988e9[N*m^2/C^2] @ stated(\"k: a constant, 8.988×10^(9) (N·m^(2)/C^(2))\")"),
      Vector.empty)
    assert(why("coulomb_constant = 9.1e9[N*m^2/C^2] @ stated(\"k: a constant, 8.988×10^(9) (N·m^(2)/C^(2))\")").nonEmpty)
    val gas = why(":- solver(pressure(pressure_1:\"Pa\", volume_1:\"m^3\", pressure_2:\"Pa\", volume_2:\"m^3\"), " +
      "formula(\"pressure_1 * volume_1 = pressure_2 * volume_2\")) @ stated(\"the law is P_1 × V_1 = P_2 × V_2\")")
    assert(gas.exists(_.why.contains("initial_pressure")), gas.toString)
  }

  test("what the text does not allow is refused, and may be mended") {
    val bad = Vector(
      """whale(moby) @ stated("Moby is a big whale").""" -> "not in the text",
      """whale(nemo) @ stated("Moby is a whale").""" -> "not a word",
      """length(moby, 30[m]) @ stated("Moby is a whale").""" -> "not in the words",
      """breathes(X, Y) :- mammal(X) @ stated("Every mammal breathes air").""" -> "not found by the body",
      """whale(moby).""" -> "ends with @",
      """whale(moby""" -> "expected")
    for (s, why) <- bad do
      val b = compiled(Vector(s), Vector(good(4)))
      assertEquals(b.rules.clauses.size, 1)
      val alone = compiled(Vector(s), Vector(s)).refused
      assert(alone.head.why.contains(why), alone.toString)
  }

  test("an example proves nothing by a rule that says yes to all, nor by its own words") {
    val all = compiled(Vector("""breathes(X, Y) :- X = X, Y = Y @ stated("Every mammal breathes air").""", good(5)))
    assertEquals(all.rules.clauses.head.from.get.kind, "stated")
    val own = compiled(Vector("""breathes(X, air) :- X = moby @ stated("So Moby breathes air").""", good(5)))
    assertEquals(own.rules.clauses.head.from.get.kind, "stated")
  }

  test("a law keeps the condition the book gives it, and only the book's words are taken for one") {
    val law = """:- solver(speed(speed:"m/s", way:"m", time:"s"), formula("speed = way / time")) when """
    val by = """ @ stated("The speed is the way divided by the time")."""
    val good = law + Compile.condition("the load is light", "its load is light") + by
    val b = compiled(Vector(good))
    assertEquals(b.refused, Vector.empty)
    assertEquals(b.rules.solvers.values.flatMap(_.when).toVector,
      Vector(Joined.holds("the load is light [its load is light]")))
    // the law's own condition is not put aside for the general one
    assertEquals(Joined.ready(b.rules).solvers.values.flatMap(_.when).size, 1)
    for bad <- Vector(Compile.condition("the load is light", "the load is heavy").toString, "true") do
      assertEquals(compiled(Vector(law + bad + by), Vector(law + bad + by)).rules.solvers.size, 0, bad)
  }

  test("a comparison the book makes is written by code, if its words say it") {
    val p = Passage("r",
      "If the speed is much less than that of light, the energy is half the mass times the speed squared.")
    val law = """:- solver(energy(energy:"J", mass:"kg", speed:"m/s"),
      formula("energy = 1/2 * mass * speed^2")) when """
    val by = """ @ stated("the energy is half the mass times the speed squared")."""
    def read(c: Term, base: Rules = Constants.si) =
      run(handle(Compile.book[Read](Vector(p), base, mends = 0), Handler.tail[Read, Pure, Book, Book](pure)(
        [X] => (op: Read[X]) => op match { case Read.Propose(_, _, _) => Vector(law + c + by) })))
    val said = "If the speed is much less than that of light"
    val b = read(Compare.said("far_below", "speed", "speed_of_light", said))
    assertEquals(b.refused, Vector.empty)
    assertEquals(b.rules.solvers.values.flatMap(_.when).map(_.toString).toVector,
      Vector("speed < 1 / 10 * speed_of_light"))
    // only the constant the law speaks of is kept with it
    assertEquals(b.rules.defaults.map(_.name), Vector("speed_of_light"))
    assertEquals(Rules.parse(b.rules.text), Right(b.rules))
    for (c, base, why) <- Vector(
        (Compare.said("far_above", "speed", "speed_of_light", "the energy is half the mass"), Constants.si,
          "do not say"),
        (Compare.said("far_below", "speed", "speed_of_light", "the speed is much less than sound"), Constants.si,
          "text"),
        (Compare.said("far_below", "mass", "speed_of_light", said), Constants.si, "measured differently"),
        (Compare.said("far_below", "speed", "speed_of_light", said), Rules.none, "no quantity")) do
      val bad = read(c, base)
      assertEquals(bad.rules.solvers.size, 0, why)
      assert(bad.refused.exists(_.why.contains(why)), bad.refused.toString)
  }

  test("an amount the book names is a law; two conditions of one law are both looked at") {
    val p = Passage("r", "The amount m c^(2) is known as the rest energy of the particle.\nIf the mass is constant, " +
      "F = m a.\nThis breaks down near the speed of light.\nK = m c^(2) + m u^(2) + ...")
    def read(s: String) = run(handle(Compile.book[Read](Vector(p), Constants.si, mends = 0),
      Handler.tail[Read, Pure, Book, Book](pure)([X] => (op: Read[X]) =>
        op match { case Read.Propose(_, _, _) => Vector(s) })))
    val rest = """:- solver(rest_energy(rest_energy:"J", mass:"kg", speed_of_light:"m/s"),
      formula("rest_energy = mass * speed_of_light^2")) @ stated("The amount m c^(2) is known as the rest energy")."""
    assertEquals(read(rest).rules.solvers.size, 1)
    val constant = Compile.condition("the mass does not change", "If the mass is constant")
    def law(end: Term) = s"""
      :- solver(force(force:"N", mass:"kg", acceleration:"m/s^2"), formula("force = mass * acceleration"))
      when ($constant, $end) @ stated("F = m a")."""
    val end = Compare.said("far_below", "velocity", "speed_of_light", "This breaks down near the speed of light")
    val b = read(law(end))
    assertEquals(b.rules.solvers.values.flatMap(_.when).map(Compare.parts(_).size).toVector, Vector(2))
    assertEquals(Rules.parse(b.rules.text), Right(b.rules))
    // made ready, the computed one stays and the other is asked with its law; and that once
    val r = Joined.ready(b.rules)
    val (compares, asked) = Compare.split(r.solvers.values.head.when)
    assertEquals((compares.size, asked.size), (1, 1))
    assert(asked.head.toString.contains("only if: the mass does not change"), asked.head.toString)
    assertEquals(Joined.ready(r), r)
    // a sum that goes on is no law, if nothing says where the rest is small
    val series = read(""":- solver(energy(energy:"J", mass:"kg", speed_of_light:"m/s", speed:"m/s"),
      formula("energy = mass * speed_of_light^2 + mass * speed^2")) @ stated("K = m c^(2) + m u^(2) + ...").""")
    assert(series.refused.exists(_.why.contains("goes on")), series.toString)
    // it breaks down near the border: `below` it is far below
    val near = read(law(Compare.said("below", "velocity", "speed_of_light", "breaks down near the speed of light")))
    assert(near.rules.solvers.values.head.when.get.toString.contains("< 1 / 10 * speed_of_light"), near.toString)
    // words the passage does not have take the law away with them
    assertEquals(read(law(Compare.said("far_below", "velocity", "speed_of_light", "It is low"))).rules.solvers.size, 0)
  }

  test("a number the words say is in the law") {
    val p = Passage("p", "Kinetic energy is half of the velocity squared times the mass.")
    def kept(formula: String) =
      val s = s":- solver(energy(energy:\"J\", velocity:\"m/s\", mass:\"kg\"), formula(\"energy = $formula\"))" +
        " @ stated(\"Kinetic energy is half of the velocity squared times the mass\")."
      run(handle(Compile.book[Read](Vector(p)), Handler.tail[Read, Pure, Book, Book](pure)([X] => (op: Read[X]) =>
        op match { case Read.Propose(_, _, _) => Vector(s) }))).rules.solvers.size
    val formulas = Vector("velocity^2 * mass", "velocity^2 * mass / 2", "1/2 * mass * velocity^2")
    assertEquals(formulas.map(kept), Vector(0, 1, 1))
  }

  test("a constant a book gives is the program's, with its power of ten; one the units are defined by stays exact") {
    val p = Passage("atom", "The energy of the orbit is E = -R h c / n^(2), where R is the Rydberg constant, " +
      "R = 1.097 × 10^(7) m^(−1), and h is Planck's constant, h = 6.63 × 10^(−34) J · s. " +
      "The energy of the second orbit is -5.45 × 10^(-19) J.")
    def read(unit: String) = run(handle(Compile.book[Read](Vector(p), Constants.si),
      Handler.tail[Read, Pure, Book, Book](pure)([X] => (op: Read[X]) => op match
        case Read.Propose(_, _, refused) => if refused.nonEmpty then Vector.empty[String] else Vector(
          ":- solver(orbit(orbit_energy:\"J\", rydberg_constant:\"m^-1\", planck_constant:\"J*s\", " +
            "speed_of_light:\"m/s\", orbit_number:\"1\"), formula(\"orbit_energy = -1 * rydberg_constant * " +
            "planck_constant * speed_of_light / orbit_number^2\")) @ stated(\"E = -R h c / n^(2)\").",
          s"rydberg_constant = 1.097e7[$unit] @ stated(\"R = 1.097 × 10^(7) m^(−1)\").",
          "planck_constant = 6.63e-34[J*s] @ stated(\"h = 6.63 × 10^(−34) J · s\").",
          "orbit_energy_of(-5.45e-19[J]) @ example(\"The energy of the second orbit is -5.45 × 10^(-19) J\")."))))
    val b = read("m^-1")
    assertEquals(b.refused, Vector.empty)
    assertEquals(b.rules.constants("rydberg_constant"), Quantity.parse("10970000 m^-1").get)
    assertEquals(b.rules.constants("planck_constant"), Constants.si.constants("planck_constant"))
    assertEquals(Rules.parse(b.text), Right(b.rules))
    val a = Solve.alone(b.rules, Parse.term("find(orbit_energy, [orbit_number = 2], E)").toOption.get)
    assert(a.ways.exists(w => Term.show(w.values("E"), 999).startsWith("-0.000000000000000000544")), a.toString)
    // measured another way than its law has it, it is refused
    assert(read("s^-1").refused.exists(_.why.contains("was measured in")), read("s^-1").refused.toString)
  }

  test("a law is not read from words that say no law") {
    val law = """:- solver(speed(speed:"m/s", way:"m", time:"s"), formula("speed = way / time")) @ stated(""""
    def kept(quote: String) = compiled(Vector(law + quote + "\")."), Vector(law + quote + "\").")).rules.solvers.size
    assertEquals(kept("has a speed of 5 m/s"), 0)
    assertEquals(kept("The speed is the way divided"), 1)
  }

  test("what the formula does is said by the words; a letter is no name, spelled out or not") {
    val words = "Moment of inertia (I): Describes mass and its distribution (kg·m²). The moment is the mass times the " +
      "square of the distance. Pressure is force per unit area. The gain is the end less the start. " +
      "omega: angular speed (rad/s). The gain equals the negative loss"
    def kept(values: String, formula: String, quote: String) =
      val s = s":- solver(p($values), formula(\"$formula\")) @ stated(\"$quote\")."
      run(handle(Compile.book[Read](Vector(Passage("p", words))), Handler.tail[Read, Pure, Book, Book](pure)([X] =>
        (op: Read[X]) => op match { case Read.Propose(_, _, _) => Vector(s) }))).rules.solvers.size
    val moment = "moment:\"kg*m^2\", mass:\"kg\", "
    val describes = "Describes mass and its distribution (kg·m²)"
    assertEquals(kept(moment + "distribution:\"m^2\"", "moment = mass * distribution", describes), 0)
    val square = "The moment is the mass times the square of the distance"
    assertEquals(kept(moment + "distance:\"m\"", "moment = mass * distance^2", square), 1)
    assertEquals(kept(moment + "distance:\"m^2\"", "moment = mass / distance", square), 0)
    val pressure = "pressure:\"Pa\", force:\"N\", area:\"m^2\""
    assertEquals(kept(pressure, "pressure = force / area", "Pressure is force per unit area"), 1)
    assertEquals(kept("gain:\"J\", end:\"J\", start:\"J\"", "gain = end - start",
      "The gain is the end less the start"), 1)
    // a sign, or a number, is no product
    assertEquals(kept("gain:\"J\", loss:\"J\"", "gain = -1 * loss", "The gain equals the negative loss"), 1)
    assertEquals(kept("change_in_ke:\"J\", loss:\"J\"", "change_in_ke = -1 * loss", "The gain equals the negative loss"), 0)
    assertEquals(kept("angular_speed:\"s^-1\", omega:\"s^-1\"", "angular_speed = omega",
      "omega: angular speed (rad/s)"), 0)
  }

  test("an equality nothing was read from is asked about once more, and is told if nothing comes of it") {
    val p = Passage("p", "Work is force times way:\nW = F x\nand power is the rate of work.")
    val law = ":- solver(work(work:\"J\", force:\"N\", way:\"m\"), formula(\"work = force * way\")) @ stated(\"W = F x\")."
    def read(second: Vector[String]) =
      var asked = Vector.empty[(Vector[Key], Vector[Refused])]
      val b = run(handle(Compile.book[Read](Vector(p, p)), Handler.tail[Read, Pure, Book, Book](pure)([X] =>
        (op: Read[X]) => op match { case Read.Propose(_, known, refused) =>
          asked = asked :+ (known, refused)
          if refused.isEmpty then Vector.empty[String] else second })))
      (b, asked)
    val (b, asked) = read(Vector(law))
    assertEquals((b.rules.solvers.size, b.refused), (1, Vector.empty))
    // read once, it is not asked about at the next reading, which is told the names
    assertEquals(asked.map(_._2.size), Vector(0, 1, 0))
    assert(asked.last._1.contains(Key("force", 0)))
    assertEquals(read(Vector.empty)._1.refused.map(_.why).distinct, Vector("nothing was read from this equality"))
  }

  test("a page is cut at its headings; a law under the title is not lost, what the site says of itself is") {
    val page = "https://x\nT\n2026\n\n# Force - Wikibooks, open books for an open world\nFrom Wikibooks, open " +
      "books for an open world\n< Physics\nForce is equal to mass times acceleration.\n\n# Units\n" +
      "The newton is the unit of force."
    assertEquals(Compile.sections(page), Vector("Force is equal to mass times acceleration.",
      "Units\nThe newton is the unit of force."))
    assertEquals(Compile.sections("https://x\n\n\n\n# The photon\nThe energy of a photon is h f, E = h f"),
      Vector("The photon\nThe energy of a photon is h f, E = h f"))
  }

  test("a worked calculation is not asked about as a law nobody read") {
    val p = Passage("atom", "E = -R h c / n^(2)\nE = -(7.27 × 10^(-27) J s) (3 × 10^8 m/s) / 9\nE = -2.42 × 10^(-19) J")
    val b = run(handle(Compile.book[Read](Vector(p)), Handler.tail[Read, Pure, Book, Book](pure)([X] => (op: Read[X]) =>
      op match { case Read.Propose(_, _, _) => Vector.empty[String] })))
    assertEquals(b.refused.map(_.sentence), Vector("law @ stated(\"E = -R h c / n^(2)\")."))
  }

  test("an example that does not follow is told") {
    val b = compiled(good.updated(0, good(0).replace("way / time", "2 * way / time")))
    assertEquals(b.examples.filterNot(_.holds).map(_.why), Vector("it does not follow"))
    assertEquals(b.rules.solvers.values.head.from.get.kind, "stated")
  }
