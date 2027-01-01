package okay.prolog.qwen

import okay.prolog.*
import okay.scala3.*
import java.nio.file.{Files, Path}

/** the program `examples/physics/waves.pl`: names over the solver of waves, joined to laws by `find` */
class WavesProgramSuite extends munit.FunSuite:
  private lazy val program: Rules =
    val file = Vector("", "../", "../../").map(up => Path.of(s"${up}examples/physics/waves.pl")).find(Files.exists(_))
    val r = Rules.parse(Files.readString(file.getOrElse(fail("no waves.pl")))).fold(w => fail(w), identity)
    Constants.si ++ r ++ Rules.parse(""":- solver(photon(energy_of_photon:"J", planck_constant:"J*s",
      speed_of_light:"m/s", wavelength:"m"),
      formula("energy_of_photon = planck_constant * speed_of_light / wavelength"))
      @ proved("E = h c / l").""").fold(w => fail(w), identity)
  /** the values found; `no`: a condition with this in it is denied, all others are granted */
  private def find(what: String, known: String, no: String = "nothing", program: Rules = program): Vector[Double] =
    val goal = Parse.term(s"find($what, [$known], V)").fold(w => fail(w), identity)
    run(Solve.ask[Pure](program, goal)((g, _) => pure(
      if g.toString.contains(no) then World.Reply(Vector.empty) else World.Reply.of(g)))).ways.map(_.values("V"))
      .collect { case Term.Num(q) => q.value.toBigDecimal.toDouble }
  private def one(got: Vector[Double], want: Double)(using munit.Location): Unit = got match
    case Vector(x) => assert(math.abs(x - want) <= 1e-3 * want, s"$x, and not $want")
    case more => fail(s"one value was expected: $more")
  private val box = "width_of_well = 1[nm]"

  test("the levels, the place, the passage; the electron's mass is told if nobody told another") {
    one(find("energy_of_level", s"$box, level_number = 1"), 6.0247e-20)
    one(find("energy_of_level", s"$box, depth_of_well = 0.0000000000000000003[J], " +
      "level_number = 2", "infinitely"), 1.3959e-19)
    one(find("probability_of_finding", s"$box, level_number = 1, beginning_of_region = 0[m], " +
      "end_of_region = 0.25[nm]"), 0.09085)
    one(find("probability_of_passing", "energy_of_particle = 3[eV], height_of_barrier = 5[eV], " +
      "width_of_barrier = 0.2[nm]"), 0.1917)
    one(find("probability_of_passing", "energy = 3[eV], height_of_barrier = 5[eV], width_of_barrier = 0.2[nm]"),
      0.1917)
    val met = "kinetic_energy = 3[eV], height_of_barrier = 5[eV], width_of_barrier = 0.2[nm]"
    one(find("probability_of_passing", met), 0.1917)
    one(find("probability_of_being_thrown_back", met), 0.8083)
    // beside the laws of the rest energy, made ready as a gateway does it
    val whole = Joined.ready(program ++ Rules.parse(""":- solver(total(total_energy:"J", mass:"kg", speed_of_light:"m/s",
      kinetic_energy:"J"), formula("total_energy = mass * speed_of_light^2 + kinetic_energy"))
      @ proved("E = m c^2 + K").""").fold(w => fail(w), identity))
    one(find("probability_of_passing", met, program = whole), 0.1917)
  }

  test("the level at the beginning is the level, where the particle stays in it") {
    val first = s"$box, initial_level_number = 1, beginning_of_region = 0[m], end_of_region = 0.25[nm]"
    one(find("probability_of_finding", first), 0.09085)
    assertEquals(find("probability_of_finding", first, "stays in one level"), Vector.empty)
  }

  test("a law goes on from the solver: the wavelength of the photon between two levels") {
    one(find("wavelength", s"$box, initial_level_number = 2, level_number = 1"), 1.099e-6)
    assertEquals(find("wavelength", s"$box, initial_level_number = 1, level_number = 2"), Vector.empty)
  }

  test("the photon of a well of finite depth, and not that of an endless one") {
    val well = "width_of_well = 1[nm], depth_of_well = 5[eV], initial_level_number = 3, level_number = 1"
    one(find("wavelength", well, "infinitely high"), 588.327e-9)
  }

  test("near the rest energy the equation does not hold, and nothing is told") {
    assertEquals(find("energy_of_level", "width_of_well = 0.001[nm], level_number = 1"), Vector.empty)
  }
