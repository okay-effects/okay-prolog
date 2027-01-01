//> using scala 3.3.8
import java.nio.file.*
import scala.math.*

/** tasks for the orchestrator with the books and without them; the right answers are counted here, by formulas and a
 * search of roots written apart from okay-prolog's solver. `scala-cli run tasks.scala -- tasks.jsonl` */
@main def tasks(out: String): Unit =
  val (h, m, e, c) = (6.62607015e-34, 9.1093837e-31, 1.602176634e-19, 299792458.0)
  val hb = h / (2 * Pi)
  /** level n of a well `l` wide and `v` deep, outside which the wave dies away: k l = n pi - 2 asin(hb k / sqrt(2
      m v)) */
  def level(l: Double, v: Double, n: Int): Double =
    val top = sqrt(2 * m * v) / hb
    def f(k: Double) = k * l - n * Pi + 2 * asin(min(1, k / top))
    require(f(top) > 0, "no such level")
    val k = (1 to 200).foldLeft((0.0, top)) { case ((a, b), _) => val x = (a + b) / 2; if f(x) > 0 then (a, x)
      else (x, b) }._1
    pow(hb * k, 2) / (2 * m)
  def through(en: Double, v: Double, a: Double): Double =
    val q = sqrt(2 * m * abs(v - en)) / hb * a
    if en < v then 1 / (1 + v * v * pow(sinh(q), 2) / (4 * en * (v - en)))
    else 1 / (1 + v * v * pow(sin(q), 2) / (4 * en * (en - v)))
  def part(l: Double, n: Int, a: Double, b: Double): Double =
    def g(x: Double) = x / l - sin(2 * Pi * n * x / l) / (2 * Pi * n)
    g(b) - g(a)
  val nm = 1e-9
  // known from the exams of okay-prolog, its solver apart
  require(abs(level(nm, 3e-19, 2) / 1.3959e-19 - 1) < 1e-3 && abs(through(4e-19, 8e-19, 0.2 * nm) - 0.1453) < 1e-3)
  val all = Vector[(String, String, Double)](
    ("well", "An electron sits in a well 0.8 nm wide and 4*10^-19 J deep. What is the energy of its second level, " +
      "counted " +
      "from the bottom of the well, in electronvolts?", level(0.8 * nm, 4e-19, 2) / e),
    ("well-photon", "An electron in a well 1.2 nm wide and 2 eV deep falls from the second level to the first and " +
      "gives out " +
      "one photon. What is the wavelength of the photon, in nanometres?",
      h * c / (level(1.2 * nm, 2 * e, 2) - level(1.2 * nm, 2 * e, 1)) / nm),
    ("barrier", "A million electrons, each with an energy of 2 eV, come to a barrier 3 eV high and 0.5 nm wide. " +
      "How many of " +
      "them pass through it on average?", 1e6 * through(2 * e, 3 * e, 0.5 * nm)),
    ("barrier-twice", "Electrons of 1 eV meet a barrier 4 eV high. How many times less probable is it that an " +
      "electron " +
      "passes if the barrier is 0.6 nm wide instead of 0.3 nm?", through(e, 4 * e, 0.3 * nm) / through(e, 4 * e,
      0.6 * nm)),
    ("barrier-over", "An electron of 7 eV flies at a barrier 5 eV high and 0.4 nm wide. What is the probability, " +
      "in percent, " +
      "that it is thrown back?", 100 * (1 - through(7 * e, 5 * e, 0.4 * nm))),
    ("place", "A particle is on the second level of a box 1.5 nm wide with impenetrable walls. In 5000 such boxes, " +
      "in how " +
      "many on average is it found between 0.2 nm and 0.5 nm from the left wall?", 5000 * part(1.5, 2, 0.2, 0.5)),
    ("spring", "An electron is held by a force like that of a spring with a spring constant of 50 N/m and goes " +
      "from its " +
      "third level to its first, giving out one photon. What is the photon's wavelength, in nanometres?",
      h * c / (2 * hb * sqrt(50 / m)) / nm),
    ("heater", "A heater with a resistance of 20 ohm is joined to 230 V and warms 2 kg of water by 50 K, nothing " +
      "is lost; the " +
      "specific heat capacity of water is 4200 J/(kg*K). Electricity costs 0.25 euro per kWh. What does it cost, " +
      "in cents?",
      2 * 4200 * 50 / 3.6e6 * 25),
    ("decay", "A sample has 6*10^10 undecayed nuclei, and their half life is 8 days. What is its activity after 24 " +
      "days, in " +
      "becquerels?", 6e10 / 8 * log(2) / (8 * 86400)),
    ("fast", "An electron at rest is given a kinetic energy of 3.2*10^-14 J. What part of the speed of light is " +
      "its speed " +
      "then?", sqrt(1 - pow(1 + 3.2e-14 / (m * c * c), -2))),
    ("siren", "An ambulance with a siren of 700 Hz drives at 30 m/s past a person who stands still; the speed of " +
      "sound is 340 " +
      "m/s. By how many hertz does the pitch heard fall when it has passed?", 700.0 * 340 / 310 - 700.0 * 340 / 370),
    ("metal", "Light of 200 nm falls on a metal with a work function of 4.3 eV. What is the greatest speed of the " +
      "electrons " +
      "set free, in km/s?", sqrt(2 * (h * c / (200 * nm) - 4.3 * e) / m) / 1000))
  Files.writeString(Path.of(out), all.map((id, q, w) => s"""{"id":"$id","prompt":"$q","want":$w}""").mkString("",
      "\n", "\n"))
  all.foreach((id, _, w) => println(f"$id%-14s $w%.6g"))
