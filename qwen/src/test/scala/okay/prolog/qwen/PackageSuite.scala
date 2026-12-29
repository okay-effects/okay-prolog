package okay.prolog.qwen

import okay.llm.Llm
import okay.prolog.*
import okay.prolog.llm.{Functions, Spoken}
import okay.scala3.*
import java.nio.file.Files
import scala.util.Random

class PackageSuite extends munit.FunSuite:
  private def rules(s: String): Rules = Rules.parse(s).fold(w => fail(w), identity)
  private def goal(s: String): Term = Parse.term(s).fold(w => fail(w), identity)
  private def pack(s: String): Package = Package.of(rules(s)).fold(w => fail(w), identity)
  private def stored(p: Package): Package =
    val dir = Files.createTempDirectory("okay-prolog")
    p.save(dir, "qwen3", None)
    Package.load(dir).fold(w => fail(w), identity)

  private val whales = """
    :- solver(speed(v:"m/s", way:"m", time:"s"), formula("v = way / time")) @ proved("speed is way by time").
    :- meaning(whale, "0110").
    whale(moby) @ stated("Moby is a whale").
    fish(nemo).
    mammal(X) :- whale(X) @ proved("Every whale is a mammal").
    breathes(X, air) :- mammal(X) @ stated("Every mammal breathes air").
    dry(X) :- fish(X), not wet(X).
    wet(nemo).
    odd(X) :- dry(X).
  """

  test("LAW: the weights, written and read back, give what follows by the rules, on random programs and facts") {
    val rnd = Random(11)
    var tried = 0
    for i <- 1 to 40 do
      def name = "abcd"(rnd.nextInt(4)).toString
      def pred = "pqr"(rnd.nextInt(3)).toString
      val facts = Seq.fill(5)(s"$pred($name, $name).").distinct
      val text = facts.mkString("\n") + "\n" + Seq.fill(2)(
        s"$pred(X, Z) :- $pred(X, Y), $pred(Y, Z).").mkString("\n") + s"\ns(X) :- $pred(X, Y), $pred(Y, X)."
      // the solver's own search does not end on every recursion: what follows is compared by a plain closure
      Package.of(rules(text)) match
        case Left(why) => assert(why.contains("more than"), why)
        case Right(p) => p.block.foreach { b =>
          tried += 1
          val some = p.ground.facts.toSet.filter(_ => rnd.nextInt(4) > 0)
          def close(known: Set[Term]): Set[Term] =
            val more = known ++ p.ground.rules.collect { case (_, ps, c) if ps.forall(known) => c }
            if more == known then known else close(more)
          val read = if i <= 5 then stored(p).block.get else b
          assertEquals(read.run(some).keySet, close(some)) }
    assert(tried >= 20, s"only $tried programs had weights")
  }

  test("the same answers with the same reasons, by the weights and by the solver; and what stays with the solver") {
    val p = stored(pack(whales))
    for g <- Vector("breathes(X, air)", "mammal(moby)", "mammal(nemo)", "speed(V, 36[km], 2[h])", "dry(nemo)") do
      val (a, b) = (p.answer(goal(g)), Solve.alone(p.rules, goal(g)))
      assertEquals((a.verdict, a.ways.map(w => (w.values, w.because.toSet))),
        (b.verdict, b.ways.map(w => (w.values, w.because.toSet))), g)
    assertEquals(p.ground.outside.keySet, Set(Key("speed", 3), Key("dry", 1), Key("odd", 1)))
  }

  test("two books joined are the same program, packed and read back") {
    val r = Joined.ready(rules("""
      :- solver(work(work:"J", force:"N", way:"m"), formula("work = force * way")) @ stated("w", "A").
      :- solver(motion(energy:"J", mass:"kg", speed:"m/s"),
        formula("energy = 1/2 * mass * speed^2")) @ proved("e", "B").
      :- same(work, energy) @ said("work is energy")."""))
    val p = stored(pack(r.text))
    assertEquals(p.rules, r)
    val reading = "{\"known\":[{\"name\":\"force\",\"value\":\"100 N\"},{\"name\":\"way\",\"value\":\"4 m\"}," +
      "{\"name\":\"mass\",\"value\":\"50 kg\"}],\"target\":\"speed\"}"
    assertEquals(run(Llm.fake[Llm, Pure, Spoken](t => if t.startsWith("Read the question") then reading
      else "{\"why\":\"so\",\"answer\":\"yes\"}")(Functions.ask[Llm](p, "How fast is the sled?"))).text,
      "The speed is 4 m/s.")
  }
