package okay.prolog.qwen

import okay.llm.Llm
import okay.prolog.*
import okay.prolog.llm.Reader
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

  test("the end less the beginning is read as a change") {
    val j = Vector("work", "energy_final", "energy_initial").map(_ -> "J")
    assertEquals(Reader.changes("work = -1 * (energy_final - energy_initial)", j),
      ("work = -1 * change_in_energy", Vector("work" -> "J", "change_in_energy" -> "J")))
    assertEquals(Reader.changes("work = energy_final", j.take(2)), ("work = energy_final", j.take(2)))
  }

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

  test("a name the book does not have is refused, not denied") {
    import okay.effects.json.Json
    val f = Functions.of(rules(whales)).find(_.key.name == "breathes").get
    def call(who: String) = f.goal(Json.obj("arg1" -> Json.Str(who), "arg2" -> Json.Str("air")))
    assert(call("a_whale").left.exists(_.contains("no name 'a_whale'")))
    assertEquals(call("Moby").map(_.toString), Right("breathes(moby, air)"))
  }

  test("two books joined, packed and read back: a model calls find, and is asked of the condition it stands on") {
    val r = Joined.ready(rules("""
      :- solver(work(work:"J", force:"N", way:"m"), formula("work = force * way")) @ stated("w", "A").
      :- solver(motion(energy:"J", mass:"kg", speed:"m/s"),
        formula("energy = 1/2 * mass * speed^2")) @ proved("e", "B").
      :- same(work, energy) @ said("work is energy")."""))
    val p = stored(pack(r.text))
    assertEquals(p.rules, r)
    val call = "<tool_call>\n{\"name\": \"find\", \"arguments\": {\"target\": \"speed\", \"known\": [" +
      "{\"name\": \"force\", \"value\": \"100 N\"}, {\"name\": \"way\", \"value\": \"4 m\"}, " +
      "{\"name\": \"mass\", \"value\": \"50 kg\"}]}}\n</tool_call>"
    def talk(verdict: String) = run(Llm.fake[Llm, Pure, Spoken](t =>
      if t.contains("May it be taken") then s"{\"why\":\"so\",\"answer\":\"$verdict\"}"
      else if t.startsWith("value = ") || t.startsWith("not known") then t.takeWhile(_ != '(') else call)(
      Functions.converse[Llm](p, "How fast is the sled?")))
    assertEquals(talk("yes").text, "value = 4 m/s")
    assert(talk("no").text.startsWith("not known: speed is not found from"))
    // a question is read by a schema, and the program's own words are the answer
    def asked(reading: String) = run(Llm.fake[Llm, Pure, Spoken](t =>
      if t.startsWith("Read the question") then reading
      else if t.contains("May it be taken") then "{\"why\":\"so\",\"answer\":\"yes\"}" else "none fits")(
      Functions.ask[Llm](p, "How fast is the sled?")))
    val known = "[{\"name\":\"force\",\"value\":\"100 N\"},{\"name\":\"way\",\"value\":\"4 m\"}," +
      "{\"name\":\"speed\",\"value\":\"0 m/s\"},{\"name\":\"mass\",\"value\":\"50 kg\"}]"
    assertEquals(asked(s"{\"known\":$known,\"target\":\"speed\"}").text, "The speed is 4 m/s.")
    assert(asked("{\"known\":[],\"target\":\"speed\"}").text.startsWith("The program does not tell the speed"))
    assertEquals(asked("{\"known\":[],\"target\":\"none\"}"), Spoken("none fits", Vector.empty, true))
    // answered from its own head, it is sent back to the program, once
    val own = run(Llm.fake[Llm, Pure, Spoken](t =>
      if t.startsWith("You have not asked") then call else if t.startsWith("value = ") then "4 m/s"
      else if t.contains("May it be taken") then "{\"why\":\"so\",\"answer\":\"yes\"}" else "I guess 5 m/s")(
      Functions.converse[Llm](p, "How fast is the sled?")))
    assertEquals((own.text, own.log.size, own.own), ("4 m/s", 1, false))
    assertEquals(run(Llm.fake[Llm, Pure, Spoken](_ => "I guess")(
      Functions.converse[Llm](p, "How fast?"))), Spoken("I guess", Vector.empty, true))
    assertEquals(Functions.of(r).map(_.key.name), Vector("find"))
    val find = Functions.of(r).find(_.key.name == "find").get
    import okay.effects.json.Json
    assert(find.goal(Json.fromText("{\"target\":\"height\",\"known\":[]}")).left.exists(_.contains("no law speaks")))
  }

  test("a model runs the program: its call is answered, and it goes on") {
    val call = "<tool_call>\n{\"name\": \"speed\", \"arguments\": " +
      "{\"way\": \"36 km\", \"time\": \"2 h\"}}\n</tool_call>"
    val Spoken(said, log, own) = run(Llm.fake[Llm, Pure, Spoken](t =>
      if t.startsWith("v = ") then s"It is ${t.drop(4)}." else call)(
      Functions.converse[Llm](pack(whales), "How fast?")))
    assertEquals(said, "It is 5 m/s.")
    assertEquals(log, Vector("speed(V, 36000[m], 7200[s])  =>  v = 5 m/s"))
    assert(!own)
  }

  test("an answer is the program's only if the program told it, not if a call was made besides") {
    val yes = Vector("yes (stated: Also common is the calorie)")
    assert(!Functions.told("It warms by 1000 degrees.", "How much warmer does 1 kg get from 4200 J?", yes))
    assert(!Functions.told("I do not know.", "How fast?", Vector.empty))
    assert(Functions.told("Moby breathes air.", "What does Moby breathe?", Vector("arg2 = air")))
    assert(Functions.told("The speed is 5 m/s.", "How fast?", Vector("v = 5 m/s")))
    assert(!Functions.told("The speed is 18 km/h.", "How fast?", Vector("v = 5 m/s")))
  }
