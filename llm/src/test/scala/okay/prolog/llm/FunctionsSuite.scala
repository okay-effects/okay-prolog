package okay.prolog.llm

import okay.effects.json.Json
import okay.llm.Llm
import okay.prolog.*
import okay.scala3.*

/** a model reads, chooses and says; the program answers. On the JVM and on Scala Native */
class FunctionsSuite extends munit.FunSuite:
  private def rules(s: String): Rules = Rules.parse(s).fold(w => fail(w), identity)

  test("the end less the beginning is read as a change") {
    val j = Vector("work", "energy_final", "energy_initial").map(_ -> "J")
    assertEquals(Reader.changes("work = -1 * (energy_final - energy_initial)", j),
      ("work = -1 * change_in_energy", Vector("work" -> "J", "change_in_energy" -> "J")))
    assertEquals(Reader.changes("work = energy_final", j.take(2)), ("work = energy_final", j.take(2)))
  }

  test("a law read with a comparison is written as one; with none, its case stays in words") {
    def read(compares: String) = Reader.sentences("[{\"quote\":\"if u is small, K = m u^(2) / 2\",\"kind\":" +
      "\"formula\",\"sentence\":\"energy = mass * speed^2 / 2\",\"values\":[{\"name\":\"energy\",\"unit\":\"J\"}," +
      "{\"name\":\"mass\",\"unit\":\"kg\"},{\"name\":\"speed\",\"unit\":\"m/s\"}],\"only_if\":{\"condition\":" +
      s"\"the speed is low\",\"words\":\"if u is small\"$compares}}]").head
    val c = ",\"compares\":{\"quantity\":\"speed\",\"relation\":\"R\",\"than\":\"speed_of_light\"}"
    assert(read(c.replace("R", "far_below")).contains("when far_below(speed, speed_of_light, \"if u is small\")"))
    for none <- Vector("", c.replace("R", "none")) do
      assert(read(none).contains("when holds(\"the speed is low [if u is small]\")"), read(none))
  }

  test("a law's end is asked of the sentences that may say it; one size is one quantity") {
    val p = Passage("n", "If the mass is constant, F = m a.\nIt breaks down near the speed of light.")
    val asked = scala.collection.mutable.Buffer.empty[String]
    val b = run(Llm.fake[Llm, Pure, Book] { text =>
      asked += text
      if text.contains("The law `force") && text.contains("Sentences of the same") then
        "{\"line\":1,\"quantity\":\"velocity\",\"relation\":\"far_below\",\"than\":\"speed_of_light\"}"
      else "[{\"quote\":\"F = m a\",\"kind\":\"formula\",\"sentence\":\"force = mass * acceleration\",\"values\":[" +
        "{\"name\":\"force\",\"unit\":\"N\"},{\"name\":\"mass\",\"unit\":\"kg\"},{\"name\":\"acceleration\"," +
        "\"unit\":\"m/s^2\"}],\"only_if\":{\"condition\":\"the mass does not change\",\"words\":" +
        "\"If the mass is constant\"}}]" }(Reader.by[Llm + Read, Llm, Book](Compile.book[Llm + Read](Vector(p),
          Constants.si, mends = 0))))
    assertEquals(b.rules.solvers.values.map(d => Compare.split(d.when)).map((c, o) => (c.size, o.size)).toVector,
      Vector((1, 1)), b.refused.toString)
    assertEquals(asked.size, 2)
    // `speed` beside `velocity` in one law is it
    val two = Reader.sentences("[{\"quote\":\"p\",\"kind\":\"formula\",\"sentence\":\"momentum = mass * velocity / " +
      "sqrt(1 - speed^2 / speed_of_light^2)\",\"values\":[" + Vector("momentum" -> "kg*m/s", "mass" -> "kg",
        "velocity" -> "m/s", "speed" -> "m/s", "speed_of_light" -> "m/s").map((n, u) =>
        s"{\"name\":\"$n\",\"unit\":\"$u\"}").mkString(",") + "]}]").head
    assert(two.contains("velocity^2 / speed_of_light^2") && !two.contains("speed:"), two)
    // the names of two books meet by it, with no model asked
    val r = rules(":- solver(k(energy:\"J\", mass:\"kg\", speed:\"m/s\"), formula(\"energy = mass * speed^2 / 2\"))." +
      ":- solver(p(momentum:\"kg*m/s\", mass:\"kg\", velocity:\"m/s\"), formula(\"momentum = mass * velocity\")).")
    assertEquals(Joined.sizes(r).map(s => (s.a, s.b)), Vector(("velocity", "speed")))
  }

  test("a mass that is the very rest mass is not taken for the relativistic one") {
    val r = rules(":- solver(g(relativistic_mass:\"kg\", rest_mass:\"kg\", gain:\"1\"), " +
      "formula(\"relativistic_mass = rest_mass * gain\")). :- solver(f(force:\"N\", mass:\"kg\", " +
      "acceleration:\"m/s^2\"), formula(\"force = mass * acceleration\")).")
    val joined = run(Llm.fake[Llm, Pure, Rules] { text =>
      if text.contains("The quantity `mass`") then
        "{\"why\":\"\",\"same\":[],\"if\":[\"rest_mass\",\"relativistic_mass\"]}"
      else if text.contains("The quantity `rest_mass`") then "{\"why\":\"\",\"same\":[\"mass\"],\"if\":[]}"
      else "{\"why\":\"\",\"same\":[],\"if\":[]}" }(Exam.join[Llm](r, _ => ())))
    assertEquals(joined.same.map(s => Set(s.a, s.b)).toSet, Set(Set("mass", "rest_mass")))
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

  test("a name the book does not have is refused, not denied") {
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
    val p = Program(r)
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
    assert(find.goal(Json.fromText("{\"target\":\"height\",\"known\":[]}")).left.exists(_.contains("no law speaks")))
  }

  test("the laws' answer with its reasons; and in the language of the question, if the number is kept") {
    val p = Program(Joined.ready(rules("""
      :- solver(work(work:"J", force:"N", way:"m"), formula("work = force * way"))
        when holds("the force is constant [If the force is constant]") @ stated("work is force by way", "A").
      :- solver(motion(energy:"J", mass:"kg", speed:"m/s"),
        formula("energy = 1/2 * mass * speed^2")) @ proved("energy is half of mass by speed squared", "B").
      :- same(work, energy) @ said("work is energy").""")))
    val reading = "{\"known\":[{\"name\":\"force\",\"value\":\"100 N\"},{\"name\":\"way\",\"value\":\"4 m\"}," +
      "{\"name\":\"mass\",\"value\":\"50 kg\"}],\"target\":\"speed\"}"
    def talk[A](words: String)(p: A ! Llm): A = run(Llm.fake[Llm, Pure, A](t =>
      if t.startsWith("Read the question") then reading else if t.contains("Its answer was computed") then words
      else "{\"why\":\"so\",\"answer\":\"yes\"}")(p))
    val told = talk("")(Functions.byLaws[Llm](p, "Как быстро едут сани в 50 кг?")).get
    assertEquals(told.sentence, "The speed is 4 m/s.")
    assertEquals(told.why(), """Steps:
      |- work = 400 J by work
      |- energy is taken to be work
      |- speed = 4 m/s by motion
      |
      |Taken to be so:
      |- the force is constant [If the force is constant]
      |- work is energy
      |
      |The book:
      |- “work is force by way” (A)
      |- “energy is half of mass by speed squared” (B)""".stripMargin)
    assert(told.why(Told.titles("Как быстро?")).startsWith("Шаги:\n- work = 400 J by work"))
    def words(s: String) = talk(s)(Told.inWords[Llm](told, "Как быстро едут сани в 50 кг?"))
    assertEquals(words("Сани едут 4 м/с."), Some("Сани едут 4 м/с."))
    assertEquals(words("Сани в 50 кг едут 4 м/с."), Some("Сани в 50 кг едут 4 м/с."))
    assertEquals(words("Сани едут 14,4 км/ч."), None)
    assertEquals(words("Сани едут 4 м/с, это 14.4 км/ч."), None)
  }

  test("every unit a model may choose is one the program knows") {
    assertEquals(Reader.offered.filter(okay.calc.Units.parse(_).isEmpty), Vector.empty)
    val law = Reader.sentences("[{\"quote\":\"f = 1 / T\",\"kind\":\"formula\",\"sentence\":" +
      "\"frequency = 1 / period\",\"values\":[{\"name\":\"frequency\",\"unit\":\"1/s\"}," +
      "{\"name\":\"period\",\"unit\":\"s\"}]}]").head
    assert(law.contains("frequency:\"s^-1\""), law)
    val gas = Reader.sentences("[{\"quote\":\"1/R = 1/r\",\"kind\":\"formula\",\"sentence\":" +
      "\"1 / total_resistance = 1 / resistance\",\"values\":[{\"name\":\"total_resistance\",\"unit\":\"ohm\"}," +
      "{\"name\":\"resistance\",\"unit\":\"ohm\"}]}]").head
    assert(gas.startsWith(":- solver(total_resistance("), gas)
    assert(Reader.sentences("[{\"quote\":\"R = 1.1 per metre\",\"kind\":\"fact\",\"sentence\":" +
      "\"r_constant = 1.1[1/m]\",\"values\":[]}]").head.contains("1.1[m^-1]"))
  }

  test("a constant is not called a constant twice") {
    val law = Reader.sentences("[{\"quote\":\"E = h c / l\",\"kind\":\"formula\",\"sentence\":\"energy = " +
      "planck_constant_constant * speed_of_light_constant / wavelength\",\"values\":[{\"name\":\"energy\",\"unit\":" +
      "\"J\"},{\"name\":\"planck_constant_constant\",\"unit\":\"J*s\"},{\"name\":\"speed_of_light_constant\"," +
      "\"unit\":\"m/s\"},{\"name\":\"wavelength\",\"unit\":\"m\"}]}]").head
    assert(law.contains("planck_constant:\"J*s\", speed_of_light:\"m/s\"") && !law.contains("t_constant"), law)
  }

  test("a number is written for a person: six digits, a power of ten") {
    def of(s: String) = Functions.written(Parse.term(s).toOption.collect { case Term.Num(q) => q }.get)
    assertEquals(of("4[m/s]"), "4 m/s")
    assertEquals(of("299792458[m/s]"), "299792458 m/s")
    assertEquals(of("0.000000000000000000375490053645[J]"), "3.7549*10^-19 J")
    assertEquals(of("44937758936840880[J]"), "4.49378*10^16 J")
    assertEquals(of("-1234567.891234[J]"), "-1234570 J")
    assertEquals(Functions.step("x = 100000000000/3000000001[m] by y"), "x = 33.3333[m] by y")
    assertEquals(Functions.step("velocity < 1 / 10 * c: 4[m/s] < 1 / 10 * 299792458[m/s]"),
      "velocity < 1 / 10 * c: 4[m/s] < 1 / 10 * 299792458[m/s]")
  }

  test("what the question tells and no step used is said before the steps") {
    val r = Rules.parse(""":- solver(work(work:"J", force:"N", way:"m"), formula("work = force * way"))
      @ proved("Work is force by way").
      :- solver(fall(energy:"J", mass:"kg", speed:"m/s"), formula("energy = mass * speed^2 / 2"))
      @ proved("half of it").""").fold(w => fail(w), identity)
    def why(more: String) = run(Llm.fake[Llm, Pure, Option[Told]](_ =>
      "{\"known\":[{\"name\":\"force\",\"value\":\"5 N\"}," +
      s"{\"name\":\"way\",\"value\":\"2 m\"}$more],\"target\":\"work\"}")(
      Functions.byLaws[Llm](Program(r), "?"))).get.why()
    assert(why("").startsWith("Steps:"), why(""))
    val told = why(",{\"name\":\"mass\",\"value\":\"3 kg\"}")
    assert(told.startsWith("Told in the question and not used: mass\n\nSteps:"), told)
  }

  test("of two ways the one that uses more of what is told is the answer, and the other is said aside") {
    val r = Rules.parse(""":- solver(box(energy:"J", width:"m", push:"N"), formula("energy = width * push"))
      @ proved("with no end").
      :- solver(well(energy:"J", width:"m", push:"N", share:"1"), formula("energy = width * push * share"))
      @ proved("with an end").""").fold(w => fail(w), identity)
    def told(more: String) = run(Llm.fake[Llm, Pure, Option[Told]](_ =>
      "{\"known\":[{\"name\":\"width\",\"value\":\"2 m\"},{\"name\":\"push\",\"value\":\"5 N\"}" + more +
        "],\"target\":\"energy\"}")(Functions.byLaws[Llm](Program(r), "?"))).get
    val t = told(",{\"name\":\"share\",\"value\":\"0.5\"}")
    assertEquals((t.values, t.idle, t.unused), (Vector("5 J"), Vector("10 J"), Vector.empty))
    assert(t.why().startsWith("Not taken, for it uses less of what the question tells: 10 J\n\nSteps:"), t.why())
    assertEquals((told("").values, told("").idle), (Vector("10 J"), Vector.empty))
  }

  test("a value told in the measure of another: what does not depend on the other is the answer") {
    val r = Rules.parse(""":- solver(left(left:"1", initial_left:"1", decay_constant:"s^-1", time:"s"),
      formula("left = initial_left * exp(-decay_constant * time)")) @ proved("it decays").
      :- solver(rate(rate:"s^-1", left:"1", decay_constant:"s^-1"), formula("rate = left * decay_constant"))
      @ proved("the rate").
      :- solver(half(decay_constant:"s^-1", half_life:"s"), formula("decay_constant * half_life = 0.693"))
      @ proved("the half life").""").fold(w => fail(w), identity)
    def told(target: String, more: String = "") = run(Llm.fake[Llm, Pure, Option[Told]](_ =>
      "{\"known\":[{\"name\":\"initial_left\",\"value\":\"8000\"},{\"name\":\"time\",\"value\":\"3 half lives\"}" +
        more + s"],\"target\":\"$target\"}")(Functions.byLaws[Llm](Program(r), "3 half lives of 8000"))).get
    assertEquals(told("left").values, Vector("1000.44"))
    assert(told("left").why().contains("half life may be any: the answer is the same") ||
      told("left").why().contains("half_life may be any: the answer is the same"), told("left").why())
    assertEquals(told("rate").values, Vector.empty)
    assert(told("rate").open.contains("half_life is not told"), told("rate").open.toString)
    assertEquals(told("left", ",{\"name\":\"half_life\",\"value\":\"10 s\"}").values, Vector("1000.44"))
    assertEquals(Exam.counted("three half-lives", Vector("time", "half_life")).map(_._2), Some("half_life"))
    assertEquals(Exam.counted("3 apples", Vector("time", "half_life")), None)
  }

  test("a condition of one question is asked once, however often the program is") {
    val r = Joined.ready(Rules.parse(""":- solver(a(decay_constant:"s^-1", half_life:"s"),
      formula("decay_constant * half_life = 0.5")) @ stated("A").
      :- solver(b(share:"1", decay_constant:"s^-1", time:"s"), formula("share = decay_constant * time"))
      @ stated("B").""")
      .fold(w => fail(w), identity))
    var asked = Vector.empty[String]
    val t = run(Llm.fake[Llm, Pure, Option[Told]] { q =>
      if q.startsWith("Read the question") then
        "{\"known\":[{\"name\":\"time\",\"value\":\"4 half lives\"}],\"target\":\"share\"}"
      else { asked :+= q; "{\"why\":\"\",\"answer\":\"yes\"}" } }(
      Functions.byLaws[Llm](Program(r), "What share after 4 half lives?"))).get
    assertEquals(t.values, Vector("2"))
    assert(asked.nonEmpty)
    assertEquals(asked.distinct, asked)
  }

  test("so many of a quantity, told under its own name, are the one other thing so measured") {
    val s = okay.calc.Quantity.parse("1 s").get.dim
    def read(names: Vector[(String, okay.calc.Dim)], target: String) = run(Llm.fake[Llm, Pure, Exam.Reading](_ =>
      s"{\"known\":[{\"name\":\"half_life\",\"value\":\"5 half lives\"}],\"target\":\"$target\"}")(
      Exam.read[Llm](names.map(_._1), "How many after five half lives?", Exam.fitting(names))))
    val names = Vector("half_life" -> s, "time" -> s, "number" -> okay.calc.Dim.none)
    val r = read(names, "number")
    assertEquals((r.counts.map((n, c) => n -> c._2), r.unread), (Map("time" -> "half_life"), Vector.empty))
    // the time is asked for, or there are two it may be: it stays unread
    assertEquals(read(names, "time").counts.size, 0)
    assertEquals(read(names :+ ("age" -> s), "number").unread, Vector("half_life is '5 half lives'"))
  }

  test("where a book says when two names are one quantity, nothing looser is asked") {
    def same(more: String) = Joined.ready(Rules.parse(s""":- solver(force(force:"N", mass:"kg", acceleration:"m/s^2"),
      formula("force = mass * acceleration")) @ proved("Newton").
      :- solver(weight(weight:"N", mass:"kg", acceleration_due_to_gravity:"m/s^2"),
      formula("weight = mass * acceleration_due_to_gravity")) @ proved("weight").
      :- same(acceleration, acceleration_due_to_gravity)
      when holds("the number for acceleration is that for acceleration_due_to_gravity"). $more""")
      .fold(w => fail(w), identity)).same.filter(s => s.a == "acceleration" || s.b == "acceleration")
      .flatMap(_.when).map(_.toString)
    assert(same("").exists(_.contains("the only acceleration here")), same("").toString)
    assertEquals(same(":- same(acceleration, acceleration_due_to_gravity) when holds(\"it falls freely\")."),
      Vector("holds(\"it falls freely\")"))
  }

  test("a law of a row that goes on is the law of two, and of three") {
    val r = Joined.ready(Rules.parse(""":- solver(total(total_resistance:"ohm", first_resistance:"ohm",
      second_resistance:"ohm", nth_resistance:"ohm"),
      formula("1 / total_resistance = 1 / first_resistance + 1 / second_resistance + 1 / nth_resistance"))
      @ proved("in parallel").
      :- solver(ohm(voltage:"V", current:"A", total_resistance:"ohm"), formula("voltage = current * total_resistance"))
      @ proved("Ohm").""").fold(w => fail(w), identity))
    assertEquals(Joined.ready(r), r)
    def told(more: String) = run(Llm.fake[Llm, Pure, Option[Told]](_ =>
      "{\"known\":[{\"name\":\"first_resistance\",\"value\":\"4 ohm\"},{\"name\":\"second_resistance\"," +
        "\"value\":\"12 ohm\"}" + more + "],\"target\":\"total_resistance\"}")(
      Functions.byLaws[Llm](Program(r), "4 12 6"))).get
    assertEquals(told("").values.map(_.takeWhile(_ != ' ')), Vector("3"))
    val three = told(",{\"name\":\"third_resistance\",\"value\":\"6 ohm\"}")
    assertEquals((three.values.map(_.takeWhile(_ != ' ')), three.idle.map(_.takeWhile(_ != ' '))),
      (Vector("2"), Vector("3")))
  }

  test("a zero the question has no number for stands only on words of the question") {
    val none = "there is no velocity: something is at rest, begins from rest, stops, or gets none"
    def read(question: String, words: String, which: String = none) =
      val replies = Iterator("{\"known\":[{\"name\":\"velocity\",\"value\":\"0 m/s\"}],\"target\":\"power\"}",
        s"{\"words\":\"$words\",\"which\":\"$which\"}")
      run(Llm.fake[Llm, Pure, Exam.Reading](_ => replies.next())(
        Exam.read[Llm](Vector("power", "velocity"), question))).known.keySet
    assertEquals(read("A winch lifts a load at a steady speed.", "at a steady speed",
      "the velocity stays the same, and how great it is is not told"), Set.empty[String])
    assertEquals(read("A winch lifts a load at a steady speed.", "the load is at rest"), Set.empty[String])
    assertEquals(read("A load, at rest first, is lifted.", "At rest"), Set("velocity"))
    // it was 7 m/s before: that it is 0 then is not asked
    val up = run(Llm.fake[Llm, Pure, Exam.Reading](_ => "{\"known\":[{\"name\":\"initial_velocity\",\"value\":" +
      "\"7 m/s\"},{\"name\":\"velocity\",\"value\":\"0 m/s\"}],\"target\":\"height\"}")(
      Exam.read[Llm](Vector("height", "velocity", "initial_velocity"), "Thrown up at 7 m/s, how high does it go?")))
    assertEquals(up.known.keySet, Set("velocity", "initial_velocity"))
    assertEquals(read("A load moves at 0 m/s.", "none"), Set("velocity"))
  }

  test("what is thrown up has no velocity where it is highest, if it is that height the question asks for") {
    val top = "the greatest one: it goes up by itself as far as it gets"
    def read(words: String, which: String, target: String = "height") =
      val replies = Iterator(s"{\"known\":[{\"name\":\"initial_velocity\",\"value\":\"9 m/s\"}]," +
        s"\"target\":\"$target\"}",
        s"{\"words\":\"$words\",\"which\":\"$which\"}")
      val r = run(Llm.fake[Llm, Pure, Exam.Reading](_ => replies.next())(Exam.read[Llm](
        Vector("height", "velocity", "initial_velocity", "mass"), "Thrown up at 9 m/s, how high does it go?")))
      (r.known.get("velocity").map(Functions.shown), replies.hasNext)
    assertEquals(read("how high does it go", top), (Some("0 m/s"), false))
    assertEquals(read("how high is it at last", top), (None, false))
    assertEquals(read("how high", "the height it is at after some time, or at some speed"), (None, false))
    // not asked where it says nothing
    assertEquals(read("how high", top, target = "mass"), (None, true))
  }

  test("a quantity that is 0 may be another one as any other may, and that is said where it is asked") {
    def asked(zeros: Set[String]) =
      var text = ""
      run(Llm.fake[Llm, Pure, World.Reply] { t => text = t; "{\"why\":\"\",\"answer\":\"yes\"}" }(
        Reader.holds[Llm]("No heat.", zeros)((Joined.holds(Joined.one("heat", "energy")), Vector.empty))))
      text
    assert(asked(Set("heat", "work")).contains("tells that the heat is 0."))
    assert(!asked(Set("heat", "work")).contains("the work is 0"))
    assert(!asked(Set.empty).contains("is 0"))
  }

  test("nothing found: the asked one is chosen again among those near it, and only then") {
    val r = Joined.ready(Rules.parse(""":- solver(a(energy_of_wave:"J", force:"N", way:"m"),
      formula("energy_of_wave = force * way")) @ proved("A").
      :- solver(b(energy_of_body:"J", mass:"kg", speed:"m/s"), formula("energy_of_body = 1/2 * mass * speed^2"))
      @ proved("B").""").fold(w => fail(w), identity))
    def told(target: String, which: String) =
      var asked = Vector.empty[String]
      val t = run(Llm.fake[Llm, Pure, Option[Told]] { q =>
        asked :+= q
        if q.startsWith("Read the question") then "{\"known\":[{\"name\":\"mass\",\"value\":\"2 kg\"}," +
          s"{\"name\":\"speed\",\"value\":\"3 m/s\"}],\"target\":\"$target\"}"
        else if q.contains("Which of these") then s"{\"which\":\"$which\"}"
        else "{\"why\":\"\",\"answer\":\"yes\"}" }(Functions.byLaws[Llm](Program(r), "2 kg, 3 m/s: what energy?"))).get
      (t.values, asked.find(_.contains("Which of these")))
    val (right, text) = told("energy_of_wave", "energy of body")
    assertEquals(right, Vector("9 J"))
    assert(text.get.contains("- energy of body (goes with: mass, speed)"), text.get)
    assertEquals(told("energy_of_wave", "none of them")._1, Vector.empty[String])
    assertEquals(told("energy_of_body", "energy of wave"), (Vector("9 J"), None))
  }

  test("nothing found: what is told is chosen again too, among those near it that the asked one's laws speak of") {
    val r = Joined.ready(Rules.parse(""":- solver(a(energy_of_level:"J", level_number:"1", width:"m"),
      formula("energy_of_level = level_number * width * 1[N]")) @ proved("A").
      :- solver(b(radius:"m", orbit_number:"1", step:"m"), formula("radius = orbit_number * step")) @ proved("B").""")
      .fold(w => fail(w), identity))
    def told(which: String) =
      var asked = Vector.empty[String]
      val t = run(Llm.fake[Llm, Pure, Option[Told]] { q =>
        asked :+= q
        if q.startsWith("Read the question") then "{\"known\":[{\"name\":\"orbit_number\",\"value\":\"3\"}," +
          "{\"name\":\"width\",\"value\":\"2 m\"}],\"target\":\"energy_of_level\"}"
        else if q.contains("Which of these") then s"{\"which\":\"$which\"}"
        else "{\"why\":\"\",\"answer\":\"yes\"}" }(Functions.byLaws[Llm](Program(r), "Level 3, 2 m wide: energy?"))).get
      (t.values, asked.filter(_.contains("Which of these")))
    val (values, texts) = told("level number")
    assertEquals(values, Vector("6 J"))
    assertEquals(texts.size, 1)
    assert(texts.head.contains("tell to be 3?") && texts.head.contains("- level number (goes with: "), texts.head)
    assertEquals(told("none of them")._1, Vector.empty[String])
  }

  test("a change with a minus is said as the loss it is") {
    def told(name: String, v: String) = Told(Exam.Reading(name, Map.empty), Answers(Vector(Answer(
      Map("Value" -> Parse.term(v).fold(w => fail(w), identity)), Vector.empty, Vector.empty)), Vector.empty))
    assertEquals(told("change_in_energy", "-750[J]").sentence,
      "The change in energy is -750 J, that is 750 J less than at the beginning.")
    assertEquals(told("change_in_energy", "750[J]").sentence, "The change in energy is 750 J.")
    assertEquals(told("force", "-7[N]").sentence,
      "The force is -7 N, that is 7 N against the direction counted as positive.")
    assertEquals(told("work", "-7[J]").sentence, "The work is -7 J.")
  }

  test("a model runs the program: its call is answered, and it goes on") {
    val call = "<tool_call>\n{\"name\": \"speed\", \"arguments\": " +
      "{\"way\": \"36 km\", \"time\": \"2 h\"}}\n</tool_call>"
    val Spoken(said, log, own) = run(Llm.fake[Llm, Pure, Spoken](t =>
      if t.startsWith("v = ") then s"It is ${t.drop(4)}." else call)(
      Functions.converse[Llm](Program(rules(whales)), "How fast?")))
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

  test("LAW: what a model is trained on is right by the program: each goal is found, its words keep its numbers") {
    val r = Joined.ready(rules("""
      :- solver(work(work:"J", force:"N", way:"m"), formula("work = force * way")) @ stated("Work is force by way", "A").
      :- solver(motion(energy:"J", mass:"kg", speed:"m/s"), formula("energy = 1/2 * mass * speed^2"))
        @ proved("Energy is half of mass by speed squared", "B").
      :- same(work, energy) @ said("work is energy")."""))
    val goals = Practice.goals(r, 20, 1)
    assert(goals.size >= 6, goals.toString)
    goals.foreach(g => assert(Solve.alone(r.copy(effects = Map.empty, solvers = r.solvers.map((k, d) =>
      k -> d.copy(when = None))), g.goal).ways.nonEmpty, g.toString))
    val names = r.joined.quantities.map(_._1).distinct
    def words(extra: String) = run(Llm.fake[Llm, Pure, Vector[Pair]](t =>
      "- [a-z ]+: (\\S+ \\S+)".r.findAllMatchIn(t).map(_.group(1)).mkString("It has ", " and ", s".$extra How much?"))(
      Practice.pairs[Llm](r, 20, 1, _ => ())))
    val made = words("")
    assertEquals(made.size, goals.size + 2)
    assertEquals(made.head.answer, goals.head.json)
    assert(made.head.prompt.startsWith("Read the question") && made.head.prompt.contains(names.mkString(", ")))
    assertEquals(made.last, Pair("Write these words of a book in its Prolog:\nWork is force by way",
      "work = force * way"))
    // the reading written is the reading read
    assertEquals(run(Llm.fake[Llm, Pure, Exam.Reading](_ => goals.head.json)(Exam.read[Llm](names, "?"))), goals.head)
    assertEquals(words(" In 7 days.").size, 2)
  }

  test("a value is read as the question's language writes it; one that cannot be read is said, not lost") {
    for (a, b) <- Vector("1000 Вт" -> "1000 W", "9,8 м/с²" -> "9.8 m/s^2",
        "36 км/ч" -> "10 m/s", "200 Н/м" -> "200 N/m",
        "3 кг·м²" -> "3 kg*m^2", "10 кН" -> "10000 N", "50 J" -> "50 J", "40 kg·s⁻²" -> "40 kg*s^-2",
        "3*10^8 m/s" -> "300000000 m/s", "2.5·10⁻³ kg" -> "0.0025 kg", "1.5e3 J" -> "1500 J",
        "0.5c" -> "149896229 m/s", "5 C" -> "5 C",
        "12 секунд" -> "12 s", "5 joules" -> "5 J", "20 с⁻¹" -> "20 s^-1", "12 Гц" -> "12 Hz",
        "960 counts per second" -> "960 s^-1",
        "0.001 per second" -> "0.001 s^-1", "5 metres per second" -> "5 m/s", "20 J per kg" -> "20 J/kg",
        "20 ohms" -> "20 ohm", "12 volts" -> "12 V", "3 amperes" -> "3 A", "50 kelvin" -> "50 K", "2 moles" -> "2 mol",
        "5 вольт" -> "5 V", "10 ом" -> "10 ohm", "300 кельвинов" -> "300 K") do
      assertEquals(Exam.value(a), okay.calc.Quantity.parse(b), a)
    val reading = "{\"known\":[{\"name\":\"mass\",\"value\":\"5 пудов\"},{\"name\":\"way\",\"value\":\"4 м\"}]," +
      "\"target\":\"work\"}"
    val r = run(Llm.fake[Llm, Pure, Exam.Reading](_ => reading)(Exam.read[Llm](Vector("mass", "way", "work"), "?")))
    assertEquals((r.known.keySet, r.unread), (Set("way"), Vector("mass is '5 пудов'")))
    assertEquals(Exam.value("10^3 m"), okay.calc.Quantity.parse("1000 m"))
    // nothing is nothing in any unit, and a remark is no value
    assertEquals(Exam.value("0 m/s (starts from rest)"), okay.calc.Quantity.parse("0 m/s"))
    val metre = okay.calc.Quantity.parse("1 m").get.dim
    assertEquals(Exam.fitting(Vector("way" -> metre))("way", Exam.value("0 (at rest)").get).map(_.dim), Some(metre))
    // a unit the name cannot have: the value is not taken for that name
    val speed = okay.calc.Quantity.parse("1 m/s").get.dim
    val s = run(Llm.fake[Llm, Pure, Exam.Reading](_ => reading)(Exam.read[Llm](Vector("mass", "way", "work"), "?",
      Exam.fitting(Vector("way" -> speed)))))
    assertEquals((s.known.keySet, s.unread), (Set.empty[String], Vector("mass is '5 пудов'", "way is '4 м'")))
  }

  test("two values of one name are of two things: none of them is taken for the one a law speaks of") {
    def read(one: String, other: String) = run(Llm.fake[Llm, Pure, Exam.Reading](_ =>
      s"{\"known\":[{\"name\":\"mass\",\"value\":\"$one\"},{\"name\":\"way\",\"value\":\"5 m\"}," +
        s"{\"name\":\"mass\",\"value\":\"$other\"}],\"target\":\"force\"}")(
      Exam.read[Llm](Vector("mass", "way", "force"), "?")))
    val two = read("1000 kg", "2000 kg")
    assertEquals((two.known.keySet, two.several), (Set("way"), Vector("mass is 1000 kg and 2000 kg")))
    val same = read("1000 g", "1 kg")
    assertEquals((same.known.keySet, same.several), (Set("way", "mass"), Vector.empty))
  }

  test("one number told once is not the first and the last value at once: which it is, is a choice") {
    val names = Vector("mass", "velocity", "initial_velocity", "change_in_kinetic_energy")
    val both = "{\"known\":[{\"name\":\"velocity\",\"value\":\"6 m/s\"},{\"name\":\"initial_velocity\",\"value\":" +
      "\"6 m/s\"}],\"target\":\"change_in_kinetic_energy\"}"
    var asked = 0
    def read(question: String, which: String) = run(Llm.fake[Llm, Pure, Exam.Reading](t =>
      if t.toString.contains("Which velocity is that") then { asked += 1; s"{\"which\":\"$which\"}" } else both)(
      Exam.read[Llm](names, question))).known.map((n, q) => n -> Functions.shown(q))
    val rolls = "A cart rolls at 6 m/s until it stops. How much kinetic energy does it lose?"
    assertEquals(read(rolls, "the first, and the last velocity is 0: it stops"),
      Map("initial_velocity" -> "6 m/s", "velocity" -> "0 m/s"))
    assertEquals(read(rolls, "the first, and the last velocity is not told"), Map("initial_velocity" -> "6 m/s"))
    // what cannot be read changes nothing, and what is told twice is not asked about
    assertEquals(read(rolls, "?").size, 2)
    assertEquals(asked, 3)
    assertEquals(read("It has 6 m/s at first and 6 m/s at the end.", "?").size, 2)
    assertEquals(asked, 3)
  }

  test("what is asked for and is in no law is not taken for another of its kind") {
    val gas = "A gas gets no heat and does 60 J of work. What is the change in its internal energy?"
    assertEquals(Exam.instead("change_in_total_energy", gas), Some("internal energy"))
    // its own word is there, or it has none, or nothing stands before the kind
    assertEquals(Exam.instead("change_in_kinetic_energy", "Kinetic, not internal energy?"), None)
    assertEquals(Exam.instead("power", "What is the runner's mean power?"), None)
    assertEquals(Exam.instead("total_energy", "How much energy is that?"), None)
    assertEquals(Exam.instead("probability_of_passing", "What is the probability that it goes through?"), None)
    var asked = 0
    def target(question: String, which: String) = run(Llm.fake[Llm, Pure, Exam.Reading](t =>
      if t.toString.contains("Is that the same quantity") then { asked += 1; s"{\"why\":\"\",\"which\":\"$which\"}" }
      else "{\"known\":[{\"name\":\"work\",\"value\":\"60 J\"}],\"target\":\"change_in_total_energy\"}")(
      Exam.read[Llm](Vector("work", "change_in_total_energy"), question))).target
    assertEquals(target(gas, "another"), "none")
    assertEquals(target(gas, "the same"), "change_in_total_energy")
    // what cannot be read changes nothing
    assertEquals((target(gas, "?"), asked), ("change_in_total_energy", 3))
    assertEquals((target("60 J of work is done. What is the change in total energy?", "another"), asked),
      ("change_in_total_energy", 3))
  }

  test("the first of one state is it; where two are spoken of they stay two") {
    val names = Set("pressure", "volume", "first_pressure", "first_volume", "second_volume", "first_mass")
    val q = okay.calc.Quantity.parse("5").get
    def alone(target: String, known: String*) =
      val r = Exam.alone(Exam.Reading(target, known.map(_ -> q).toMap), names)
      (r.target, r.known.keySet)
    assertEquals(alone("first_volume", "first_pressure"), ("volume", Set("pressure")))
    assertEquals(alone("second_volume", "first_volume"), ("second_volume", Set("first_volume")))
    assertEquals(alone("volume", "first_volume", "first_pressure"), ("volume", Set("first_volume", "first_pressure")))
    assertEquals(alone("pressure", "initial_velocity", "first_volume")._2, Set("initial_velocity", "first_volume"))
    assertEquals(alone("none", "first_mass"), ("none", Set("first_mass")))
  }

  test("a number the question tells and the reading leaves out is asked for, once") {
    val first = "{\"known\":[{\"name\":\"spring_constant\",\"value\":\"200 N/m\"}],\"target\":\"power\"}"
    val whole = first.replace("}],", "},{\"name\":\"way\",\"value\":\"0.1 m\"}],")
    var asked = Vector.empty[String]
    def read(question: String, second: String) = { asked = Vector.empty; run(Llm.fake[Llm, Pure, Exam.Reading](t =>
      val s = t.toString
      asked = asked :+ s
      if s.contains("It leaves out") then second else first)(
      Exam.read[Llm](Vector("spring_constant", "way", "power"), question))).known.keySet }
    val spring = "A spring of 200 N/m is compressed by 0.1 m. What power is that?"
    assertEquals(read(spring, whole), Set("spring_constant", "way"))
    assert(asked.size == 2 && asked(1).contains("the number 0.1."), asked.toString)
    // a second reading that loses what was right is not taken; nothing left out, nothing asked again
    assertEquals(read(spring, whole.replace("200 N/m", "3 N/m")), Set("spring_constant"))
    assertEquals((read("A spring of 200 N/m?", whole), asked.size), (Set("spring_constant"), 1))
    assertEquals(Exam.left("A mass of 9.11*10^-31 kg", okay.effects.json.Json.fromText(
      "{\"known\":[{\"name\":\"mass\",\"value\":\"9.11e-31 kg\"}]}")), Vector.empty)
  }
