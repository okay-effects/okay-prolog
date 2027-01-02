package okay.prolog

import okay.scala3.*
import okay.scala3.std.State
import scala.util.Random

class SolveSuite extends munit.FunSuite:
  private def rules(s: String): Rules = Rules.parse(s).fold(w => fail(w), identity)
  private def goal(s: String): Term = Parse.term(s).fold(w => fail(w), identity)
  private def ask(r: Rules, g: String): Answers = Solve.alone(r, goal(g))
  private def values(a: Answers, v: String): Vector[String] = a.ways.map(_.values(v).toString)

  private val family = """
    parent(ann, bob). parent(bob, carl). parent(carl, dan).
    older(X, Y) :- parent(X, Y).
    older(X, Z) :- parent(X, Y), older(Y, Z).
  """

  test("Prolog as it was: search, lists, arithmetic, once, if") {
    val r = rules(family + """
      member(X, [X | _]). member(X, [_ | R]) :- member(X, R).
      size([], 0). size([_ | R], N) :- size(R, M), N is M + 1.
      sign(X, S) :- (X < 0 -> S = minus ; S = plus).
    """)
    assertEquals(values(ask(r, "older(ann, X)"), "X"), Vector("bob", "carl", "dan"))
    assertEquals(values(ask(r, "size([a, b, c], N)"), "N"), Vector("3"))
    assertEquals(values(ask(r, "once(member(X, [a, b]))"), "X"), Vector("a"))
    assertEquals(values(ask(r, "findall(X, member(X, [a, b]), L)"), "L"), Vector("[a, b]"))
    assertEquals(values(ask(r, "sign(-3, S)"), "S"), Vector("minus"))
    assertEquals(ask(r, "not older(dan, ann)").verdict, Verdict.Proved)
  }

  test("a program printed reads back the same") {
    val text = """
      :- effect(llm/2, said).
      :- meaning(bank#1, "0110").
      :- solver(speed(v:"m/s", d:"m", t:"s"), formula("v = d / t")) @ stated("the speed is \"d\" by t").
      p(X, "a b", 36[km/h], -2, [1, Y | Z]) :- q(X), (not r(Y) ; s(Z), X \= Y -> true ; fail), Z is 1 - (2 - 3) * 4.
      memo:llm(Q, A) :- recall(said(Q, A)).
      older('Ann B', b) @ proved("Ann is older than b").
    """
    val r = rules(text)
    assertEquals(rules(r.text), r)
  }

  test("NO is said only when everything was looked at") {
    assertEquals(ask(rules(family), "older(dan, X)").verdict, Verdict.No)
    assertEquals(ask(rules(family), "taller(ann, X)").verdict, Verdict.Unknown)
    val r = rules("free(X) :- not banned(X). banned(X) :- asked(X). :- effect(asked/1, exact). loop :- loop.")
    val a = ask(r, "free(ann)")
    assertEquals((a.verdict, a.open), (Verdict.Unknown, Vector("nobody was there to answer asked(ann)")))
    assertEquals(ask(r, "not loop").verdict, Verdict.Unknown)
    assertEquals(ask(r, "(loop -> true ; true)").verdict, Verdict.Unknown)
  }

  test("a list of all is proved only when everything was looked at") {
    val r = rules("p(a). p(X) :- asked(X). q(a). :- effect(asked/1, exact).")
    assertEquals(ask(r, "findall(X, q(X), L)").verdict, Verdict.Proved)
    val a = ask(r, "findall(X, p(X), L)")
    assertEquals((a.verdict, values(a, "L")), (Verdict.Assuming, Vector("[a]")))
    assertEquals(a.ways.flatMap(_.because.map(_.kind)), Vector("whole"))
    assert(a.ways.head.because.head.what.contains("nobody was there to answer asked"), a)
    // what rests on it is no proof either, and its failing is no No
    assertEquals(ask(r, "sure(findall(X, p(X), L))").verdict, Verdict.Unknown)
    assertEquals(ask(r, "not findall(X, p(X), [a])").verdict, Verdict.Unknown)
    assertEquals(ask(r, "findall(X, p(X), [])").verdict, Verdict.Unknown)
  }

  private val drive = ":- solver(speed(v:\"m/s\", way:\"m\", time:\"s\"), formula(\"v = way / time\")).\n"
  test("a solver answers whichever value is left, with units") {
    val r = rules(drive)
    assertEquals(values(ask(r, "speed(V, 36[km], 2[h])"), "V"), Vector("5[m/s]"))
    assertEquals(values(ask(r, "speed(36[km/h], S, 10[s])"), "S"), Vector("100[m]"))
    assertEquals(ask(r, "speed(5[m/s], 36[km], 2[h])").verdict, Verdict.Proved)
    assertEquals(ask(r, "speed(6[m/s], 36[km], 2[h])").verdict, Verdict.No)
    assertEquals(ask(r, "speed(V, 36[kg], 2[h])").verdict, Verdict.Unknown)
    assertEquals(ask(r, "speed(V, S, 2[h])").verdict, Verdict.Unknown)
    assert(Rules.parse(drive.replace("way / time", "way * time")).isLeft)
  }

  // a model that knows two words, counted
  private def world(asked: scala.collection.mutable.Buffer[String]): Worlds.Handles[State % Worlds.Kept] =
    Worlds.model[State % Worlds.Kept]((q, _) => { asked += q; pure(Map("cat" -> "an animal").get(q)) })
  private def asking(r: Rules, g: String, kept: Worlds.Kept = Vector.empty) =
    type Mem[X] = (State % Worlds.Kept)[X]
    val asked = scala.collection.mutable.Buffer.empty[String]
    val p = Solve.ask[Mem](r, goal(g))(Worlds.all[Mem](Worlds.memory[Mem], world(asked)))
    val (k, a) = run(State.run[Worlds.Kept, Pure + (State % Worlds.Kept), Pure, Answers](kept)(
      p.into[Pure + (State % Worlds.Kept)]))
    (a, k, asked.toVector)

  private val effects =
    ":- effect(llm/2, said). :- effect(remember/1, exact). :- effect(recall/1, exact). :- effect(choose/3, said).\n"
  private val memo = effects + """
    memo:llm(Q, A) :- (recall(told(Q, B)) -> A = B ; llm(Q, A), remember(told(Q, A))).
    define(W, D) :- llm(W, D).
  """
  test("a new handler is made of the effects there are, and the program does not change") {
    val (a, kept, asked) = asking(rules(memo), "with(memo, (define(\"cat\", X), define(\"cat\", Y)))")
    assertEquals(asked, Vector("cat"))
    assertEquals(a.ways.map(_.values("Y").toString), Vector("\"an animal\""))
    assertEquals(kept.size, 1)
    assertEquals(asking(rules(memo), "define(\"cat\", X), define(\"cat\", Y)")._3, Vector("cat", "cat"))
  }

  test("a guess stays a guess: through memory, and under not") {
    val (a, kept, _) = asking(rules(memo), "with(memo, define(\"cat\", X))")
    assertEquals(a.verdict, Verdict.Assuming)
    val (b, _, asked) = asking(rules(memo), "with(memo, define(\"cat\", X))", kept)
    assertEquals((b.verdict, asked), (Verdict.Assuming, Vector.empty))
    assertEquals(b.ways.head.because, a.ways.head.because)
    assertEquals(asking(rules(memo), "not llm(\"cat\", X)")._1.verdict, Verdict.Unknown)
    assertEquals(asking(rules(memo), "sure(llm(\"cat\", X))")._1.verdict, Verdict.No)
    assertEquals(asking(rules(memo), "llm(\"dog\", X)")._1.verdict, Verdict.Unknown)
  }

  test("a model that chooses cannot answer what was not offered") {
    val r = rules(effects)
    assertEquals(asking(r, "choose(\"cat\", [\"an animal\", \"a tool\"], X)")._1.verdict, Verdict.Assuming)
    assertEquals(asking(r, "choose(\"cat\", [\"a tool\"], X)")._1.verdict, Verdict.Unknown)
  }

  private val garage = """
    :- meaning(car, "0110"). :- meaning(automobile, "0111"). :- meaning(river, "1000").
    :- meaning(bank#1, "1001"). :- meaning(bank#2, "0001").
    wheels(car, 4). wet(river). wet(bank#1). rich(bank#2).
  """
  test("near meanings answer only when asked, and are said") {
    val r = rules(garage)
    assertEquals(ask(r, "wheels(automobile, N)").verdict, Verdict.No)
    val a = ask(r, "near(3, wheels(automobile, N))")
    assertEquals((a.verdict, values(a, "N")), (Verdict.Assuming, Vector("4")))
    assertEquals(a.ways.head.because.map(_.kind), Vector("near"))
    assertEquals(ask(r, "near(4, wheels(automobile, N))").verdict, Verdict.No)
    // one word, two meanings: they are two names
    assertEquals(ask(r, "wet(bank#2)").verdict, Verdict.No)
    assertEquals(ask(r, "near(4, wet(bank))").verdict, Verdict.Assuming)
  }

  test("LAW: bits only add answers, the fewer asked the more, and none of what they add is proved") {
    val rnd = Random(7)
    val names = Vector("a", "b", "c", "d", "e", "f")
    for _ <- 1 to 200 do
      val paths = names.map(n => s":- meaning($n, \"${Seq.fill(4)(rnd.nextInt(2)).mkString}\").").mkString("\n")
      def name = names(rnd.nextInt(names.size))
      val facts = Seq.fill(6)(s"p($name, $name).").mkString("\n")
      val r = rules(s"$paths\n$facts\nq(X, Z) :- p(X, Y), p(Y, Z).")
      for g <- Vector(s"p($name, X)", s"q($name, X)") do
        val exact = ask(r, g).ways.toSet
        val by = (4 to 0 by -1).map(n => ask(r, s"near($n, $g)").ways.toSet)
        assert(exact.subsetOf(by.head))
        by.zip(by.tail).foreach((few, more) => assert(few.subsetOf(more)))
        by.foreach(ws => assertEquals(ws.filter(_.proved), exact))
  }

  test("the tree of meanings: what is alike shares its first bits") {
    val v = Map("cat" -> Array(1f, 0f, 0.1f), "dog" -> Array(1f, 0f, 0.2f), "sum" -> Array(0f, 1f, 0.1f),
      "product" -> Array(0f, 1f, 0.2f))
    val m = Meanings.of(v, 4)
    assert(m.shared("cat", "dog").get > m.shared("cat", "sum").get)
    assert(m.shared("sum", "product").get > m.shared("dog", "product").get)
  }

  test("a long search takes no stack") {
    val r = rules("down(0). down(N) :- N > 0, M is N - 1, down(M).")
    assertEquals(Solve.alone(r, goal("down(20000)"), steps = 200000).verdict, Verdict.Proved)
  }

  test("words are read where they stand, to their ends") {
    def text(s: String) = Parse.term(s).map(_.toString)
    for (s, same) <- Vector("p(1.5e-3,2E2)." -> "p(0.0015, 200)", "p(bank#2,X1_a,_Y)" -> "p(bank#2, X1_a, _Y)",
        "X=<1,X\\=2,X>=0,X=:=1" -> "X =< 1, X \\= 2, X >= 0, X =:= 1", "p([],[a|T])" -> "p([], [a|T])") do
      assertEquals(text(s), text(same))
    assertEquals(Parse.terms("p(1).\n% said, and no more\nq(2). % the end").map(_.size), Right(2))
    assert(Parse.terms("p(1).\n\nq(&).").left.exists(_.startsWith("line 3:")))
  }

  test("a long text is read in time that grows as it does") {
    val law = "fact(one, \"what the book says of it, in its own words\").  % a remark\n"
    val from = System.nanoTime()
    assertEquals(Parse.terms(law * 8000).map(_.size), Right(8000))
    // it was minutes in Scala Native while the rest of the text was copied for each word
    assert(System.nanoTime() - from < 20e9.toLong)
  }
