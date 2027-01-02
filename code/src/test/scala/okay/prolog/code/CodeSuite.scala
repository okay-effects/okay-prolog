package okay.prolog.code

import okay.llm.Llm
import okay.prolog.*
import okay.scala3.*

/** the laws of specs/concept.md §11, on a small checkout written here */
class CodeSuite extends munit.FunSuite:
  private val (main, test) = ("src/main/Shop.scala", "src/test/ShopSuite.scala")
  private val (total, price, print_) = ("shop/Shop.total().", "shop/Shop.price().", "shop/Shop.print().")
  private val sum = "shop/Order#sum."
  private val suite = "shop/ShopSuite#adds()."
  private val facts: Map[String, Vector[Vector[String]]] = Map(
    "uncalled" -> Vector(Vector(print_, main), Vector(sum, "src/main/Order.scala")),
    "defined_in" -> Vector(Vector(total, main), Vector(price, main), Vector(print_, main),
      Vector(sum, "src/main/Order.scala"), Vector(suite, test)),
    "kind" -> Vector(total, price, print_, sum, suite).map(Vector(_, "method")),
    "test" -> Vector(Vector(suite)),
    "overrides" -> Vector.empty,
    "calls_at" -> Vector(Vector(total, price, main, "7"), Vector(price, total, main, "9"),
      Vector(suite, total, test, "4")),
    "tests_for" -> Vector(Vector(total, suite), Vector(price, suite)))

  private val asks = scala.collection.mutable.Buffer.empty[String]
  /** the index: an atom over the facts, `@name` a symbol's last name */
  private def asked(goal: String, rules: String): Either[String, Vector[Map[String, String]]] =
    def rows(goal: String): Either[String, Vector[Map[String, String]]] =
      val open = goal.indexOf('(')
      val args = goal.substring(open + 1, goal.length - 1).split(", ").toVector
      val named = args.filter(_.startsWith("@")).map(a => a -> facts("defined_in").map(_.head)
        .filter(_.contains(s"${a.drop(1)}()"))).toMap
      named.collectFirst { case (a, Vector()) => s"nothing named '${a.drop(1)}' in the index" }.toLeft(
        facts(goal.take(open)).flatMap(f => f.zip(args).foldLeft(Option(Map.empty[String, String])) {
          case (acc, (v, a)) => acc.flatMap(m =>
            if a.startsWith("\"") then Option.when(a == s"\"$v\"")(m)
            else if a.startsWith("@") then Option.when(named(a).contains(v))(m)
            else Option.when(m.getOrElse(a, v) == v)(m.updated(a, v))) }))
    if rules.isEmpty || goal.startsWith("uncalled(") then rows(goal)
    else rows(rules.drop(rules.indexOf(":-") + 3).stripSuffix("."))
      .map(_.map(m => Map("X" -> m("X"))).distinct)

  private def ask(goal: String, more: String = "", edited: Vector[String] = Vector.empty,
      sources: Vector[String] = Vector(main, test, "src/main/Order.scala"),
      model: String => String = _ => "?"): Answers =
    val rules = Code.prelude ++ Rules.parse(more).fold(fail(_), identity)
    val p = Code.ask[Llm + Code](rules, Parse.term(goal).fold(fail(_), identity))(Code.reader[Llm + Code])
    val q = handle(p, Handler.tail[Code, Llm, Answers, Answers](pure)([X] => (op: Code[X]) => op match
      case Code.Ask(g, rs) => { asks += g; asked(g, rs) }
      case Code.Edited => Right(edited)
      case Code.Sources => Right(sources)
      case Code.Changed => Right(Vector(main))
      case Code.Text(s) => Right(s"def of $s")))(using summon[Split[Code, Llm + Code, Llm]])
    run(Llm.fake[Llm, Pure, Answers](model)(q))
  private def values(a: Answers, v: String) = a.ways.map(_.values(v)).map {
    case Term.Struct(s, _) => s
    case other => other.toString }.toSet

  test("the index answers a goal, with the place it was read from; a name stands for a symbol") {
    val a = ask("calls(Who, \"total\")")
    assertEquals(a.verdict, Verdict.Proved)
    assertEquals(values(a, "Who"), Set(price, suite))
    assertEquals(a.ways.flatMap(_.quotes.map(_.quote)).toSet, Set(s"$main:9", s"$test:4"))
    assertEquals(values(ask(s"calls_at(Who, '$price', F, L)"), "L"), Set("7"))
  }

  test("a name, a file or a kind that is not there is refused, not denied") {
    for g <- Vector("calls(W, \"totl\")", "calls(W, totl)", "defined_in(S, \"Shp.scala\")", "kind(S, methd)",
      "calls(W, \"no name\")", "tests_for(S, T)") do assertEquals(ask(g).verdict, Verdict.Unknown, g)
    assertEquals(ask("calls(W, \"print\")").verdict, Verdict.No)
  }

  test("rules join git and the index") {
    assertEquals(values(ask("untested(S)"), "S"), Set(print_))
    assertEquals(ask("untested(S)").verdict, Verdict.Proved)
    assertEquals(values(ask("rerun(T)"), "T"), Set(suite))
    assertEquals(values(ask("unused(S, \"Shop.scala\")"), "S"), Set(print_))
  }

  test("what nobody calls is asked of the whole checkout at once, and is no more than trusted with a gap in it") {
    asks.clear()
    assertEquals(values(ask("unused(S, F)"), "S"), Set(print_))
    assert(asks.size < 5, asks.mkString("\n"))
    val a = ask("unused(S, F)", sources = Vector(main, test, "src/main/Order.scala", "src/main/New.scala"))
    assertEquals((a.verdict, values(a, "S")), (Verdict.Assuming, Set(print_)))
    assertEquals(ask("unused(S, \"Order.scala\")", edited = Vector(main)).verdict, Verdict.Unknown)
  }

  test("a field nobody is seen to read is told apart: a pattern reads it and is no call") {
    assertEquals(ask("unused(S, \"Order.scala\")").verdict, Verdict.No)
    assertEquals(values(ask("unread(S, \"Order.scala\")"), "S"), Set(sum))
    assertEquals(ask("field(S)").verdict, Verdict.Unknown)
  }

  test("what the index has not seen: no No, and nothing Proved by a negation or a whole list") {
    val more = Vector(main, test, "src/main/Order.scala", "src/main/New.scala")
    assertEquals(ask("calls(W, \"print\")", sources = more).verdict, Verdict.Unknown)
    val a = ask("untested(S)", sources = more)
    assertEquals((a.verdict, values(a, "S")), (Verdict.Assuming, Set(print_)))
    assertEquals(a.ways.flatMap(_.because), Vector(Assumption("index", "not in the index: src/main/New.scala")))
    assertEquals(ask("findall(W, calls(W, \"total\"), L)", sources = more).verdict, Verdict.Assuming)
    // what is found is there, whatever else there may be
    assertEquals(ask("calls(W, \"total\")", sources = more).verdict, Verdict.Proved)
  }

  test("an index behind the files proves nothing") {
    val a = ask("calls(W, \"total\")", edited = Vector(main))
    assertEquals((a.verdict, a.ways.flatMap(_.because.map(_.kind)).toSet), (Verdict.Assuming, Set("stale")))
    assertEquals(ask("calls(W, \"print\")", edited = Vector(main)).verdict, Verdict.Unknown)
  }

  test("recursion over calls that go round ends, and does not say no") {
    val a = ask("down('shop/Shop.total().', 'shop/Shop.print().')",
      "down(A, B) :- calls(A, B). down(A, B) :- calls(A, C), down(C, B).")
    assertEquals(a.verdict, Verdict.Unknown)
  }

  test("what a model says of code is its word") {
    def said(answer: String) = ask("defined_in(S, \"Shop.scala\"), about(S, \"it adds up\")",
      model = t => s"{\"why\":\"\",\"answer\":\"${if t.contains(total) then answer else "no"}\"}")
    assertEquals((said("yes").verdict, values(said("yes"), "S")), (Verdict.Assuming, Set(total)))
    assertEquals(said("no").verdict, Verdict.No)
    assertEquals(said("unclear").verdict, Verdict.Unknown)
  }

  test("a question is read into a goal offered, its name out of the question") {
    def read(reply: String) = run(Llm.fake[Llm, Pure, Either[String, Term]](_ => reply)(
      Question.read[Llm]("Who calls Shop.total?")))
    assertEquals(read("{\"asks\":\"calls_it\",\"name\":\"Shop.total\"}").map(_.toString),
      Right("calls(Who, \"Shop.total\")"))
    assert(read("{\"asks\":\"calls_it\",\"name\":\"Shop.price\"}").isLeft)
    assert(read("{\"asks\":\"none\",\"name\":\"\"}").isLeft)
    assert(read("well").isLeft)
  }
