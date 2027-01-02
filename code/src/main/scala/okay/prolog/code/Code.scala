package okay.prolog.code

import okay.effects.json.Json
import okay.llm.Llm
import okay.prolog.*
import okay.prolog.llm.Reader
import okay.scala3.*

/** WHAT A PROGRAM ABOUT CODE ASKS OF A CHECKOUT (specs/concept.md §11). `Left`: why it cannot be said */
enum Code[X]:
  /** a Datalog goal over the compiler's index, with rules of its own: of each answer its variables */
  case Ask(goal: String, rules: String = "") extends Code[Either[String, Vector[Map[String, String]]]]
  /** the source files edited since they were compiled */
  case Edited extends Code[Either[String, Vector[String]]]
  /** every source file of the checkout, whether the index has it or not */
  case Sources extends Code[Either[String, Vector[String]]]
  /** the files that differ from the last commit */
  case Changed extends Code[Either[String, Vector[String]]]
  /** the source of a definition */
  case Text(symbol: String) extends Code[Either[String, String]]

object Code:
  /** what stands in a place of a relation */
  private enum Sort:
    case Symbol, Name, File, Line, Kind, Module
  import Sort.*
  private val relations: Map[Key, Vector[Sort]] = Vector(
    "defined" -> Vector(Symbol), "kind" -> Vector(Symbol, Kind), "named" -> Vector(Symbol, Name),
    "defined_in" -> Vector(Symbol, File), "in_module" -> Vector(Symbol, Module), "test" -> Vector(Symbol),
    "ref_at" -> Vector(Symbol, File, Line), "calls_at" -> Vector(Symbol, Symbol, File, Line),
    "calls" -> Vector(Symbol, Symbol), "extends" -> Vector(Symbol, Symbol), "overrides" -> Vector(Symbol, Symbol),
    "given_for" -> Vector(Symbol, Symbol), "module_uses" -> Vector(Module, Module),
    "callers" -> Vector(Symbol, Symbol), "implementers" -> Vector(Symbol, Symbol),
    "affects" -> Vector(Symbol, Symbol), "tests_for" -> Vector(Symbol, Symbol), "reaches" -> Vector(Module, Module),
    "uncalled" -> Vector(Symbol, File))
    .map((n, s) => Key(n, s.size) -> s).toMap
  /** METHODS NOBODY CALLS, asked as one goal with its own rules: of a whole checkout that is a question, where a clause
   * of the prelude would ask several of every method there is */
  private val own = Map("uncalled" -> """called(S) :- calls(A, S).
overriding(S) :- overrides(S, T).
uncalled(S, F) :- defined_in(S, F), kind(S, "method"), not test(S), not called(S), not overriding(S).""")
  /** computed from their first argument; without it they would be of the whole checkout by itself */
  private val closures = Set("callers", "implementers", "affects", "tests_for", "reaches")

  /** the predicates declared, and the questions asked of every checkout */
  val prelude: Rules = Rules.parse(
    (relations.keys.toVector.map(_.toString).sorted ++ Vector("changed/1", "field/1"))
      .map(k => s":- effect($k, exact).\n").mkString + """
    :- effect(about/2, said).
    touched(S) :- changed(F), defined_in(S, F).
    tested(S) :- once(tests_for(S, _)).
    untested(S) :- touched(S), kind(S, method), not test(S), not tested(S).
    rerun(T) :- touched(T), test(T), runs(T).
    rerun(T) :- touched(S), tests_for(S, T), runs(T).
    runs(T) :- kind(T, class).
    runs(T) :- kind(T, method).
    unused(S, F) :- uncalled(S, F), not field(S).
    unread(S, F) :- uncalled(S, F), field(S).
  """).fold(e => throw IllegalStateException(s"the prelude: $e"), identity)

  /** A GOAL ASKED OF A CHECKOUT. What the index has not seen leaves its answers open; then the goal is asked once more
   * with that taken on trust, and what comes out only so says so */
  def ask[R[_]](rules: Rules, goal: Term)(others: Worlds.Handles[R])(using In[Code, R]): Answers ! R =
    def of(behind: Option[String], open: Option[String]) =
      Solve.ask[R](rules, goal)(Worlds.all[R](index[R](behind, open), others))
    gaps[R].flatMap { (behind, missing) =>
      val gap = Vector(behind, missing).flatten.reduceOption((a, b) => s"$a; $b")
      of(behind, gap).flatMap(strict => gap match
        case Some(why) if strict.open.nonEmpty => of(behind, None).map { loose =>
          val trust = Assumption("index", why)
          val more = loose.ways.filterNot(w => strict.ways.exists(_.values == w.values))
            .map(w => w.copy(because = (w.because :+ trust).distinct))
          Answers(once(strict.ways ++ more), (strict.open ++ loose.open).distinct) }
        case _ => pure(strict.copy(ways = once(strict.ways)))) }

  /** the same found in several ways is told once, by the way that takes the least on trust */
  private def once(ways: Vector[Answer]): Vector[Answer] =
    val best = ways.groupBy(_.values).map((v, ws) => v -> ws.minBy(_.because.size))
    ways.map(_.values).distinct.map(best)

  /** how far the index is behind the files, and what it does not have at all */
  private def gaps[R[_]](using In[Code, R]): (Option[String], Option[String]) ! R =
    def some(fs: Vector[String]) = fs.take(3).mkString(", ") + (if fs.size > 3 then s" and ${fs.size - 3} more" else "")
    for
      edited <- perform[Code](Code.Edited).into[R]
      sources <- perform[Code](Code.Sources).into[R]
      has <- there[R](File)
    yield (edited.fold(Some(_), fs => Option.when(fs.nonEmpty)(s"edited since it was compiled: ${some(fs)}")),
      sources.flatMap(all => has.map(all.diff)).fold(Some(_), fs =>
        Option.when(fs.nonEmpty)(s"not in the index: ${some(fs)}")))

  /** all the index has of a sort */
  private def there[R[_]](sort: Sort)(using In[Code, R]): Either[String, Vector[String]] ! R =
    val by = sort match
      case File => "defined_in(S, X)"
      case Kind => "kind(S, X)"
      case _ => "in_module(S, X)"
    perform[Code](Code.Ask("one(X)", s"one(X) :- $by.")).into[R].map(_.map(_.flatMap(_.get("X"))))

  /** THE INDEX AND GIT AS HANDLERS. `behind`: the facts found may no longer be so; `open`: there may be others */
  private def index[R[_]](behind: Option[String], open: Option[String])(using In[Code, R]): Worlds.Handles[R] =
    case (Term.Struct("changed", Vector(_)), _) => perform[Code](Code.Changed).into[R].map(_.fold(
      World.Reply.unknown, fs => World.Reply.of(fs.map(f => Term.of("changed", Term.atom(f)))*)))
    // a pattern reads a field and calls nothing: that no call is seen says less of it than of a method
    case (goal @ Term.Struct("field", Vector(Term.Struct(s, Vector()))), _) =>
      pure(if fieldOf.matches(s) then World.Reply.of(goal) else World.Reply(Vector.empty))
    case (Term.Struct(n, args), _) if relations.contains(Key(n, args.size)) =>
      val sorts = relations(Key(n, args.size))
      if closures(n) && args.head.vars.nonEmpty then
        pure(World.Reply.unknown(s"$n wants its first argument known"))
      // it rests on what is not there: with a gap in the index nothing of it is known
      else if own.contains(n) && open.nonEmpty then pure(World.Reply.unknown(open.mkString))
      else args.zip(sorts).zipWithIndex.foldLeft(pure[Either[String, Vector[String]], R](Right(Vector.empty))) {
        case (acc, ((a, sort), i)) => acc.flatMap {
          case Left(why) => pure(Left(why))
          case Right(all) => place[R](a, sort, i).map(_.map(all :+ _)) } }.flatMap {
        case Left(why) => pure(World.Reply.unknown(why))
        case Right(places) =>
          // a call is told with its places
          val (asked, at) = if n == "calls" then ("calls_at", Vector("File", "Line")) else (n, Vector.empty)
          perform[Code](Code.Ask(s"$asked(${(places ++ at).mkString(", ")})", own.getOrElse(n, "")))
            .into[R].map(_.fold(
            World.Reply.unknown, rows =>
              val known = rows.map(row => args.zip(sorts).zipWithIndex.map { case ((a, sort), i) =>
                row.get(s"V$i").fold(a)(term(_, sort)) } -> seen(n, args, row))
              World.Reply(known.map(_._1).distinct.map { as =>
                World.Known(Term.Struct(n, as), behind.map(Assumption("stale", _)).toVector,
                  known.filter(_._1 == as).flatMap(_._2).distinct.take(3).map(Source("proved", _, "the index"))) },
                open))) }

  /** the file and line a fact was read from */
  private def seen(n: String, args: Vector[Term], row: Map[String, String]): Option[String] =
    def at(i: Int) = row.get(s"V$i").orElse(args.lift(i).map(plain))
    n match
      case "calls" => for f <- row.get("File"); l <- row.get("Line") yield s"$f:$l"
      case "calls_at" => for f <- at(2); l <- at(3) yield s"$f:$l"
      case "ref_at" => for f <- at(1); l <- at(2) yield s"$f:$l"
      case "defined_in" | "uncalled" => at(1)
      case _ => None

  private def plain(t: Term): String = t match
    case Term.Text(s) => s
    case Term.Struct(s, Vector()) => s
    case other => other.toString
  private def term(s: String, sort: Sort): Term =
    if sort == Line then s.toIntOption.fold(Term.atom(s))(n => Term.number(okay.calc.Rational(BigInt(n))))
    else Term.atom(s)
  private def quoted(s: String) = "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""

  /** a symbol as the index writes it; anything else in its place is a name to be found */
  private val symbol = """.*[#./)\]]""".r
  /** of a class, `Orders#total.`; a method ends in `().`, and what an object holds is read by its name alone */
  private val fieldOf = """.*#[^#./()]+\.""".r
  private val name = """[A-Za-z_$][\w$]*([.#][\w$]+)*""".r

  /** an argument in the index's own writing. What the index does not have is refused: "no" would be a false answer */
  private def place[R[_]](t: Term, sort: Sort, i: Int)(using In[Code, R]): Either[String, String] ! R = (t, sort) match
    case (_: Term.Var, _) => pure(Right(s"V$i"))
    case (Term.Struct(s @ symbol(), Vector()), Symbol) => pure(Right(quoted(s)))
    case (Term.Text(_) | Term.Struct(_, Vector()), Symbol) =>
      pure(Either.cond(name.matches(plain(t)), s"@${plain(t)}", s"$t is not a name"))
    case (Term.Num(q), Line) if q.value.d == 1 => pure(Right(quoted(q.value.n.toString)))
    case (Term.Text(_) | Term.Struct(_, Vector()), Name) => pure(Right(quoted(plain(t))))
    case (Term.Text(_) | Term.Struct(_, Vector()), File | Kind | Module) => there[R](sort).map(_.flatMap { all =>
      val what = sort.toString.toLowerCase
      all.filter(x => x == plain(t) || (sort == File && x.endsWith(s"/${plain(t)}"))) match
        case Vector(one) => Right(quoted(one))
        case Vector() => Left(s"no $what '${plain(t)}' in the index")
        case more => Left(s"'${plain(t)}' may be ${more.mkString(" or ")}") })
    case _ => pure(Left(s"$t cannot stand for a ${sort.toString.toLowerCase}"))

  /** A MODEL SHOWN THE SOURCE: `about(S, "it reads a file")`, yes, no, or, when its reply cannot be read, not known */
  def reader[R[_]](using In[Code, R], In[Llm, R]): Worlds.Handles[R] =
    case (goal @ Term.Struct("about", Vector(s, Term.Text(what))), _) if s.vars.isEmpty =>
      perform[Code](Code.Text(plain(s))).into[R].flatMap {
        case Left(why) => pure(World.Reply.unknown(why))
        case Right(text) =>
          val asked = s"A definition in a program:\n\n${text.take(6000)}\n\nIs this true of it: $what?\nGo by what " +
            "is written there. Reply as {\"why\":\"…\",\"answer\":\"yes\"}, the reason in a few words; `unclear` if " +
            "the text does not tell."
          val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"},\"answer\":{\"enum\":" +
            "[\"yes\",\"no\",\"unclear\"]}},\"required\":[\"why\",\"answer\"],\"additionalProperties\":false}"
          Llm.complete[R](Reader.held(Reader.say(asked, 300), "about", schema)).map(f =>
            scala.util.Try(Json.fromText(f.reply.content)("answer").string).toOption match
              case Some("yes") if text.length <= 6000 => World.Reply.of(goal)
              // what it was not shown may be otherwise
              case Some("yes") => World.Reply(Vector(World.Known(goal, Vector(Assumption("said",
                s"by the first 6000 characters of ${plain(s)}")))))
              case Some("no") if text.length <= 6000 => World.Reply(Vector.empty)
              case _ => World.Reply.unknown(s"the model did not say whether $what, of ${plain(s)}")) }
