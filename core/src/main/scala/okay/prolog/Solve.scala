package okay.prolog

import okay.calc.Quantity
import okay.scala3.*
import okay.scala3.std.{Choose, State}

/** WHAT AN ANSWER RESTS ON besides what is proved: a nearness of meaning (`near`), a model's word (`said`), a book's
 * statement no example of it proves (`stated`), a number rounded, or any kind a program declares */
final case class Assumption(kind: String, what: String):
  override def toString: String = s"$kind: $what"

/** THE ONE EFFECT OF THE LANGUAGE: a goal nobody inside answers is asked of the world, with what it rests on so far.
 * A handler gives every answer it has; the program goes on from each. A model, a memory, a page, a person: all this */
enum World[X]:
  case Perform(goal: Term, because: Vector[Assumption]) extends World[World.Reply]

object World:
  /** what the goal is, its blanks filled, and what that rests on */
  final case class Known(goal: Term, because: Vector[Assumption] = Vector.empty)
  /** `open`: why there may be more, or why nothing can be said — which is not the same as "no" */
  final case class Reply(known: Vector[Known], open: Option[String] = None)
  object Reply:
    def of(goals: Term*): Reply = Reply(goals.toVector.map(Known(_)))
    def unknown(why: String): Reply = Reply(Vector.empty, Some(why))

/** one way the goal holds: its variables, what it rests on, the words of books it used, the steps `find` went by */
final case class Answer(values: Map[String, Term], because: Vector[Assumption], quotes: Vector[Source],
    steps: Vector[String] = Vector.empty):
  def proved: Boolean = because.isEmpty
/** every way found, and what stopped the search from being the whole of it */
final case class Answers(ways: Vector[Answer], open: Vector[String]):
  /** NO is said only when everything was looked at */
  def verdict: Verdict = if ways.exists(_.proved) then Verdict.Proved else if ways.nonEmpty then Verdict.Assuming
    else if open.isEmpty then Verdict.No else Verdict.Unknown
enum Verdict:
  case Proved, Assuming, No, Unknown

object Solve:
  /** the language's own words */
  val words: Set[Key] = Set("true" -> 0, "fail" -> 0, "," -> 2, ";" -> 2, "->" -> 2, "not" -> 1, "once" -> 1,
    "sure" -> 1, "findall" -> 3, "with" -> 2, "~" -> 1, "near" -> 2, "=" -> 2, "\\=" -> 2, "is" -> 2, "<" -> 2,
    ">" -> 2, "=<" -> 2, ">=" -> 2, "=:=" -> 2, ":" -> 2, "@" -> 2, ":-" -> 2, "when" -> 2,
    "find" -> 3).map(Key(_, _))

  /** the state of the whole search, kept across its ways: names given, steps left, what was left open */
  private final case class Seen(names: Int, steps: Int, open: Vector[String])
  private type Outside[X] = (World + State % Seen)[X]
  private type Search[X] = (World + State % Seen + Choose)[X]
  private type Values = Map[Term.Var, Term]
  /** `within`: the handlers around the goal, the nearest first; `bits`: how near a meaning will do, if not the same */
  private final case class Goal(term: Term, within: List[String], bits: Option[Int])
  private final case class Way(values: Values, because: Vector[Assumption], quotes: Vector[Source],
      steps: Vector[String] = Vector.empty):
    def assuming(as: Vector[Assumption]): Way = copy(because = (because ++ as).distinct)
    def using(s: Option[Source]): Way = s.fold(this) { s =>
      val w = copy(quotes = (quotes :+ s).distinct)
      if s.kind == "proved" then w else w.assuming(Vector(Assumption(s.kind, s.quote))) }

  /** THE GOAL ASKED OF THE PROGRAM, its operations answered by `world`, whose own effects are `Rest` */
  def ask[Rest[_]](rules: Rules, goal: Term, steps: Int = 100000, bits: Int = 8)(
      world: (Term, Vector[Assumption]) => World.Reply ! Rest): Answers ! Rest =
    val start = Way(Map.empty, Vector.empty, Vector.empty)
    val search = Engine(rules, bits).solve(List(Goal(goal, Nil, None)), start)
    val counted: (Seen, List[Way]) ! World =
      State.run[Seen, Outside, World, List[Way]](Seen(1, steps, Vector.empty))(Choose.all[Search, Outside, Way](search))
    handle(counted.into[Rest + World], Handler.general[World, Rest, (Seen, List[Way]), (Seen, List[Way])](pure)(
      [X] => (op: World[X], k: X => (Seen, List[Way]) ! Rest) => op match
        case World.Perform(g, because) => world(g, because).flatMap(k)))
      .map { (seen, ways) =>
        val named = goal.vars.filterNot(_.name.startsWith("_"))
        Answers(ways.toVector.map(w =>
          Answer(named.map(v => v.name -> fill(v, w.values)).toMap, w.because, w.quotes, w.steps))
          .distinct, seen.open.distinct) }

  /** with nobody outside */
  def alone(rules: Rules, goal: Term, steps: Int = 100000, bits: Int = 8): Answers =
    runIsolated(ask[Pure](rules, goal, steps, bits)((g, _) =>
      pure(World.Reply.unknown(s"nobody was there to answer $g"))))

  private def walk(t: Term, values: Values): Term = t match
    case v: Term.Var => values.get(v) match { case Some(next) => walk(next, values); case None => v }
    case _ => t
  /** what an expression of numbers comes to; `seen`: what a term in it stands for */
  private[prolog] def value(e: Term, seen: Term => Term = identity): Either[String, Quantity] = seen(e) match
    case Term.Num(q) => Right(q)
    case Term.Struct("-", Vector(a)) => value(a, seen).map(q => Quantity(-q.value, q.dim))
    case t @ Term.Struct(op, Vector(a, b)) => value(a, seen).flatMap(x => value(b, seen).flatMap(y => op match
      case "+" if x.dim == y.dim => Right(Quantity(x.value + y.value, x.dim))
      case "-" if x.dim == y.dim => Right(Quantity(x.value - y.value, x.dim))
      case "*" => Right(Quantity(x.value * y.value, x.dim * y.dim))
      case "/" if !y.value.isZero => Right(Quantity(x.value / y.value, x.dim / y.dim))
      case "^" if y.dim.isNone && y.value.d == 1 && y.value.n.abs < 100 && !(x.value.isZero && y.value.signum < 0) =>
        Right(Quantity(x.value.pow(y.value.n.toInt), x.dim.pow(y.value.n.toInt)))
      case _ => Left(s"$t has no value")))
    case other => Left(s"$other has no value")
  private[prolog] val comparisons = Set("<", ">", "=<", ">=", "=:=")
  private[prolog] def compared(op: String, a: Term, b: Term, seen: Term => Term = identity): Either[String, Boolean] =
    for
      x <- value(a, seen)
      y <- value(b, seen)
      _ <- Either.cond(x.dim == y.dim, (), s"${Term.show(x)} and ${Term.show(y)} cannot be compared")
    yield
      val c = (x.value - y.value).signum
      op match { case "<" => c < 0; case ">" => c > 0; case "=<" => c <= 0; case ">=" => c >= 0; case _ => c == 0 }

  private def fill(t: Term, values: Values): Term = walk(t, values) match
    case Term.Struct(n, args) => Term.Struct(n, args.map(fill(_, values)))
    case other => other

  private final class Engine(rules: Rules, usual: Int):
    private val none: Way ! Search = Choose.none[Way, Search]
    private val seen: Seen ! Search = State.get[Seen, Search]
    private def note(why: String): Unit ! Search =
      State.modify[Seen, Search](s => s.copy(open = s.open :+ why))
    private def open(why: String): Way ! Search = note(why).flatMap(_ => none)
    private val fresh: Int ! Search =
      seen.flatMap(s => State.put[Seen, Search](s.copy(names = s.names + 1)).map(_ => s.names))

    /** equal terms, by the values so far; names of near meaning too, when `bits` says so, each an assumption */
    private def unify(a: Term, b: Term, way: Way, bits: Option[Int]): Option[Way] =
      (walk(a, way.values), walk(b, way.values)) match
        case (x, y) if x == y => Some(way)
        case (v: Term.Var, t) => bind(v, t, way)
        case (t, v: Term.Var) => bind(v, t, way)
        case (Term.Struct(n, xs), Term.Struct(m, ys)) if xs.size == ys.size =>
          same(n, m, way, bits).flatMap(w => xs.zip(ys).foldLeft(Option(w)) { case (acc, (x, y)) =>
            acc.flatMap(unify(x, y, _, bits)) })
        case _ => None
    /** no term contains itself */
    private def bind(v: Term.Var, t: Term, way: Way): Option[Way] =
      Option.when(!fill(t, way.values).vars.contains(v))(way.copy(values = way.values.updated(v, t)))
    private def same(n: String, m: String, way: Way, bits: Option[Int]): Option[Way] =
      if n == m then Some(way)
      else bits.filter(rules.meanings.near(n, m, _)).map(_ => way.assuming(Vector(Assumption("near",
        s"${Term.name(n)} is taken for ${Term.name(m)}, ${rules.meanings.shared(n, m).getOrElse(0)} bits alike"))))

    def solve(goals: List[Goal], way: Way): Way ! Search = goals match
      case Nil => pure(way)
      case goal :: rest => seen.flatMap(s =>
        if s.steps <= 0 then
          if s.open.lastOption.contains(outOfSteps) then none else open(outOfSteps)
        else State.put[Seen, Search](s.copy(steps = s.steps - 1)).flatMap(_ => step(goal, rest, way)))
    private val outOfSteps = "the steps allowed ran out"

    private def on(first: List[Goal], w: Option[Way], rest: List[Goal]): Way ! Search = on(w, first ++ rest)
    private def on(w: Option[Way], rest: List[Goal]): Way ! Search = w.fold(none)(solve(rest, _))

    /** a search within the search; what it left open is counted apart */
    private def inside(goal: Goal, way: Way): (List[Way], Boolean) ! Search =
      apart(Choose.all[Search, Outside, Way](solve(List(goal), way)).into[Search])
    private def firstOf(goal: Goal, way: Way): (Option[Way], Boolean) ! Search =
      apart(Choose.first[Search, Outside, Way](solve(List(goal), way)).into[Search])
    private def apart[A](p: A ! Search): (A, Boolean) ! Search =
      for before <- seen; a <- p; after <- seen yield (a, after.open.size > before.open.size)
    /** what was left open since then does not matter: the answer was found */
    private def settled(before: Seen): Unit ! Search = State.modify[Seen, Search](_.copy(open = before.open))

    private def step(goal: Goal, rest: List[Goal], way: Way): Way ! Search =
      def also(t: Term, bits: Option[Int] = goal.bits) = Goal(t, goal.within, bits)
      walk(goal.term, way.values) match
        case Term.Struct("true", Vector()) => solve(rest, way)
        case Term.Struct("fail", Vector()) => none
        case Term.Struct(",", Vector(a, b)) => solve(also(a) :: also(b) :: rest, way)
        case Term.Struct(";", Vector(Term.Struct("->", Vector(c, a)), b)) =>
          seen.flatMap(before => firstOf(also(c), way).flatMap {
            case (Some(w), _) => settled(before).flatMap(_ => solve(also(a) :: rest, w))
            case (None, true) => none // not known, so neither branch
            case (None, false) => solve(also(b) :: rest, way) })
        case Term.Struct("->", Vector(c, a)) =>
          step(also(Term.of(";", Term.of("->", c, a), Term.atom("fail"))), rest, way)
        case Term.Struct(";", Vector(a, b)) =>
          Choose.among[Term, Search](List(a, b)).flatMap(t => solve(also(t) :: rest, way))
        case Term.Struct("once", Vector(g)) => seen.flatMap(before => firstOf(also(g), way).flatMap {
          case (Some(w), _) => settled(before).flatMap(_ => solve(rest, w))
          case (None, _) => none })
        // only what is proved: nothing new is assumed on the way
        case Term.Struct("sure", Vector(g)) =>
          solve(List(also(g)), way).flatMap(w => if w.because == way.because then solve(rest, w) else none)
        // NO only when everything was looked at: a goal left open, or held by an assumption, is not denied
        case Term.Struct("not", Vector(g)) =>
          val proof = solve(List(also(g)), way).flatMap(w => if w.because == way.because then pure[Way, Search](w)
            else open(s"not ${fill(g, way.values)}: it holds if ${w.because.diff(way.because).mkString("; ")}"))
          seen.flatMap(before => apart(Choose.first[Search, Outside, Way](proof).into[Search]).flatMap {
            case (Some(_), _) => settled(before).flatMap(_ => none)
            case (None, true) => none
            case (None, false) => solve(rest, way) })
        case Term.Struct("findall", Vector(t, g, l)) => inside(also(g), way).flatMap((ws, _) =>
          on(unify(l, Term.list(ws.map(w => fill(t, w.values))), ws.foldLeft(way)((acc, w) =>
            acc.assuming(w.because).copy(quotes = (acc.quotes ++ w.quotes).distinct)), None), rest))
        case Term.Struct("with", Vector(Term.Struct(h, Vector()), g)) =>
          if rules.handlers.contains(h) then solve(Goal(g, h :: goal.within, goal.bits) :: rest, way)
          else open(s"there is no handler $h")
        case Term.Struct("~", Vector(g)) => solve(also(g, Some(usual)) :: rest, way)
        case Term.Struct("near", Vector(Term.Num(n), g)) if n.value.d == 1 =>
          solve(also(g, Some(n.value.n.toInt)) :: rest, way)
        case Term.Struct("=", Vector(a, b)) => on(unify(a, b, way, goal.bits), rest)
        case Term.Struct("\\=", Vector(a, b)) => if unify(a, b, way, None).isEmpty then solve(rest, way) else none
        case Term.Struct("is", Vector(x, e)) => value(e, fill(_, way.values)) match
          case Left(why) => open(why)
          case Right(q) => on(unify(x, Term.Num(q), way, None), rest)
        case Term.Struct(op, Vector(a, b)) if comparisons(op) => compared(op, a, b, fill(_, way.values)) match
          case Left(why) => open(why)
          case Right(holds) => if holds then solve(rest, way) else none
        case Term.Struct("find", Vector(t, known, v)) =>
          sought(fill(t, way.values), fill(known, way.values)) match
            case Left(why) => open(why)
            case Right((target, have)) => finding(target, have, v, goal, rest, way)
        case s: Term.Struct => called(s, goal, rest, way)
        case other => open(s"$other is not a goal")

    private def sought(t: Term, known: Term): Either[String, (String, Map[String, Quantity])] = t match
      case Term.Struct(target, Vector()) =>
        val given_ = Term.elements(known).toRight(s"find wants a whole list of what is known, found $known")
        given_.flatMap(_.foldLeft[Either[String, Map[String, Quantity]]](Right(Map.empty))((acc, k) =>
          acc.flatMap(all => k match
            case Term.Struct("=", Vector(Term.Struct(n, Vector()), Term.Num(q))) =>
              if all.get(n).exists(_ != q) then Left(s"$n is given twice") else Right(all.updated(n, q))
            case other => Left(s"quantity = value was expected, found $other")))).map(target -> _)
      case other => Left(s"find wants the name of a quantity, found $other")

    /** `find(Target, Known, Value)`: THE LAWS JOINED (`Joined`). The conditions its ways stand on are asked as goals,
     * by the handlers around it, each once; the ways that need one that does not hold are left, and others looked for.
     * That no way is found is no "no": the quantity has a value, the program does not tell it */
    private def finding(target: String, known: Map[String, Quantity], v: Term, goal: Goal, rest: List[Goal],
        way: Way): Way ! Search =
      val nearly = goal.bits.fold(Vector.empty[Same])(rules.joined.nearly(target +: known.keys.toVector, _))
      def go(held: Map[Term, Way], denied: Set[Term]): Way ! Search =
        val (found, whole) = rules.joined.ways(target, known, denied, nearly)
        found.flatMap(_.when).distinct.find(!held.contains(_)) match
          case Some(c) => seen.flatMap(before => firstOf(Goal(c, goal.within, None), way).flatMap {
            case (Some(w), _) => settled(before).flatMap(_ => go(held.updated(c, w), denied))
            case (None, _) => go(held, denied + c) })
          case None =>
            val from = if known.isEmpty then "nothing" else known.keys.toVector.sorted.mkString(", ")
            val more = if found.isEmpty then note(s"$target is not found from $from")
              else if whole then unit[Search] else note(s"there may be more ways to $target")
            more.flatMap(_ => Choose.among[Found, Search](found.toList)).flatMap { f =>
              val on = f.when.map(held).foldLeft(way)((w, c) =>
                w.assuming(c.because).copy(quotes = (w.quotes ++ c.quotes).distinct))
              val by = f.sources.foldLeft(on.copy(steps = on.steps ++ f.steps))((w, s) =>
                if s.kind == "rounded" || s.kind == "near" then w.assuming(Vector(Assumption(s.kind, s.quote)))
                else w.using(Some(s)))
              walk(v, way.values) match
                // asked of a value: it is the one found, to a few digits
                case Term.Num(q) if q != f.value => if !close(q, f.value) then none
                  else solve(rest, by.assuming(Vector(Assumption("rounded", s"$target, its numbers to a few digits"))))
                case x => unify(x, Term.Num(f.value), by, None).fold(none)(solve(rest, _)) }
      go(Map.empty, Set.empty)
    private def close(a: Quantity, b: Quantity): Boolean = a.dim == b.dim &&
      (a.value - b.value).toBigDecimal.abs <= b.value.toBigDecimal.abs * BigDecimal("0.005")

    /** WHO ANSWERS: the nearest handler around the goal that has it; else the world, if it is an effect; else a
     * solver; else the program's clauses. Nobody: that is not a no */
    private def called(s: Term.Struct, goal: Goal, rest: List[Goal], way: Way): Way ! Search =
      val key = Key(s.name, s.args.size)
      val around = goal.within.dropWhile(h => !rules.handlers(h).exists(_.key == key))
      around match
        // a handler's clauses ask what is outside it
        case h :: outside => clauses(rules.handlers(h).filter(_.key == key), s, outside, goal.bits, rest, way)
        case Nil => rules.effects.get(key) match
          case Some(trust) => world(s, trust, rest, way)
          case None => rules.solvers.get(key) match
            case Some(d) => d.solver.answer(s.args.map(fill(_, way.values))) match
              case Left(why) => open(s"${s.name}: $why")
              case Right(found) => Choose.among[Solver.Found, Search](found.toList).flatMap(f =>
                on(d.at(f.args, rules.constants).when.toList.map(Goal(_, goal.within, None)),
                  unify(s, Term.Struct(s.name, f.args), way.using(d.from).assuming(Option.when(f.rounded)(
                  Assumption("rounded", s"${s.name}, its numbers to a few digits")).toVector), None), rest))
            case None =>
              val near = goal.bits.fold(rules.byKey.getOrElse(key, Vector.empty))(n =>
                rules.byArity.getOrElse(key.arity, Vector.empty).filter(c =>
                  c.head.name == s.name || rules.meanings.near(c.head.name, s.name, n)))
              if near.isEmpty then open(s"nobody answers $key") else clauses(near, s, goal.within, goal.bits, rest, way)

    private def clauses(cs: Vector[Clause], s: Term, within: List[String], bits: Option[Int], rest: List[Goal],
        way: Way): Way ! Search =
      Choose.among[Clause, Search](cs.toList).flatMap(c => fresh.flatMap(n =>
        unify(s, c.head.renamed(n), way, bits) match
          case None => none
          // nearness is asked of this goal, not of what its clause asks in its turn
          case Some(w) => solve(Goal(c.body.renamed(n), within, None) :: rest, w.using(c.from))))

    private def world(s: Term, trust: String, rest: List[Goal], way: Way): Way ! Search =
      val asked = fill(s, way.values)
      perform[World](World.Perform(asked, way.because)).flatMap(reply =>
        reply.open.fold(unit[Search])(note).flatMap(_ =>
          Choose.among[World.Known, Search](reply.known.toList).flatMap(k => fresh.flatMap(n =>
            unify(asked, k.goal.renamed(n), way.assuming(k.because), None) match
              case None => none
              case Some(w) => solve(rest, if trust == "exact" then w
                else w.assuming(Vector(Assumption(trust, fill(asked, w.values).toString))))))))

