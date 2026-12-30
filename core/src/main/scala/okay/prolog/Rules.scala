package okay.prolog

import okay.calc.{Expr, Rational, Units, Dim}
import okay.calc.Quantity

/** where a clause was read: `proved` by an example of the book, or another word; the book's own words; the book */
final case class Source(kind: String, quote: String, book: String = ""):
  def term: Term = Term.Struct(kind, Term.Text(quote) +: Option.when(book.nonEmpty)(Term.Text(book)).toVector)

final case class Clause(head: Term.Struct, body: Term, from: Option[Source]):
  def key: Key = Key(head.name, head.args.size)
  def term: Term =
    val c = if body == Term.atom("true") then head else Term.of(":-", head, body)
    from.fold(c)(s => Term.of("@", c, s.term))

/** A SOLVER INSIDE THE LANGUAGE: what a goal's arguments, some of them not known, come to; no search, no effects */
trait Solver:
  /** the quantities it relates, in their order */
  def places: Vector[(String, Dim)]
  def answer(args: Vector[Term]): Either[String, Vector[Solver.Found]]
object Solver:
  /** the arguments, all known; `rounded` when the numbers were not exact */
  final case class Found(args: Vector[Term], rounded: Boolean)
  /** WHERE THE LANGUAGE GROWS BY KINDS: a word, and how its declaration is read */
  type Kind = (Vector[(String, Dim)], Vector[Term]) => Either[String, Solver]
  val kinds: Map[String, Kind] = Map("formula" -> Formula.read, "facts" -> Asked.read)

/** ANY PREDICATE OF QUANTITIES, JOINED TO THE LAWS: `:- solver(level(mass:"kg", width:"m", number:"1", energy:"J"),
 * facts([mass, width]))`. Its facts are asked for once `needs` are known, of whoever answers `level/4`: clauses, a
 * handler, a program outside, a model. It computes nothing itself: `find` gets the facts by `World.Reply.wants` */
final case class Asked(places: Vector[(String, Dim)], needs: Set[String]) extends Solver:
  def answer(args: Vector[Term]): Either[String, Vector[Solver.Found]] = Left("it is asked, not computed")
object Asked:
  val read: Solver.Kind = (places, body) => body.map(Term.elements) match
    case Vector(Some(names)) =>
      val needs = names.map { case Term.Struct(n, Vector()) => n; case other => other.toString }
      needs.find(n => !places.exists(_._1 == n)).map(n => s"'$n' is not among its values")
        .toLeft(Asked(places, needs.toSet)).filterOrElse(_.needs.size < places.size, "nothing is left to find")
    case _ => Left("facts([what must be known]) was expected")

/** `formula("v = distance / time")`: solved for whichever argument is not known */
final case class Formula(places: Vector[(String, Dim)], left: Expr, right: Expr) extends Solver:
  private val near = Rational(BigInt(1), BigInt(200))
  def answer(args: Vector[Term]): Either[String, Vector[Solver.Found]] =
    val known = places.zip(args).collect { case ((n, d), Term.Num(q)) => (n, d, q) }
    val open = places.zip(args).collect { case ((n, d), _: Term.Var) => (n, d) }
    val values = known.map((n, _, q) => n -> q.value).toMap
    known.find((_, d, q) => d != q.dim) match
      case Some((n, d, q)) => Left(s"$n is given as ${Term.show(q)}, it is measured in $d")
      case None if known.size + open.size < args.size => Left("a value is neither a number nor to be found")
      case None => open match
        case Vector((x, d)) =>
          val (side, other) = if left.vars.contains(x) then (left, right) else (right, left)
          for
            e <- Expr.isolate(side, other, x)
            got <- Expr.eval(e, values)
          yield Vector(Solver.Found(places.zip(args).map {
            case ((n, _), _) if n == x => Term.Num(Quantity(got._1, d))
            case (_, a) => a }, got._2))
        case Vector() =>
          for l <- Expr.eval(left, values); r <- Expr.eval(right, values) yield
            val off = l._1 - r._1
            if off.isZero then Vector(Solver.Found(args, l._2 || r._2))
            // a book prints its numbers to a few digits
            else if (off * off - r._1 * r._1 * near * near).signum <= 0 then Vector(Solver.Found(args, true))
            else Vector.empty
        case more => Left(s"${more.map(_._1).mkString(" and ")} are not known: one value may be left to find")

object Formula:
  /** a value the formula says nothing of: `compression = length - length` */
  private def idle(left: Expr, right: Expr, names: Vector[String], v: String): Boolean =
    def off(of: Int) = Expr.eval(Expr.Sub(left, right), names.zipWithIndex.map((n, i) =>
      n -> Rational(BigInt(if n == v then of else 2 * i + 3), BigInt(7))).toMap).toOption.map(_._1)
    val at = Vector(1, 2, 5).flatMap(off)
    at.size == 3 && at.distinct.size == 1

  val read: Solver.Kind = (places, body) => body match
    case Vector(Term.Text(text)) if text.count(_ == '=') == 1 =>
      val Array(l, r) = text.split("=", 2): @unchecked
      val dims = places.toMap
      for
        left <- Expr.parse(l.trim)
        right <- Expr.parse(r.trim)
        used = (left.vars ++ right.vars).distinct
        _ <- used.find(!dims.contains(_)).map(v => s"'$v' of the formula is not among its values").toLeft(())
        _ <- dims.keys.find(!used.contains(_)).map(v => s"'$v' is not in the formula").toLeft(())
        a <- Expr.dim(left, dims)
        b <- Expr.dim(right, dims)
        _ <- Either.cond(a == b, (), s"the two sides are measured differently: $a and $b")
        _ <- dims.keys.toVector.sorted.find(idle(left, right, dims.keys.toVector.sorted, _))
          .map(v => s"'$v' makes no difference in the formula").toLeft(())
      yield Formula(places, left, right)
    case _ => Left("formula(\"value = expression\") was expected")

/** a law; `when`: the goal that must hold for it to be used, asked like any goal */
final case class Declared(sign: Term, solver: Solver, from: Option[Source], when: Option[Term] = None):
  def term: Term = Declared.said(sign, when, from)
  /** its condition with the law's own quantities, and `constants`, put in where it compares them */
  def at(args: Vector[Term], constants: Map[String, Quantity]): Declared = solver match
    case s if when.nonEmpty =>
      val known = constants.map((n, q) => n -> Term.Num(q)) ++ s.places.map(_._1).zip(args)
      copy(when = when.map(Declared.measured(_, known.get)))
    case _ => this

/** ONE QUANTITY UNDER TWO NAMES: `:- same(height, elevation) when Goal @ said("why")` */
final case class Same(a: String, b: String, when: Option[Term], from: Option[Source]):
  def term: Term = Declared.said(Term.of("same", Term.atom(a), Term.atom(b)), when, from)

/** THE VALUE OF A QUANTITY NOBODY GIVES: `:- default(gravity = 9.8[m/s^2]) when Goal @ stated("where it is read")` */
final case class Default(name: String, value: Quantity, when: Option[Term], from: Option[Source]):
  def term: Term = Declared.said(Term.of("default", Term.of("=", Term.atom(name), Term.Num(value))), when, from)

object Declared:
  /** A CONDITION THAT COMPARES QUANTITIES, `velocity < 1/10 * speed_of_light`: their names stand for the values there
   * are. Any other goal is left as it is: a name in it is a name */
  def measured(condition: Term, known: String => Option[Term]): Term =
    def put(t: Term): Term = t match
      case Term.Struct(n, Vector()) => known(n).getOrElse(t)
      case Term.Struct(n, args) => Term.Struct(n, args.map(put))
      case _ => t
    condition match
      case Term.Struct(op, Vector(a, b)) if Solve.comparisons(op) => Term.Struct(op, Vector(put(a), put(b)))
      case Term.Struct(c @ ("," | ";" | "->" | "not" | "once" | "sure"), args) =>
        Term.Struct(c, args.map(measured(_, known)))
      case _ => condition
  def said(d: Term, when: Option[Term], from: Option[Source]): Term =
    val s = Term.of(":-", d)
    val c = when.fold(s)(Term.of("when", s, _))
    from.fold(c)(f => Term.of("@", c, f.term))
  /** two laws of one quantity from as many values (`power = work / time`, `power = force * velocity`) are two: the
   * second is called by its values too. The same law again is not kept twice */
  def put(all: Map[Key, Declared], d: Declared): Map[Key, Declared] = d.sign match
    case Term.Struct(w, Vector(Term.Struct(name, places), by)) =>
      val key = Key(name, places.size)
      all.get(key) match
        case Some(other) if other.sign == d.sign && other.when == d.when => all
        case Some(_) =>
          val values = places.collect { case Term.Struct(":", Vector(Term.Struct(v, _), _)) => v }.filter(_ != name)
          val longer = s"${name}_by_${values.mkString("_")}"
          if longer == name || name.contains("_by_") then all.updated(Key(s"${name}_", places.size), d)
          else put(all, d.copy(sign = Term.Struct(w, Vector(Term.Struct(longer, places), by))))
        case None => all.updated(key, d)
    case _ => all

/** A PROGRAM: its clauses, the handlers written in it (clauses `handler:head :- body`), what is asked of the world and
 * how far its answers are trusted, its solvers, the paths of its names, which names are one quantity, and the values
 * taken when nobody gives them */
final case class Rules(clauses: Vector[Clause], handlers: Map[String, Vector[Clause]], effects: Map[Key, String],
    solvers: Map[Key, Declared], meanings: Meanings,
    same: Vector[Same] = Vector.empty, defaults: Vector[Default] = Vector.empty):
  /** what has its value with no condition */
  lazy val constants: Map[String, Quantity] = defaults.filter(_.when.isEmpty).map(d => d.name -> d.value).toMap
  lazy val joined: Joined = Joined(this)
  lazy val byArity: Map[Int, Vector[Clause]] = clauses.groupBy(_.key.arity)
  lazy val byKey: Map[Key, Vector[Clause]] = clauses.groupBy(_.key)
  def ++(o: Rules): Rules = Rules(clauses ++ o.clauses, o.handlers.foldLeft(handlers) { case (all, (n, cs)) =>
    all.updated(n, all.getOrElse(n, Vector.empty) ++ cs) }, effects ++ o.effects,
        o.solvers.values.foldLeft(solvers)(Declared.put),
    meanings ++ o.meanings, (same ++ o.same).distinct, (defaults ++ o.defaults).distinct)
  def terms: Vector[Term] =
    effects.toVector.sortBy(_._1.toString).map((k, trust) => Term.of(":-", Term.of("effect",
      Term.of("/", Term.atom(k.name), Term.number(Rational(k.arity))), Term.atom(trust)))) ++
      meanings.paths.toVector.sorted.map((n, p) =>
        Term.of(":-", Term.of("meaning", Term.atom(n), Term.Text(p)))) ++
      solvers.toVector.sortBy(_._1.toString).map(_._2.term) ++ same.map(_.term) ++ defaults.map(_.term) ++
      clauses.map(_.term) ++
      handlers.toVector.sortBy(_._1).flatMap((h, cs) => cs.map(c => c.copy(head =
        Term.Struct(":", Vector(Term.atom(h), c.head))).term))
  def text: String = terms.map(t => s"$t.\n").mkString

object Rules:
  val none: Rules = Rules(Vector.empty, Map.empty, Map.empty, Map.empty, Meanings.none)

  def parse(text: String): Either[String, Rules] = Parse.terms(text).flatMap(_.foldLeft[Either[String, Rules]](
    Right(none))((acc, t) => acc.flatMap(r => read(t).map(r ++ _))))

  /** one sentence of the language */
  def read(t: Term): Either[String, Rules] = t match
    case Term.Struct("@", Vector(inner, Term.Struct(kind, Vector(Term.Text(quote))))) =>
      sentence(inner, Some(Source(kind, quote)))
    case Term.Struct("@", Vector(inner, Term.Struct(kind, Vector(Term.Text(quote), Term.Text(book))))) =>
      sentence(inner, Some(Source(kind, quote, book)))
    case Term.Struct("@", _) => Left(s"after @ a kind(\"quote\") was expected: $t")
    case _ => sentence(t, None)

  private def sentence(t: Term, from: Option[Source]): Either[String, Rules] = t match
    case Term.Struct("when", Vector(inner, goal)) => sentence(inner, from).flatMap(under(_, goal))
    case Term.Struct(":-", Vector(d)) => declaration(d, from)
    case Term.Struct(":-", Vector(head, body)) => clause(head, body, from)
    case head => clause(head, Term.atom("true"), from)

  /** what is said holds only when the goal does. Of a clause that is one more goal of its body */
  private def under(r: Rules, goal: Term): Either[String, Rules] =
    val free = goal.vars.nonEmpty && r.clauses.isEmpty && r.handlers.isEmpty
    if r.effects.nonEmpty || r.meanings.paths.nonEmpty then Left("an effect or a meaning has no condition")
    else if free then Left(s"a condition leaves nothing to find: $goal")
    else
      def body(c: Clause) = c.copy(body = if c.body == Term.atom("true") then goal else Term.of(",", goal, c.body))
      Right(r.copy(clauses = r.clauses.map(body), handlers = r.handlers.map((h, cs) => h -> cs.map(body)),
        solvers = r.solvers.map((k, d) => k -> d.copy(when = Some(goal))),
        same = r.same.map(_.copy(when = Some(goal))), defaults = r.defaults.map(_.copy(when = Some(goal)))))

  private def clause(head: Term, body: Term, from: Option[Source]): Either[String, Rules] = head match
    case Term.Struct(":", Vector(Term.Struct(h, Vector()), s: Term.Struct)) =>
      Right(none.copy(handlers = Map(h -> Vector(Clause(s, body, from)))))
    case s: Term.Struct if Solve.words(Key(s.name, s.args.size)) => Left(s"${s.name} is the language's own word")
    case s: Term.Struct => Right(none.copy(clauses = Vector(Clause(s, body, from))))
    case other => Left(s"a clause cannot begin with $other")

  /** a unit or a formula, written "so" or 'so' */
  private def text(t: Term): Option[String] = t match
    case Term.Text(s) => Some(s)
    case Term.Struct(s, Vector()) => Some(s)
    case _ => None

  private def declaration(d: Term, from: Option[Source]): Either[String, Rules] = d match
    case Term.Struct("effect", Vector(Term.Struct("/", Vector(Term.Struct(n, Vector()), Term.Num(a))),
        Term.Struct(trust, Vector()))) if a.value.d == 1 =>
      Right(none.copy(effects = Map(Key(n, a.value.n.toInt) -> trust)))
    case Term.Struct("meaning", Vector(Term.Struct(n, Vector()), Term.Text(path))) if path.forall("01".contains(_)) =>
      Right(none.copy(meanings = Meanings(Map(n -> path))))
    case Term.Struct("same", Vector(Term.Struct(a, Vector()), Term.Struct(b, Vector()))) if a != b =>
      Right(none.copy(same = Vector(Same(a, b, None, from))))
    case Term.Struct("default", Vector(Term.Struct("=", Vector(Term.Struct(n, Vector()), Term.Num(q))))) =>
      Right(none.copy(defaults = Vector(Default(n, q, None, from))))
    case Term.Struct("solver", Vector(sign: Term.Struct, Term.Struct(kind, body))) =>
      val places = sign.args.map {
        case Term.Struct(":", Vector(Term.Struct(v, Vector()), t)) if text(t).nonEmpty =>
          Units.parse(text(t).get).map(v -> _.dim).toRight(s"not a unit: ${text(t).get}")
        case other => Left(s"value:\"unit\" was expected, found $other") }
      for
        ps <- places.foldLeft[Either[String, Vector[(String, Dim)]]](Right(Vector.empty))((acc, p) =>
          acc.flatMap(ps => p.map(ps :+ _)))
        _ <- Either.cond(ps.map(_._1).distinct.size == ps.size, (), s"two values of ${sign.name} have one name")
        read <- Solver.kinds.get(kind).toRight(
          s"no kind of solver '$kind'; there are ${Solver.kinds.keys.mkString(", ")}")
        solver <- read(ps, body.map(b => text(b).fold(b)(Term.Text(_)))).left.map(w => s"${sign.name}: $w")
      yield none.copy(solvers = Map(Key(sign.name, sign.args.size) -> Declared(d, solver, from)))
    case other => Left(s"not a declaration: $other")
