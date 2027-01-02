package okay.prolog

import okay.calc.{Dim, Expr, Quantity, Rational}
import scala.math.Ordering.Implicits.infixOrderingOps

/** a value found: what it is, by which steps, from which books, on what trust, and under which conditions; `narrow`:
 * by a law that holds only where a comparison does, as a formula of low speeds */
final case class Found(value: Quantity, steps: Vector[String] = Vector.empty, sources: Vector[Source] = Vector.empty,
    when: Vector[Term] = Vector.empty, at: Map[(String, Dim), Quantity] = Map.empty,
    taken: Set[Set[String]] = Set.empty, narrow: Boolean = false,
    because: Vector[Assumption] = Vector.empty):
  def books: Set[String] = sources.map(_.book).toSet.filter(_.nonEmpty)

/**
 * WHAT `find` GOES BY: the laws of a program joined by the quantities they share. From the values known, each law that
 * lacks one gives it, until the one asked is there. Two laws meet where a value has the same name and dimension in
 * both, or by a `same`. Nobody writes the plan: it is what the program allows. A chain that gives one quantity two
 * values contradicts what it stands on, and is no answer. Conditions are only collected here: the engine asks them.
 */
final class Joined(val rules: Rules):
  private final case class Law(name: String, places: Vector[(String, Dim)], solver: Solver, by: Declared)
  /** a fact of a law: its values, and what they rest on */
  private final case class Got(args: Vector[Term], rounded: Boolean, because: Vector[Assumption] = Vector.empty,
    quotes: Vector[Source] = Vector.empty, steps: Vector[String] = Vector.empty)
  private val laws: Vector[Law] = rules.solvers.toVector.sortBy(_._1.toString)
    .map((k, d) => Law(k.name, d.solver.places, d.solver, d))
  /** each quantity the laws speak of, with its dimension */
  val quantities: Vector[(String, Dim)] = laws.flatMap(_.places).distinct.sortBy(_._1)

  /** the ways to `target`, the shortest first: more than one value is a disagreement, and all are given. What stands on
   * a condition of `denied` is not used. `nearly`: names taken for one another besides the program's own */
  def find(target: String, known: Map[String, Quantity], denied: Set[Term] = Set.empty,
      nearly: Vector[Same] = Vector.empty): Vector[Found] = ways(target, known, denied, nearly).found

  /** and whether these are all there are; or what must be asked first. `facts`: what came of what was asked */
  def ways(target: String, known: Map[String, Quantity], denied: Set[Term], nearly: Vector[Same],
      rounds: Int = 6, facts: Map[Term, World.Reply] = Map.empty): Joined.Ways =
    type Have = Map[(String, Dim), Vector[Found]]
    var whole = true
    def holds(when: Option[Term]) = !when.exists(denied)
    val held = laws.filter(l => holds(l.by.when))
    val names = (rules.same ++ nearly).filter(s => holds(s.when))
    val told = known.map((n, q) => (n, q.dim) -> q)
    var wants = Vector.empty[Term]
    var open = Vector.empty[String]
    val two = Joined.met(rules) ++ Joined.wholes(rules) ++ Joined.unlikes(rules)
    /** what a chain took for one another, `taken`, makes no two quantities of one law one, however many steps it took */
    def sound(taken: Set[Set[String]]): Boolean = taken.isEmpty || {
      val one = taken.foldLeft(Vector.empty[Set[String]]) { (groups, pair) =>
        val (meet, apart) = groups.partition(g => (g & pair).nonEmpty)
        apart :+ meet.foldLeft(pair)(_ ++ _) }
      !one.exists(g => two.exists(_.subsetOf(g))) }
    val usual = rules.defaults.filter(d => holds(d.when) && !known.contains(d.name)).map(d =>
      (d.name, d.value.dim) -> Found(d.value, Vector(s"${d.name} is taken to be ${Term.show(d.value)}"),
        d.from.toVector, d.when.toVector, told.updated((d.name, d.value.dim), d.value)))
    val start: Have = usual.groupMap(_._1)(_._2) ++ told.map((k, q) => k -> Vector(Found(q)))
    /** the values of several chains together, if they agree */
    def together(all: Iterable[((String, Dim), Quantity)]): Option[Map[(String, Dim), Quantity]] =
      all.foldLeft(Option(told)) { case (m, (k, q)) =>
        m.filter(_.get(k).forall(Joined.near(_, q))).map(_.updated(k, q)) }
    /** A CONDITION THAT ONLY COMPARES is settled by the values there are, and nobody is asked: None, it is false; else
     * what is left to ask, and what was compared. A quantity not known there leaves the condition open: no yes */
    def fit(when: Option[Term], at: Map[(String, Dim), Quantity]): Option[(Vector[Term], Vector[String])] =
      val values = rules.constants ++ at.map { case ((n, _), q) => n -> q }
      val (compares, others) = Compare.split(when)
      val judged = others.map(p => (p, None, p)) ++ compares.map { p =>
        // the comparison may be of the speed where the law is of the velocity
        def of(n: String) = values.get(n).orElse(values.find((k, _) => Joined.size(k) == Joined.size(n)).map(_._2))
        Declared.measured(p, of(_).map(Term.Num(_))) match
          case put @ Term.Struct(op, Vector(a, b)) => Solve.compared(op, a, b).toOption match
            // that is asked with the law's own words
            case None if Compare.equality(p) && others.nonEmpty => (p, Some(true), Term.Text(""))
            case None => (Compare.asked(p), None, p)
            case known => (put, known, p)
          case put => (put, None, p) }
      Option.when(!judged.exists(_._2.contains(false)))(
        (judged.collect { case (put, None, _) => put },
          judged.collect { case (put, Some(_), p) if p != Term.Text("") => s"$p: $put" }))
    /** a value found again by another way is kept only if it is another value */
    def add(have: Have, at: (String, Dim), f: Found): Have =
      val old = have.getOrElse(at, Vector.empty)
      def instead(o: Found) = have.updated(at, old.map(x => if x eq o then f else x))
      if told.contains(at) then have
      else old.find(o => Joined.near(o.value, f.value)) match
        // where two laws agree the simpler one is told, and where they part by little the one that always holds
        // but first of all what the laws alone give, nothing taken for another
        case Some(o) => if trust(f) < trust(o) then instead(o) else have
        case None => old.find(o => (o.narrow || f.narrow) && Joined.near(o.value, f.value, "0.01")) match
          case Some(o) => if o.narrow && !f.narrow then instead(o) else have
          case None => more(have, at, f, old)
    def below(name: String, q: Quantity) = q.value.signum < 0 && Joined.positive(name)
    def trust(f: Found) = (f.taken.size, if f.narrow then 0 else 1, f.when.size)
    def more(have: Have, at: (String, Dim), f: Found, old: Vector[Found]): Have =
      if old.size >= 4 then { whole = false; have }
      else have.updated(at, old :+ f)
    // the one asked may be known only under another name
    def spoken(q: (String, Dim)) = quantities.contains(q) || (q._1 == target && !quantities.exists(_._1 == target))
    /** A LAW OF A MOMENT, where two moments are told: the power at the last velocity is not the mean one that is the
     * work by the time. Which is meant is asked */
    val moments: Map[String, (Term, Set[String])] =
      val second = Quantity.parse("1 s").get.dim
      def left(l: Law) = l.solver match
        case Formula(_, Expr.Var(x), right) => Some(x -> right)
        case _ => None
      val means = laws.flatMap(l => left(l).collect {
        case (x, Expr.Div(_, Expr.Var(t))) if l.places.contains((t, second)) => x -> l.name })
      val rates = means.map(_._1).toSet
      laws.flatMap(l => for
        (x, right) <- left(l) if rates(x) && !l.places.exists(_._2 == second)
        v <- right.vars.find(v => known.get(v).exists(now => known.get(s"${Joined.initial}$v").exists(_ != now)))
      yield l.name -> (Joined.holds(s"the ${x.replace('_', ' ')} spoken of is that at the one moment when the " +
        s"${v.replace('_', ' ')} is the last one, not the mean over the time"),
        means.filter(_._1 == x).map(_._2).toSet))
        .toMap
    /** one chain takes a power for the mean one or for that of a moment, and not for both */
    def mixed(by: Vector[Found], l: Law) =
      val used = by.flatMap(_.steps).flatMap(s => s.split(" by ").lift(1)).toSet + l.name
      used.flatMap(moments.get).exists((_, means) => means.exists(used))
    /** "it rolls at 2 m/s and speeds up": where the beginning is worked out from a value told, that value was the last
     * one, and it is asked whether it was */
    def later(name: String): Option[Term] = Joined.begun(name).filter(known.contains).map(x =>
      Joined.holds(s"the ${x.replace('_', ' ')} told is the last one, at the end of what happens, not the one at the " +
        "beginning"))
    /** what a law gave for its place `i`, of the values `by`; none where they contradict, or its condition is false */
    def given_(l: Law, i: Int, s: Got, by: Vector[Found], taken: Set[Set[String]]) = s.args(i) match
      case Term.Num(q) =>
        val all = l.places.zip(s.args).collect { case (p, Term.Num(v)) => p -> v }
        for
          at <- together(by.flatMap(_.at) ++ all)
          (asked, compared) <- fit(l.by.when, at ++ all)
          when = asked ++ moments.get(l.name).map(_._1) ++ later(l.places(i)._1)
          // nor is a quantity found again from what was found by it
          if !by.exists(_.at.contains(l.places(i)))
          if !mixed(by, l) && !below(l.places(i)._1, q)
          // refused in one of its parts, a condition is refused
          if !when.exists(denied)
        yield l.places(i) -> Found(q,
          ((by.flatMap(_.steps) ++ s.steps :+ s"${l.places(i)._1} = ${Term.show(q)} by ${l.name}") ++
            compared).distinct,
          (by.flatMap(_.sources) ++ s.quotes ++ l.by.from ++
            Option.when(s.rounded)(Source("rounded", s"${l.name}, its numbers to a few digits"))).distinct,
          (by.flatMap(_.when) ++ when).distinct, at, taken,
          by.exists(_.narrow) || Compare.split(l.by.when)._1.nonEmpty,
          (by.flatMap(_.because) ++ s.because).distinct)
      case _ => None
    /** the facts of a law for the values there are: computed, or as they were told, or wanted */
    def got(l: Law, args: Vector[Term]): Vector[Got] = l.solver match
      case _: Asked =>
        val goal = Term.Struct(l.name, l.places.zip(args).map {
          case ((n, _), _: Term.Var) => Term.Var(s"_$n", 0)
          case (_, a) => a })
        facts.get(goal) match
          case None => wants = wants :+ goal; Vector.empty
          case Some(reply) =>
            open = open ++ reply.open
            reply.known.collect { case World.Known(Term.Struct(_, as), because, quotes, steps, _)
              if as.size == args.size && as.zip(l.places).forall {
                case (Term.Num(q), (_, d)) => q.dim == d
                case _ => false } => Got(as, false, because, quotes, steps) }
      case s => s.answer(args).toOption.toVector.flatten.map(f => Got(f.args, f.rounded))
    def round(have: Have): Have =
      val renamed = names.flatMap(s => Vector((s.a, s.b), (s.b, s.a)).flatMap((x, y) =>
        have.toVector.filter((q, _) => q._1 == x && spoken((y, q._2))).flatMap { case ((_, d), fs) =>
          // a displacement down is no height, whatever the two are taken for
          fs.filter(f => sound(f.taken + Set(x, y)) && !below(y, f.value))
            .flatMap(f => together(f.at.toVector :+ ((y, d) -> f.value))
            .map(at => (y, d) -> f.copy(at = at, taken = f.taken + Set(x, y),
            steps = f.steps :+ s"$y is taken to be $x", sources = (f.sources ++ s.from).distinct,
            when = (f.when ++ s.when).distinct))) }))
      // a formula gives any one of its quantities; what is asked gives all that the question does not
      def lacks(l: Law): Vector[Vector[Int]] = l.solver match
        case a: Asked =>
          val out = l.places.indices.filter(i => !a.needs(l.places(i)._1) && !told.contains(l.places(i))).toVector
          Vector(out).filter(_.nonEmpty)
        // the speed of light is not worked out from a clock that runs slow: a constant is what it is, unless asked
        case _ => l.places.indices.filter(i => l.places(i)._1 == target || !rules.constants.contains(l.places(i)._1))
          .map(Vector(_)).toVector
      val solved = held.flatMap(l => lacks(l).flatMap { out =>
        val others = l.places.indices.filterNot(out.contains).map(l.places)
        val ways = others.foldLeft(Vector(Map.empty[(String, Dim), Found]))((ws, p) =>
          ws.flatMap(w => have.getOrElse(p, Vector.empty).map(f => w.updated(p, f))))
        ways.flatMap { w =>
          val args = l.places.map(p => w.get(p).fold(Term.Var("X", 0))(f => Term.Num(f.value)))
          val by = w.values.toVector
          val taken = by.flatMap(_.taken).toSet
          if !sound(taken) then Vector.empty
          else got(l, args).flatMap(g => out.flatMap(given_(l, _, g, by, taken))) }
      })
      (renamed ++ solved).foldLeft(have) { case (h, (at, f)) => add(h, at, f) }
    def go(have: Have, left: Int): Have =
      val next = round(have)
      if next == have then have else if left == 0 then { whole = false; have } else go(next, left - 1)
    val all = go(start, rounds)
    // "the change is the time, if it was zero at first", and by no law: that is the question said again
    // and what nobody gave, a usual value under another name, answers nothing either
    val offered = usual.flatMap(_._2.steps).toSet
    def law(f: Found) = f.steps.exists(_.contains(" by ")) || !(f.steps.exists(offered) && f.taken.nonEmpty ||
      f.taken.exists(p => p.exists(x => p.exists(Joined.starts(x, _)))))
    /** what is taken for its own change, or for what its change is, is so only where there was none of it at first */
    val before = all.toVector.flatMap { case ((n, _), fs) =>
      Joined.begun(n).filter(_ => fs.exists(f => f.taken.isEmpty && !f.value.value.isZero)) }.toSet
    def begins(f: Found) = !f.taken.exists(p => p.exists(x => before(x) && p.exists(y => y != x && Joined.other(y, x))))
    /** a law of low speeds, used before the speed was known, does not end in a high one */
    def within(f: Found) =
      val used = f.steps.flatMap(_.split(" by ").lift(1)).toSet
      held.forall(l => !used(l.name) || Compare.split(l.by.when)._1.isEmpty ||
        laws.exists(o => o.name == l.name && fit(o.by.when, f.at).nonEmpty))
    val good = all.toVector.filter(_._1._1 == target).flatMap(_._2).filter(f => law(f) && begins(f) && within(f))
    /** THE LAWS' OWN NAMES GO FIRST: a quantity taken on trust for another is a guess made where the laws lack one.
     * Where they lack none, the guess is no second opinion. If what the laws stand on is refused, it is heard again */
    val (guessed, sure) = names.partition(_.when.nonEmpty)
    val guesses = guessed.map(s => Set(s.a, s.b)).toSet -- sure.map(s => Set(s.a, s.b))
    val own = good.filter(f => (f.taken & guesses).isEmpty)
    Joined.Ways((if own.isEmpty then good else own).sortBy(_.steps.size), whole,
      wants.distinct,
      open.distinct)

  /** the names of quantities near in meaning, as `same` on that nearness */
  def nearly(more: Iterable[String], bits: Int): Vector[Same] =
    (quantities.map(_._1) ++ more).distinct.sorted.combinations(2).collect {
      case Vector(x, y) if rules.meanings.near(x, y, bits) => Same(x, y, None, Some(Source("near",
        s"${Term.name(x)} is taken for ${Term.name(y)}, ${rules.meanings.shared(x, y).getOrElse(0)} bits alike")))
    }.toVector

object Joined:
  /** what is found; whether it is all; the goals whose facts are wanted first; what those left open */
  final case class Ways(found: Vector[Found], whole: Boolean, wants: Vector[Term], open: Vector[String])
  def near(a: Quantity, b: Quantity, by: String = "0.000001"): Boolean =
    val (x, y) = (a.value.toBigDecimal, b.value.toBigDecimal)
    a.dim == b.dim && (x - y).abs <= x.abs.max(y.abs) * BigDecimal(by)

  /** a condition put into words, for whoever can answer it: a model, a person, a memory */
  def holds(what: String): Term = Term.of("holds", Term.Text(what))

  val ofLaw = "the law "
  val onlyIf = ", which it does only if: "
  /** the condition that two names are one quantity in a question, as a person is asked of it */
  def one(x: String, y: String): String = s"$numberFor$x$isThat$y"
  def ofOne(condition: String): Boolean = condition.startsWith(numberFor) && condition.contains(isThat)
  private val numberFor = "the number for "
  /** a condition of two names put by the language, and not by a book */
  private def made(condition: String): Boolean = ofOne(condition) || condition.startsWith("the only ") ||
    condition.endsWith(" is zero at the beginning")
  private val isThat = " is that for "

  /** A PROGRAM MADE READY TO BE JOINED, in the language itself: a law no example proves is used only
   * where it is said to hold; an angle nobody gives is 0 where the directions are one; a change is the quantity where
   * it begins from nothing. What two books call one thing is said besides, by `same` */
  def ready(read: Rules): Rules =
    val rowed = rows(read)
    // where a book itself says when two names are one quantity, nothing looser is asked of the two
    val said = rowed.same.filter(_.when.exists { case Term.Struct("holds", Vector(Term.Text(c))) => !made(c)
      case _ => false }).map(s => Set(s.a, s.b)).toSet
    def looser(s: Same) = said(Set(s.a, s.b)) &&
      s.when.exists { case Term.Struct("holds", Vector(Term.Text(c))) => made(c); case _ => false }
    val r = rowed.copy(same = rowed.same.filterNot(looser))
    def words(d: Declared) = d.sign match
      case Term.Struct(_, _ :+ Term.Struct(_, Vector(Term.Text(f)))) => f
      case t => t.toString
    def applies(d: Declared, s: Source) = s"$ofLaw${words(d)} (${s.quote}) applies to what happens"
    def own(t: Term) = t match
      case Term.Struct("holds", Vector(Term.Text(c))) if !c.startsWith(ofLaw) => Some(c)
      case _ => None
    // a condition is asked with the law it is of: "the force is conservative" alone is granted to a winch too
    val laws = r.solvers.map((k, d) => k -> ((d.from, d.when) match
      case (Some(s), None) if s.kind != "proved" => d.copy(when = Some(holds(applies(d, s))))
      case (Some(s), w: Some[Term]) if Compare.split(w)._2.exists(own(_).nonEmpty) =>
        val (compares, others) = Compare.split(w)
        d.copy(when = Compare.all(compares ++ others.map(t =>
          own(t).fold(t)(c => holds(s"${applies(d, s)}$onlyIf$c")))))
      // what is compared is computed; whether the law is of this at all is asked
      case (Some(s), w: Some[Term]) if s.kind != "proved" && Compare.split(w)._2.isEmpty =>
        d.copy(when = Compare.all(Compare.split(w)._1 :+ holds(applies(d, s))))
      case _ => d))
    val quantities = Joined(r).quantities
    def alike(c: String) = quantities.filter((n, d) => !r.constants.contains(n) && !first(n) && !change_(n) &&
      r.constants.get(c).exists(_.dim == d)).map(_._1)
    val equal = laws.map((k, d) => k -> (if Compare.split(d.when)._1.nonEmpty then d else
      val said = Compare.split(d.when)._2.collect { case Term.Struct("holds", Vector(Term.Text(c))) =>
        c.split(java.util.regex.Pattern.quote(onlyIf), 2).last }
      said.flatMap(Compare.constant(_, r.constants.keys.toVector.sorted, alike)).headOption
        .fold(d)(c => d.copy(when = Compare.all(c +: d.when.toVector.flatMap(Compare.parts))))))
    // one passage read twice, "where the speed equals light's" and "where it does not": the second is a misreading
    def opposite(d: Declared) = Compare.split(d.when)._2.exists { case Term.Struct("holds", Vector(Term.Text(c))) =>
      Compare.constant(c.split(java.util.regex.Pattern.quote(onlyIf), 2).last.replace("not equal", "equal")
        .replace("is not the", "is the"), r.constants.keys.toVector.sorted, alike).nonEmpty
      case _ => false } && !Compare.split(d.when)._1.exists(Compare.equality)
    val exactly = equal.values.toVector.filter(d => Compare.split(d.when)._1.exists(Compare.equality)).map(_.solver)
      .collect { case f: Formula => f }
    val kept = equal.filterNot((_, d) => d.solver match
      case f: Formula => opposite(d) && exactly.exists(one(f, _)((x, y) => size(x) == size(y)).nonEmpty)
      case _ => false)
    val angles = Joined(r).laws.flatMap(l => l.solver match
      case f: Formula => f.places.collect { case (n, d) if d.isNone &&
        s"(cos|sin)\\($n\\)".r.findFirstIn(s"${f.left} ${f.right}").nonEmpty => n }
      case _ => Vector.empty).distinct.filterNot(n => r.defaults.exists(_.name == n))
    val whole = beginnings(followed(narrowed(r.copy(solvers = kept))))
    val stays = steady(whole)
    // nor is a whole with such a part ever nothing, or some other part alone; and what there was at first is told by
    // nothing but its own name
    val heavy = wholes(whole).filter(p => (p & stays).nonEmpty).flatten -- stays
    def moves(s: Same) = !stays(s.a) && !stays(s.b) && first(s.a) == first(s.b) &&
      ((!heavy(s.a) && !heavy(s.b)) || (kind(s.a, s.b) && kind(s.b, s.a)))
    val known = changes(whole).filter(moves).filterNot(looser)
    // "work = change_in_energy": that the work is the energy says that there was none at first, and is asked so
    val round = laws.values.map(_.solver).collect { case Formula(_, Expr.Var(x), Expr.Var(c)) if change_(c) => x -> c }
      .flatMap((x, c) => known.filter(_.a == c).map(s => Set(x, s.b))).toSet
    whole.copy(effects = r.effects.updated(Key("holds", 1), "said"),
      defaults = r.defaults ++ angles.map(n => Default(n, Quantity.parse("0").get,
        Some(holds(s"$n is 0, the two directions are one")), None)) ++ origins(r),
      same = (r.same.filterNot(known.contains).filterNot(s =>
        s.when.nonEmpty && (!moves(s) || round(Set(s.a, s.b)) || apart(whole, s.a, s.b) || wholes(whole)(Set(s.a, s.b)) ||
          partly(whole)(s) || unlike(whole)(s.a, s.b))) ++
        sizes(whole) ++ known).distinct)

  /** A ROW THAT GOES ON, "the first, the second and the nth", is of two just as well, and its nth is the third then. A
   * book writes one law of a row of any length, and a question tells of two resistors */
  private def rows(r: Rules): Rules =
    val nth = "nth_"
    def without(e: Expr, n: String): Expr = e match
      case Expr.Add(a, b) if b.vars == Vector(n) => without(a, n)
      case Expr.Add(a, b) if a.vars == Vector(n) => without(b, n)
      case Expr.Add(a, b) => Expr.Add(without(a, n), without(b, n))
      case _ => e
    r.solvers.toVector.sortBy(_._1.toString).foldLeft(r) {
      case (all, (k, Declared(Term.Struct(s, Vector(Term.Struct(_, places), _)), f: Formula, from, when))) =>
        val names = f.places.map(_._1)
        names.filter(n => n.startsWith(nth) && Vector("first_", "second_").forall(p =>
          names.contains(p + n.stripPrefix(nth)))) match
          case Vector(n) =>
            val third = s"third_${n.stripPrefix(nth)}"
            def made(name: String, ps: Vector[Term], left: Expr, right: Expr, calls: Map[String, String]) =
              law(Term.Struct(s, Vector(Term.Struct(name, ps),
                Term.Struct("formula", Vector(Term.Text(s"$left = $right"))))), name, calls, when, from).toOption
            val (left, right) = (without(f.left, n), without(f.right, n))
            val two = if (left.vars ++ right.vars).contains(n) then None else made(s"${k.name}_of_two",
              places.filterNot { case Term.Struct(":", Vector(Term.Struct(`n`, _), _)) => true; case _ => false },
              left, right, Map.empty)
            val three = if names.contains(third) then None
              else made(k.name, places, f.left, f.right, Map(n -> third))
            two.fold(all)(more => all.copy(solvers = three.fold(all.solvers)(t =>
              (all.solvers - k) ++ t.solvers) ++ more.solvers))
          case _ => all
      case (all, _) => all }

  /** THE LAWS OF A MOMENT HOLD AT THE BEGINNING TOO. Where a program has `velocity` and `initial_velocity`, what
   * depends on the velocity has its value at the beginning by the same law, and its change is the one less the
   * other: computed, where nobody has to be asked whether there was nothing at first */
  private def beginnings(r: Rules): Rules =
    val names = Joined(r).quantities.map(_._1).filterNot(r.constants.contains)
    val moving = Moving(r)
    import moving.*
    val changing = for c <- names; w <- changed(c).toVector; x <- names
      if !first(x) && !change_(x) && kind(x, w)
      v = varying(x, Set.empty) if v.nonEmpty yield (c, w, x, v)
    val copies = changing.flatMap(_._4).distinct.filterNot(n => names.contains(s"$initial$n")).flatMap { x =>
      val all = changing.map(_._4).filter(_(x)).flatten.toSet
      telling(x).filter((_, _, f) => f.right.vars.exists(all)).map { (k, d, f) =>
        val calls = f.places.map(_._1).filter(all).map(n => n -> s"$initial$n").toMap
        law(d.sign, s"$atFirst${k.name}", calls, d.when.map(renamed(_, calls)), d.from) } }
    def difference(c: String, x: String, unit: String) = Rules.read(Parse.term(
      s":- solver($atFirst$c($c:\"$unit\", $x:\"$unit\", $initial$x:\"$unit\"), formula(\"$c = $x - $initial$x\")) " +
      "@ proved(\"a change is what there is less what there was at the beginning\", \"language\")").toOption.get)
    val units = r.solvers.values.flatMap(d => d.sign match
      case Term.Struct(_, Vector(Term.Struct(_, ps), _)) => ps.collect {
        case Term.Struct(":", Vector(Term.Struct(n, Vector()), Term.Text(u))) => n -> u }
      case _ => Vector.empty).toMap
    // the change of a kind of energy is the change of the energy, where nothing else of it changes
    val differences = changing.flatMap((c, w, x, _) =>
      units.get(x).map(difference(if kind(w, x) then c else s"change_in_$x", x, _)))
    (copies ++ differences).flatMap(_.toOption).foldLeft(r)((all, more) =>
      all.copy(solvers = more.solvers ++ all.solvers))
  /** what changes with the motion, by the laws of a moment */
  private final class Moving(r: Rules):
    private val named = Joined(r).quantities.map(_._1).toSet
    val laws: Vector[(Key, Declared, Formula)] = r.solvers.toVector.sortBy(_._1.toString).collect {
      case (k, d @ Declared(_, f: Formula, _, _))
        if !k.name.startsWith(atFirst) && !f.places.exists((n, _) => first(n) || change_(n)) => (k, d, f) }
    /** what tells `x` by the others, each at the same moment */
    def telling(x: String): Vector[(Key, Declared, Formula)] =
      laws.filter((_, _, f) => f.left == Expr.Var(x) && !f.right.vars.contains(x))
    /** what is another at the beginning, of all that `x` stands on */
    def varying(x: String, seen: Set[String] = Set.empty): Set[String] =
      if r.constants.contains(x) || (seen(x) && !named(s"$initial$x")) then Set.empty
      else if named(s"$initial$x") then Set(x) else
        val by = telling(x).flatMap((_, _, f) => f.right.vars.flatMap(varying(_, seen + x)))
        if by.isEmpty then Set.empty else by.toSet + x
  /** WHAT STAYS WHILE THE WHOLE CHANGES: by its own laws the total energy moves with the velocity and the rest energy
   * does not. It is no change then and no work, whatever is granted */
  private def steady(r: Rules): Set[String] =
    val m = Moving(r)
    val stay = wholes(r).flatMap(p => p.toVector match
      case Vector(a, b) => Vector(a -> b, b -> a)
      case _ => Vector.empty).collect { case (z, p) if m.varying(z).nonEmpty && m.varying(p).isEmpty &&
        m.telling(p).nonEmpty => p }
    val by = stay.flatMap(m.telling(_).map((_, _, f) => s"${f.right}"))
    stay ++ m.laws.collect { case (_, _, Formula(_, Expr.Var(x), right)) if by(s"$right") => x }
  private val initial = "initial_"
  private val atFirst = "at_first_"
  private def first(name: String) = name.startsWith(initial)
  /** what `beginnings` added: no book and no question speaks of it */
  def added(r: Rules): Set[String] =
    val (own, more) = r.solvers.toVector.partition((k, _) => !k.name.startsWith(atFirst))
    def of(ds: Vector[(Key, Declared)]) = ds.flatMap(_._2.solver.places.map(_._1)).toSet
    of(more) -- of(own)
  /** a law of the same form with other names */
  private def law(sign: Term, name: String, calls: Map[String, String], when: Option[Term],
      from: Option[Source]): Either[String, Rules] = sign match
    case Term.Struct(s, Vector(Term.Struct(_, places), Term.Struct(f, Vector(Term.Text(text))))) =>
      val said = "[a-z][a-z0-9_]*".r.replaceAllIn(text, m => calls.getOrElse(m.matched, m.matched))
      Rules.read(Declared.said(Term.Struct(s, Vector(Term.Struct(name, places.map(renamed(_, calls))),
        Term.Struct(f, Vector(Term.Text(said))))), when, from))
    case _ => Left("no formula")

  /** WHERE A PLACE IS COUNTED FROM IS A CHOICE: if every law of `position` stays true when both it and the
   * `initial_position` are moved by one length, the beginning is taken for the zero */
  private def origins(r: Rules): Vector[Default] =
    val laws = r.solvers.toVector.collect {
      case (k, Declared(_, f: Formula, _, _)) if !k.name.startsWith(atFirst) => f }
    Joined(r).quantities.filter((n, _) => first(n) && !r.defaults.exists(_.name == n)).flatMap { (x0, dim) =>
      val x = x0.stripPrefix(initial)
      val of = laws.filter(_.places.exists((n, _) => n == x || n == x0))
      def moved(f: Formula) = f.places.exists(_._1 == x) && f.places.exists(_._1 == x0) && Vector(1, 4).forall { by =>
        def at(shift: Int) = f.answer(f.places.zipWithIndex.map { case ((n, d), i) =>
          if n == x then Term.Var("X", 0)
          else Term.Num(Quantity(Rational(BigInt(3 + 2 * i + (if n == x0 then shift else 0))), d)) })
          .toOption.flatMap(_.headOption).map(_.args(f.places.indexWhere(_._1 == x)))
        (at(0), at(by)) match
          case (Some(Term.Num(a)), Some(Term.Num(b))) =>
            near(Quantity(a.value + Rational(BigInt(by)), a.dim), b)
          case _ => false }
      Option.when(of.nonEmpty && of.forall(moved))(Default(x0, Quantity(Rational(BigInt(0)), dim),
        Some(holds(s"the ${x.replace('_', ' ')} is counted from where it begins")), None)) }

  /** A SPEED IS THE SIZE OF A VELOCITY, and the language has numbers along one line and no vectors: the two names are
   * one quantity, if no law tells them apart */
  def sizes(r: Rules): Vector[Same] =
    val all = Joined(r).quantities.map(_._1)
    all.flatMap(x => Some(size(x)).filter(y => y != x && all.contains(y) && !apart(r, x, y))
      .map(y => Same(y, x, None, Some(Source("said", "a speed is the size of a velocity", "language")))))
  def size(name: String): String = name.split('_').filterNot(Set("the", "a", "an"))
    .map(p => if p == "speed" then "velocity" else p).mkString("_")

  /** the names of `g` as `f` calls them, if the two are one formula */
  private def one(f: Formula, g: Formula)(related: (String, String) => Boolean): Option[Map[String, String]] =
    val calls = g.places.flatMap((n, d) => f.places.filter((m, e) => d == e && related(n, m))
      .sortBy((m, _) => (m != n, size(m) != size(n))).headOption.map(n -> _._1)).toMap
    Option.when(f.places.size == g.places.size && calls.size == g.places.size &&
      calls.values.toSet.size == calls.size)(calls).filter { _ =>
      Vector(3, 5).forall { k =>
        val (x, dim) = g.places.head
        def value(n: String, i: Int) = Quantity(Rational(BigInt(k + 2 * i), BigInt(7)),
          f.places.find(_._1 == n).get._2)
        val given_ = g.places.tail.zipWithIndex.map { case ((n, _), i) => calls(n) -> value(calls(n), i) }.toMap
        def at(h: Formula, call: String => String) = h.answer(h.places.map((n, _) =>
          given_.get(call(n)).fold(Term.Var("X", 0))(Term.Num(_)))).toOption.flatMap(_.headOption)
          .map(_.args(h.places.indexWhere((n, _) => call(n) == calls(x))))
        (at(f, identity), at(g, calls)) match
          case (Some(Term.Num(a)), Some(Term.Num(b))) => a.dim == dim && near(a, b)
          case _ => false } }
  /** ONE BOOK HOLDS A LAW ALWAYS, ANOTHER SAYS WHERE IT ENDS: the same formula has the narrower condition in both. So
   * what a book of low speeds says of energy is not told of high ones, once a book that knows them is there */
  def narrowed(r: Rules): Rules =
    // by its name too: the translational kinetic energy is a kinetic energy
    def related(x: String, y: String) = size(x) == size(y) || r.same.exists(s => Set(s.a, s.b) == Set(x, y)) ||
      !change_(x) && !change_(y) && (kind(x, y) || kind(y, x))
    def one(f: Formula, g: Formula) = Joined.one(f, g)(related)
    val limited = r.solvers.values.toVector.flatMap(d => d.solver match
      case f: Formula => Some(f -> Compare.ends(d.when)).filter(_._2.nonEmpty)
      case _ => None)
    r.copy(solvers = r.solvers.map((k, d) => k -> (d.solver match
      case f: Formula if Compare.split(d.when)._1.isEmpty =>
        // a law that itself counts with the speed of light does not end far below it, whatever another reading says
        def counts(c: Term) = f.places.exists((n, _) => Compare.border(c)(n)) || exact(r, f, c)
        limited.flatMap((g, cs) => one(f, g).map(calls => cs.map(renamed(_, calls)).filterNot(counts))
          .filter(_.nonEmpty)).headOption
          .fold(d)(cs => d.copy(when = Compare.all(cs ++ Compare.split(d.when)._2)))
      case _ => d)))
  /** a law of quantities that know the border themselves: `momentum = mass * gamma * velocity` holds beyond it, as the
   * factor is told by the velocity and the speed of light */
  private def exact(r: Rules, f: Formula, c: Term): Boolean =
    val both = Compare.border(c) ++ Compare.spoken(c)
    val told = r.solvers.values.toVector.collect { case Declared(_, Formula(_, Expr.Var(x), right), _, _) =>
      x -> right.vars.toSet }
    def knows(x: String, seen: Set[String]): Boolean = !both(x) && !seen(x) &&
      told.exists((y, by) => y == x && !by(x) && (both.subsetOf(by) || by.exists(knows(_, seen + x))))
    (f.left match
      case Expr.Var(_) => f.right.vars.toSet
      case _ => f.places.map(_._1).toSet).exists(knows(_, Set.empty))
  /** WHAT FOLLOWS FROM A LAW THAT ENDS SOMEWHERE ENDS THERE TOO: `wavelength = h / (mass * velocity)` is
   * `wavelength = h / momentum` with the momentum of low speeds put in, whether or not its book says so */
  private def followed(r: Rules): Rules =
    val laws = r.solvers.toVector.sortBy(_._1.toString)
      .collect { case (_, d @ Declared(_, f: Formula, _, _)) => d -> f }
    val ended = laws.map((d, f) => f -> Compare.ends(d.when)).filter(_._2.nonEmpty)
    def names(f: Formula) = f.places.map(_._1).toSet
    /** the last place of `f`, `x`, by the values of the others */
    def value(f: Formula, x: String, at: Map[String, Quantity]): Option[Quantity] =
      f.answer(f.places.map((n, _) => if n == x then Term.Var("X", 0) else Term.Num(at(n)))).toOption
        .flatMap(_.headOption).map(_.args(f.places.indexWhere(_._1 == x))).collect { case Term.Num(q) => q }
    def follows(f: Formula, from: Formula, by: Formula): Boolean =
      (names(from) & names(by)).exists { mid =>
        val all = (names(from) ++ names(by)) - mid
        !names(f)(mid) && all == names(f) && (names(by) - mid).exists(x => !names(from)(x) &&
          Vector(3, 5).forall { k =>
            val at = f.places.filter(_._1 != x).zipWithIndex.map { case ((n, d), i) =>
              n -> Quantity(Rational(BigInt(k + 2 * i), BigInt(7)), d) }.toMap
            (for m <- value(from, mid, at); a <- value(by, x, at.updated(mid, m)); b <- value(f, x, at)
              yield near(a, b)).contains(true) }) }
    val next = r.copy(solvers = r.solvers.map((k, d) => k -> (d.solver match
      case f: Formula if Compare.split(d.when)._1.isEmpty =>
        ended.collectFirst { case (from, cs) if cs.forall(c => Compare.spoken(c).exists(names(f)) &&
          !Compare.border(c).exists(names(f)) && !exact(r, f, c)) &&
            laws.exists((_, by) => by.places.size > 1 && follows(f, from, by)) =>
            d.copy(when = Compare.all(cs ++ Compare.split(d.when)._2)) }.getOrElse(d)
      case _ => d)))
    if next == r then r else followed(next)
  private def renamed(t: Term, calls: Map[String, String]): Term = t match
    case Term.Struct(n, Vector()) => Term.atom(calls.getOrElse(n, n))
    case Term.Struct(n, args) => Term.Struct(n, args.map(renamed(_, calls)))
    case _ => t

  /** two quantities of one law are two, and so are all the names either has by `same`: a change in length is not the
   * length it is the difference of, whatever the change is called */
  private def apart(r: Rules, x: String, y: String): Boolean =
    val (xs, ys) = (alike(r.same, x), alike(r.same, y))
    met(r).exists(p => p.exists(xs) && p.exists(ys) && (p & xs) != (p & ys))
  /** a law tells the two apart */
  def told(r: Rules, x: String, y: String): Boolean = (met(r) ++ wholes(r))(Set(x, y))
  /** A WHOLE IS NONE OF ITS PARTS, NOR A KIND OF ONE: by `total_energy = rest_energy + kinetic_energy` the energy is no
   * translational kinetic energy either */
  private def wholes(r: Rules): Set[Set[String]] =
    val names = Joined(r).quantities.map(_._1).filterNot(change_)
    def parts(e: Expr): Option[Vector[String]] = e match
      case Expr.Var(n) => Some(Vector(n))
      case Expr.Add(a, b) => parts(a).zip(parts(b)).map(_ ++ _)
      case _ => None
    val sums = r.solvers.values.toVector.flatMap(d => d.solver match
      case f: Formula if f.places.exists((n, _) => first(n)) => None
      case Formula(_, Expr.Var(x), sum: Expr.Add) => parts(sum).map(x -> _)
      case Formula(_, Expr.Var(x), Expr.Sub(Expr.Var(w), Expr.Var(y))) => Some(w -> Vector(x, y))
      case _ => None)
    (for (w, ps) <- sums if !change_(w); p <- ps if !change_(p)
      z <- names if z == w || (kind(z, w) && kind(w, z)); y <- names if y == p || kind(y, p)
      if y != z && !kind(z, p) yield Set(z, y)).toSet
  /** a whole taken, on trust, for what is taken for its part: the work is the kinetic energy if nothing moved at first,
   * and is then no total energy, for the rest energy was there before. The change of the whole is another matter */
  private def partly(r: Rules): Same => Boolean =
    val pairs = wholes(r)
    val trusted = r.same.filter(_.when.nonEmpty)
    def parts(z: String) = pairs.collect { case p if p(z) => (p - z).head }.filter(p => !kind(z, p))
    // of two trusts against each other, of the whole and of the part, neither goes for the other unless the names tell
    // which is the wider: the heat is what was added, or what was spent, and no chain takes both
    def meant(z: String, y: String, p: String) = starts(y, p) ||
      kind(p, z) && trusted.exists(s => Set(s.a, s.b) == Set(y, p))
    s => s.when.nonEmpty && Vector((s.a, s.b), (s.b, s.a)).exists((z, y) =>
      !change_(z) && changed(y).fold(!kind(y, z))(c => !(kind(c, z) && kind(z, c))) &&
        parts(z).exists(meant(z, y, _)))
  /** the laws make the one some number of times the other, as a change of one energy is the loss of another: they are
   * not one quantity then */
  private def unlikes(r: Rules): Set[Set[String]] =
    val names = r.solvers.values.collect { case Declared(_, f: Formula, _, _) if f.places.size == 2 => f }
      .flatMap(_.places.map(_._1)).toVector.distinct
    val apart = unlike(r)
    names.combinations(2).collect { case Vector(a, b) if apart(a, b) => Set(a, b) }.toSet
  private def unlike(r: Rules): (String, String) => Boolean =
    val one = Quantity.parse("1").get
    val times = r.solvers.values.toVector.collect { case Declared(_, f: Formula, _, _) if f.places.size == 2 &&
      f.places(0)._2 == f.places(1)._2 => f }.flatMap { f =>
        val Vector((x, d), (y, _)) = f.places: @unchecked
        f.answer(Vector(Term.Var("X", 0), Term.Num(one.copy(dim = d)))).toOption.flatMap(_.headOption).map(_.args(0))
          .collect { case Term.Num(q) if !q.value.isZero => (x, y, q.value) } }
    def go(at: Map[String, Rational]): Map[String, Rational] =
      val next = times.foldLeft(at) { case (m, (x, y, k)) => (m.get(x), m.get(y)) match
        case (None, Some(v)) => m.updated(x, v * k)
        case (Some(v), None) => m.updated(y, v / k)
        case _ => m }
      if next.size == at.size then at else go(next)
    (a, b) => go(Map(a -> one.value)).get(b).exists(v => !(v - one.value).isZero)
  private def met(r: Rules): Set[Set[String]] =
    Joined(r).laws.flatMap(l => l.places.combinations(2).map(_.map(_._1).toSet)).toSet
  /** the names that are one quantity with `x`, with no condition */
  private def alike(same: Vector[Same], x: String): Set[String] =
    def go(all: Set[String]): Set[String] =
      val next = all ++ same.filter(_.when.isEmpty).flatMap(s => Vector(s.a, s.b).filter(_ => all(s.a) || all(s.b)))
      if next == all then all else go(next)
    go(Set(x))

  /** A CONTRADICTION: `same`s, one after another, that make two quantities of one law one. One of them is false, and
   * the laws do not tell which */
  def contradiction(r: Rules): Option[Vector[Same]] =
    val sure = r.same.filter(_.when.isEmpty)
    def path(from: String, to: String, seen: Set[String]): Option[Vector[Same]] =
      if from == to then Some(Vector.empty) else sure.filter(s => s.a == from || s.b == from).flatMap { s =>
        val next = if s.a == from then s.b else s.a
        if seen(next) then None else path(next, to, seen + next).map(s +: _) }.minByOption(_.size)
    met(r).toVector.map(_.toVector.sorted).sortBy(_.mkString(" ")).collect { case Vector(x, y) => path(x, y, Set(x)) }
      .flatten.minByOption(_.size)

  /** for each name, the names that may be another word for it: of its dimension, and never met with it in one law, for
   * there they are two quantities. What has no dimension tells too little */
  def candidates(r: Rules): Vector[(String, Vector[String])] =
    val j = Joined(r)
    val two = met(r)
    j.quantities.filterNot(_._2.isNone).map((x, d) => x -> j.quantities.collect {
      case (y, `d`) if y != x && !two(Set(x, y)) && !starts(x, y) && !starts(y, x) => y }).filter(_._2.nonEmpty)

  /** what there is never less of than nothing: a way that gives it is no way. A height is counted up from
   * where something began or from the ground */
  private def positive(name: String) = Set("mass", "time", "height")(name.split('_').last) && !change_(name)
  /** the quantity `initial_velocity` is the beginning of */
  private def begun(name: String): Option[String] = Option.when(first(name))(name.stripPrefix(initial))
  /** no other name of `x`, nor a kind of it, but its change, or what is found by that */
  private def other(y: String, x: String) = change_(y) || !(kind(y, x) || kind(x, y))
  private[prolog] def starts(change: String, of: String) = changed(change).exists(w => !change_(of) && kind(of, w))
  private def change_(name: String) = changed(name).nonEmpty
  /** what a change is a change of */
  private def changed(name: String): Option[String] =
    // a displacement is the change of a position, as a speed is the size of a velocity
    if name == "displacement" then Some("position")
    else Vector("change_in_", "change_of_", "change_").find(name.startsWith).map(name.stripPrefix)
  /** `kinetic_energy_translational` is a kinetic energy, and an energy: it has all the words of the wider name */
  private def kind(narrow: String, wide: String): Boolean =
    def words(s: String) = s.split('_').toSet -- Set("total", "of", "the")
    first(narrow) == first(wide) && words(wide).nonEmpty && words(wide).subsetOf(words(narrow))
  /** known from the names, no model is asked */
  private def changes(r: Rules): Vector[Same] =
    // of what there was at first only the laws tell
    val made = added(r).filter(first)
    val all = Joined(r).quantities.filterNot((n, _) => made(n))
    def said(n: String) = n.replace('_', ' ')
    val from = for (x, d) <- all; (y, e) <- all if d == e && starts(x, y) yield
      val what = changed(x).getOrElse(x)
      Same(x, y, Some(holds((if what == y then "" else s"the only ${said(what)} that changes is the ${said(y)}, and ") +
        s"the ${said(y)} is zero at the beginning")), None)
    // the wider name is the narrower where nothing else of it is there
    val kinds = for (x, d) <- all; (y, e) <- all if x != y && d == e && !d.isNone && !change_(x) && !change_(y) &&
        kind(y, x) && !kind(x, y) && !met(r)(Set(x, y)) && !wholes(r)(Set(x, y)) yield
      Same(x, y, Some(holds(s"the only ${said(x)} here is the ${said(y)}")), None)
    // and so are their changes
    val both = for (x, d) <- all; (y, e) <- all; v <- changed(x); w <- changed(y)
        if d == e && kind(w, v) && !kind(v, w) && !met(r)(Set(x, y)) yield
      Same(x, y, Some(holds(s"the only ${said(v)} that changes is the ${said(w)}")), None)
    from ++ kinds ++ both
