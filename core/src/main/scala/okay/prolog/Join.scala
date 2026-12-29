package okay.prolog

import okay.calc.{Dim, Quantity}

/** ONE QUANTITY UNDER TWO NAMES, in two books or in one: `from` may be put for `to`, on what is said by `why` */
final case class Alias(a: String, b: String, why: Assumption)

/** a value found: what it is, by which steps, from which books, on what trust */
final case class Found(value: Quantity, steps: Vector[String], sources: Vector[Source], because: Vector[Assumption],
    at: Map[(String, Dim), Quantity] = Map.empty):
  def books: Set[String] = sources.map(_.book).toSet

/**
 * SOLVERS JOINED BY THE QUANTITIES THEY SHARE: from the values known, each solver that lacks one gives it, until the
 * one asked is there. Two solvers meet where a value has the same name and dimension in both, or by an `Alias`. Nobody
 * writes the plan: it is what the books allow. A chain that gives one quantity two values contradicts what it stands
 * on,
 * and is no answer.
 */
final class Joined(val rules: Rules, aliases: Vector[Alias] = Vector.empty):
  private final case class Law(name: String, places: Vector[(String, Dim)], solver: Solver, from: Option[Source])
  private val laws: Vector[Law] = rules.solvers.toVector.sortBy(_._1.toString).flatMap { (k, d) => d.solver match
    case f: Formula => Some(Law(k.name, f.places, f, d.from))
    case _          => None }
  /** each quantity the books speak of, with its dimension */
  val quantities: Vector[(String, Dim)] = laws.flatMap(_.places).distinct.sortBy(_._1)

  /** the ways to `target`, the shortest first: more than one value is a disagreement, and all are given */
  def find(target: String, known: Map[String, Quantity], rounds: Int = 6,
      denied: Set[Assumption] = Set.empty): Vector[Found] =
    val held = laws.filterNot(_.from.exists(s => denied(Assumption(s.kind, s.quote))))
    val names = aliases.filterNot(al => denied(al.why))
    type Have = Map[(String, Dim), Vector[Found]]
    val zero = Quantity.parse("0").get
    val supposed: Have = laws.flatMap(l => Joined.angles(l.solver)).distinct.filterNot(known.contains).flatMap { n =>
      val why = Assumption("if", s"$n is 0: the two directions are one")
      Option.when(!denied(why))((n, Dim.none) -> Vector(Found(zero, Vector(s"$n is taken to be 0"), Vector.empty,
          Vector(why))))
    }.toMap
    val start: Have = supposed ++
      known.map((n, q) => (n, q.dim) -> Vector(Found(q, Vector.empty, Vector.empty, Vector.empty)))
    val told = known.map((n, q) => (n, q.dim) -> q)
    /** the values of several chains together, if they agree */
    def together(all: Iterable[((String, Dim), Quantity)]): Option[Map[(String, Dim), Quantity]] =
      all.foldLeft(Option(told)) { case (m, (k, q)) => m.filter(_.get(k).forall(near(_, q))).map(_.updated(k, q)) }
    val given_ = start.keySet
    /** a value found again by another way is kept only if it is another value */
    def add(have: Have, at: (String, Dim), f: Found): Have =
      val old = have.getOrElse(at, Vector.empty)
      if given_(at) || old.size >= 4 || old.exists(o => near(o.value, f.value)) then have else have.updated(at,
          old :+ f)
    def round(have: Have): Have =
      val renamed = names.flatMap(al => Vector((al.a, al.b), (al.b, al.a)).flatMap((x, y) =>
        have.toVector.filter(_._1._1 == x).flatMap { case ((_, d), fs) =>
          if !quantities.contains((y, d)) then Vector.empty
          else fs.flatMap(f => together(f.at.toVector :+ ((y, d) -> f.value)).map(at => (y, d) -> f.copy(at = at,
            steps = f.steps :+ s"$y is taken to be $x",
            because = (f.because :+ al.why).distinct))) }))
      val solved = held.flatMap(l => l.places.indices.flatMap { i =>
        val others = l.places.indices.filter(_ != i).map(l.places)
        val ways = others.foldLeft(Vector(Map.empty[(String, Dim), Found]))((ws, p) =>
          ws.flatMap(w => have.getOrElse(p, Vector.empty).map(f => w.updated(p, f))))
        ways.flatMap { w =>
          val args = l.places.map(p => w.get(p).fold(Term.Var("X", 0))(f => Term.Num(f.value)))
          l.solver.answer(args).toOption.toVector.flatten.flatMap(s => s.args(i) match
            case Term.Num(q) =>
              val from = l.from.toVector
              together(w.values.flatMap(_.at).toVector :+ (l.places(i) -> q)).map(at => l.places(i) -> Found(q,
                  (w.values.flatMap(_.steps).toVector :+
                s"${l.places(i)._1} = ${Term.show(q)} by ${l.name}").distinct,
                (w.values.flatMap(_.sources).toVector ++ from).distinct,
                (w.values.flatMap(_.because).toVector ++ from.filter(_.kind != "proved")
                  .map(s => Assumption(s.kind, s.quote))).distinct, at))
            case _ => None) }
      })
      (renamed ++ solved).foldLeft(have) { case (h, (at, f)) => add(h, at, f) }
    def go(have: Have, left: Int): Have =
      if left == 0 then have else { val next = round(have); if next == have then have else go(next, left - 1) }
    go(start, rounds).toVector.filter(_._1._1 == target).flatMap(_._2).sortBy(_.steps.size)
  private def near(a: Quantity, b: Quantity) =
    val (x, y) = (a.value.toBigDecimal, b.value.toBigDecimal)
    (x - y).abs <= x.abs.max(y.abs) * BigDecimal("0.000001")

object Joined:
  /** the angles of a law: one no question gives may be supposed 0, under the condition that says so */
  private def angles(s: Solver): Vector[String] = s match
    case f: Formula => f.places.collect { case (n, d) if d.isNone &&
      s"(cos|sin)\\($n\\)".r.findFirstIn(s"${f.left} ${f.right}").nonEmpty => n }
    case _ => Vector.empty

  /** for each name, the names that may be another word for it: of its dimension, and never met with it in one law, for
   * there they are two quantities. What has no dimension tells too little */
  def candidates(r: Rules): Vector[(String, Vector[String])] =
    val j = Joined(r)
    val met = j.laws.flatMap(l => l.places.combinations(2).map(_.map(_._1).toSet)).toSet
    j.quantities.filterNot(_._2.isNone).map((x, d) => x -> j.quantities.collect {
      case (y, `d`) if y != x && !met(Set(x, y)) && !starts(x, y) && !starts(y, x) => y }).filter(_._2.nonEmpty)

  private def starts(change: String, of: String) = change == s"change_in_$of"
  /** a change is the quantity itself where that begins from nothing: known from the names, no model is asked */
  def changes(r: Rules): Vector[Alias] =
    val all = Joined(r).quantities
    for (x, d) <- all; (y, e) <- all if d == e && starts(x, y) yield
      Alias(x, y, Assumption("if", s"$y is zero at the beginning, or at the end"))
