package okay.prolog

import okay.calc.Quantity

/** A SOLVER IS AN EFFECT, AND WHAT IT GIVES IS FACTS ON DEMAND: `speed(V, 36[km], 2[h])` is asked, and `speed(5[m/s],
 * 36[km], 2[h])` comes back as if it had always been written in the program, with what it rests on and where it holds.
 * The engine knows of no solver: a formula, the joined laws, a model and a memory are all asked by `World.Perform`,
 * and a handler of the language may stand before any of them */
object Solvers:
  val find: Key = Key("find", 3)
  def has(rules: Rules, k: Key): Boolean = k == find || Waves.keys(k) || rules.solvers.get(k).exists(computes)
  /** what is only asked is answered by the program or the world, as any predicate */
  private def computes(d: Declared) = d.solver match { case _: Asked => false; case _ => true }

  /** the solvers of a program: they compute, and ask nobody. What a fact stands on is told with it, `when` */
  def of(rules: Rules): PartialFunction[World.Perform, World.Reply] =
    case World.Perform(Term.Struct("find", Vector(target, known, v)), _, denied, bits, told) =>
      sought(target, known).fold(World.Reply.unknown, joined(rules, _, _, known, v, denied, bits, told))
    case World.Perform(s: Term.Struct, _, _, _, _) if Waves.keys(Key(s.name, s.args.size)) => Waves.answer(s)
    case World.Perform(s: Term.Struct, _, _, _, _) if rules.solvers.get(Key(s.name, s.args.size)).exists(computes) =>
      computed(rules, rules.solvers(Key(s.name, s.args.size)), s)

  private def computed(rules: Rules, d: Declared, s: Term.Struct): World.Reply =
    d.solver.answer(s.args).fold(why => World.Reply.unknown(s"${s.name}: $why"), found =>
      World.Reply(found.map(f => World.Known(Term.Struct(s.name, f.args),
        Option.when(f.rounded)(Assumption("rounded", s"${s.name}, its numbers to a few digits")).toVector,
        d.from.toVector, when = d.at(f.args, rules.constants).when.toVector))))

  /** `find(Target, Known, Value)`: THE LAWS JOINED (`Joined`). That no way is found is no "no": the quantity has a
   * value, the program does not tell it */
  private def joined(rules: Rules, target: String, known: Map[String, Quantity], list: Term, v: Term,
      denied: Set[Term], bits: Option[Int], told: Map[Term, World.Reply]): World.Reply =
    val nearly = bits.fold(Vector.empty[Same])(rules.joined.nearly(target +: known.keys.toVector, _))
    val Joined.Ways(found, whole, wants, open) = rules.joined.ways(target, known, denied, nearly, facts = told)
    val from = if known.isEmpty then "nothing" else known.keys.toVector.sorted.mkString(", ")
    if wants.nonEmpty then World.Reply(Vector.empty, wants = wants) else World.Reply(found.flatMap { f =>
      val (trusted, read) = f.sources.partition(s => s.kind == "rounded" || s.kind == "near")
      val because = trusted.map(s => Assumption(s.kind, s.quote))
      def fact(q: Quantity, more: Vector[Assumption]) = World.Known(Term.of("find", Term.atom(target), list,
        Term.Num(q)), f.because ++ because ++ more, read, f.steps, f.when)
      v match
        // asked of a value: it is the one found, to a few digits
        case Term.Num(q) if q != f.value =>
          Option.when(close(q, f.value))(
            fact(q, Vector(Assumption("rounded", s"$target, its numbers to a few digits"))))
        case _ => Some(fact(f.value, Vector.empty)) },
      (if found.isEmpty then Vector(s"$target is not found from $from")
        else if !whole then Vector(s"there may be more ways to $target") else Vector.empty) ++ open match
        case Vector() => None
        case why => Some(why.mkString("; ")))
  private def close(a: Quantity, b: Quantity): Boolean = a.dim == b.dim &&
    (a.value - b.value).toBigDecimal.abs <= b.value.toBigDecimal.abs * BigDecimal("0.005")
  private def sought(t: Term, known: Term): Either[String, (String, Map[String, Quantity])] = t match
    case Term.Struct(target, Vector()) =>
      val given_ = Term.elements(known).toRight(s"find wants a whole list of what is known, found $known")
      given_.flatMap(_.foldLeft[Either[String, Map[String, Quantity]]](Right(Map.empty))((acc, k) =>
        acc.flatMap(all => k match
          case Term.Struct("=", Vector(Term.Struct(n, Vector()), Term.Num(q))) =>
            if all.get(n).exists(_ != q) then Left(s"$n is given twice") else Right(all.updated(n, q))
          case other => Left(s"quantity = value was expected, found $other")))).map(target -> _)
    case other => Left(s"find wants the name of a quantity, found $other")
