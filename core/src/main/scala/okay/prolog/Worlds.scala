package okay.prolog

import okay.scala3.*
import okay.scala3.std.State

/** HANDLERS OF THE WORLD: each answers some operations; `orElse` puts them together */
object Worlds:
  type Handles[Rest[_]] = PartialFunction[(Term, Vector[Assumption]), World.Reply ! Rest]

  def all[Rest[_]](hs: Handles[Rest]*)(goal: Term, because: Vector[Assumption]): World.Reply ! Rest =
    hs.find(_.isDefinedAt((goal, because))).fold(pure[World.Reply, Rest](
      World.Reply.unknown(s"nobody was there to answer $goal")))(_((goal, because)))

  /** MEMORY: `remember(Fact)`, `recall(Fact)`, `forget(Fact)`. What is remembered is kept with what it rested on, so
   * a guess comes back as a guess. It outlives the way that remembered it: a way that fails later undoes nothing */
  type Kept = Vector[World.Known]
  def memory[Rest[_]](using In[State % Kept, Rest]): Handles[Rest] =
    case (goal @ Term.Struct("remember", Vector(fact)), because) =>
      if fact.vars.nonEmpty then pure(World.Reply.unknown(s"only what is known whole is remembered: $fact"))
      else State.modify[Kept, Rest](kept => {
        val known = World.Known(fact, because)
        // a proof takes the place of guesses
        if kept.exists(k => k.goal == fact && (k.because.isEmpty || k == known)) then kept
        else (if because.isEmpty then kept.filter(_.goal != fact) else kept) :+ known
      }).map(_ => World.Reply.of(goal))
    case (Term.Struct("recall", Vector(fact)), _) => State.get[Kept, Rest].map(kept =>
      World.Reply(kept.filter(k => (fact, k.goal) match
        case (Term.Struct(n, xs), Term.Struct(m, ys)) => n == m && xs.size == ys.size
        case _ => true).map(k => k.copy(goal = Term.of("recall", k.goal)))))
    case (goal @ Term.Struct("forget", Vector(fact)), _) =>
      State.modify[Kept, Rest](_.filter(_.goal != fact)).map(_ => World.Reply.of(goal))

  /** A LANGUAGE MODEL: `llm(Question, Answer)` in its own words, and `choose(Question, Options, Answer)`, one of the
   * options or nothing: a model that chooses cannot write what nobody offered */
  def model[Rest[_]](say: (String, Vector[String]) => Option[String] ! Rest): Handles[Rest] =
    case (Term.Struct("llm", Vector(q, _)), _) => say(plain(q), Vector.empty).map {
      case Some(a) => World.Reply.of(Term.of("llm", q, Term.Text(a)))
      case None => World.Reply.unknown(s"the model did not answer: ${plain(q)}") }
    case (Term.Struct("choose", Vector(q, options, _)), _) => Term.elements(options) match
      case None => pure(World.Reply.unknown(s"choose wants a whole list of options, found $options"))
      case Some(os) => say(plain(q), os.map(plain)).map(a =>
        a.flatMap(a => os.find(plain(_) == a.trim)) match
          case Some(o) => World.Reply.of(Term.of("choose", q, options, o))
          case None => World.Reply.unknown(s"the model chose none of the options: ${plain(q)}"))

  private def plain(t: Term): String = t match { case Term.Text(s) => s; case other => other.toString }
