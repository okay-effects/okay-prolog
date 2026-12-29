package okay.prolog.qwen

import okay.effects.json.Json
import okay.llm.{Ask, Llm, Sampling}
import okay.prolog.*
import okay.scala3.*

/** A PREDICATE AS A FUNCTION a model may call: its places by name; one left out is what is asked for. A name is chosen
 * among the program's: one it does not have is refused, for "no" would be a false answer to it */
final case class Function(key: Key, about: String, places: Vector[(String, String)], names: Vector[String]):
  def json: Json = Json.obj("type" -> Json.Str("function"), "function" -> Json.obj(
    "name" -> Json.Str(key.name), "description" -> Json.Str(about),
    "parameters" -> Json.obj("type" -> Json.Str("object"),
      "properties" -> Json.obj(places.map((n, d) =>
        n -> Json.obj((Vector("type" -> Json.Str("string"), "description" -> Json.Str(d)) ++
          Option.when(names.nonEmpty && names.size <= 100)("enum" -> Json.Arr(names.map(Json.Str(_)))))*))*),
      "required" -> Json.Arr(Vector.empty))))
  /** the call as a goal; a value that is no term is a text */
  def goal(arguments: Json): Either[String, Term] =
    val said: Map[String, Json] = arguments match { case Json.Obj(fs) => fs.toMap; case _ => Map.empty[String, Json] }
    val args = places.map((n, _) => said.get(n).fold(Term.Var(n.capitalize, 0))(v =>
      Functions.value(v match { case Json.Str(s) => s; case other => other.render }, n)))
    val place = said.keys.find(k => !places.exists(_._1 == k)).map(k =>
      s"${key.name} has no '$k'; it has ${places.map(_._1).mkString(", ")}")
    val name = args.collectFirst { case Term.Struct(n, Vector()) if !names.contains(n) =>
      s"the book has no name '$n'; it has: ${names.mkString(", ")}" }
    place.orElse(name).toLeft(Term.Struct(key.name, args))

object Functions:
  def value(s: String, place: String): Term =
    val t = s.trim
    okay.calc.Quantity.parse(t).map(Term.Num(_)).orElse(Parse.term(t).toOption).orElse(
      Parse.term(t.toLowerCase.replaceAll("[^a-z0-9]+", "_")).toOption) match
      case Some(Term.Var(n, _)) if n.length > 1 && n != "_" => Term.atom(n.toLowerCase)
      case Some(_: Term.Var) => Term.Var(place.capitalize, 0)
      case Some(known) => known
      case None => Term.Text(t)

  /** every name the program speaks of */
  private def names(rules: Rules): Vector[String] =
    def of(t: Term): Vector[String] = t match
      case Term.Struct(n, Vector()) => if n == "[]" then Vector.empty else Vector(n)
      case Term.Struct(_, args) => args.flatMap(of)
      case _ => Vector.empty
    def goals(t: Term): Vector[String] = t match
      case Term.Struct(n, args) if Solve.words(Key(n, args.size)) => args.flatMap(goals)
      case Term.Struct(_, args) => args.flatMap(of)
      case _ => Vector.empty
    rules.clauses.flatMap(c => c.head.args.flatMap(of) ++ goals(c.body)).distinct.sorted

  def of(rules: Rules): Vector[Function] =
    val all = names(rules)
    val solvers = rules.solvers.toVector.sortBy(_._1.toString).map((k, d) =>
      val places = d.sign match
        case Term.Struct("solver", Vector(Term.Struct(_, args), _)) => args.collect {
          case Term.Struct(":", Vector(Term.Struct(n, _), Term.Text(u))) => n -> s"a number with its unit, as 5 $u" }
        case _ => Vector.empty
      Function(k, d.from.fold("Computes the one value left out.")(s => s"${s.quote}. Computes the one value left out."),
        places, Vector.empty))
    val asked = rules.clauses.map(_.key).distinct.map { k =>
      val cs = rules.byKey(k)
      val known = cs.filter(_.body == Term.atom("true")).map(_.head).take(3)
      Function(k, (cs.flatMap(_.from).map(_.quote).distinct.take(2).mkString(". ") +
        (if known.isEmpty then "" else s". Known: ${known.mkString(", ")}")).stripPrefix(". ") +
        ". Leave out what is to be found.",
        Vector.tabulate(k.arity)(i => (if k.arity == 1 then "who" else s"arg${i + 1}") -> "a name"), all) }
    solvers ++ asked

  /** what a model is told of an answer: what it is, what it rests on, and that an unknown is not a no */
  def said(goal: Term, a: Answers): String =
    def way(w: Answer) = (if w.values.isEmpty then "yes" else w.values.map((n, v) =>
      s"${n.toLowerCase} = ${v match { case Term.Num(q) => shown(q); case t => t.toString }}").mkString(", ")) +
      (if w.because.isEmpty then "" else s" (${w.because.map(b => s"${b.kind}: ${b.what}").mkString("; ")})")
    a.verdict match
      case Verdict.No => s"no: $goal does not hold"
      case Verdict.Unknown => s"not known: ${a.open.mkString("; ")}"
      case _ => a.ways.take(20).map(way).mkString("\n")
  private def shown(q: okay.calc.Quantity) = Term.show(q).replace("[", " ").replace("]", "")

  private val rule = "Answer by the functions, which hold what a book says. Never compute or recall yourself: " +
    "call a function, then say its answer in one short sentence, with the unit. If the functions say no or " +
    "not known, or none of them fits, say so."

  /** THE MODEL RUNS THE PROGRAM: it writes a call, the program answers, it goes on, `turns` at most */
  def converse[R[_]](program: Package, question: String, turns: Int = 6)(
      using In[Llm, R]): (String, Vector[String]) ! R =
    val functions = of(program.rules)
    def msg(role: String, text: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(text))
    def go(messages: Vector[Json], left: Int, log: Vector[String]): (String, Vector[String]) ! R =
      Llm.complete[R](Ask(messages, tools = functions.map(_.json), maxTokens = 300,
        sampling = Sampling(temperature = Some(0.0)))).flatMap { f =>
        if f.reply.toolCalls.isEmpty || left == 0 then pure[(String, Vector[String]), R]((f.reply.content.trim, log))
        else
          val done = f.reply.toolCalls.map { c =>
            val goal = functions.find(_.key.name == c.name).toRight(s"no function ${c.name}")
              .flatMap(_.goal(c.arguments))
            (c, goal.fold(identity, g => said(g, program.answer(g))), goal.fold(_ => c.name, _.toString)) }
          val calls = Json.obj("role" -> Json.Str("assistant"), "content" -> Json.Str(f.reply.content),
            "tool_calls" -> Json.Arr(done.zipWithIndex.map { case ((c, _, _), i) => Json.obj(
              "id" -> Json.Str(s"call_${log.size + i}"), "type" -> Json.Str("function"), "function" -> Json.obj(
                "name" -> Json.Str(c.name), "arguments" -> c.arguments)) }))
          val replies = done.zipWithIndex.map { case ((_, text, _), i) => Json.obj("role" -> Json.Str("tool"),
            "tool_call_id" -> Json.Str(s"call_${log.size + i}"), "content" -> Json.Str(text)) }
          go((messages :+ calls) ++ replies, left - 1, log ++ done.map((_, text, g) => s"$g  =>  $text")) }
    go(Vector(msg("system", rule), msg("user", question)), turns, Vector.empty)
