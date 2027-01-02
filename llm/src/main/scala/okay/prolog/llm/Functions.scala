package okay.prolog.llm

import okay.effects.json.Json
import okay.llm.{Ask, Llm, Sampling}
import okay.prolog.*
import okay.scala3.*
import okay.scala3.std.State

/** A PROGRAM TO BE ASKED: its text, and who answers its goals (`qwen.Package` by weights where it can) */
trait Program:
  def rules: Rules
  /** what is asked of the world on the way is answered by `world` */
  def ask[R[_]](goal: Term)(world: Worlds.Handles[R]): Answers ! R
object Program:
  /** answered by the solver alone */
  def apply(text: Rules): Program = new Program:
    val rules = text
    def ask[R[_]](goal: Term)(world: Worlds.Handles[R]) = Solve.ask[R](rules, goal)(Worlds.all[R](world))

/** what a model may call, and the goal its call is */
trait Function:
  def key: Key
  def json: Json
  def goal(arguments: Json): Either[String, Term]

/** `find` AS A FUNCTION: the asked and the known are chosen among the quantities the laws speak of */
final case class Finding(quantities: Vector[String]) extends Function:
  val key: Key = Key("find", 3)
  def json: Json =
    val name = Json.obj("type" -> Json.Str("string"), "enum" -> Json.Arr(quantities.map(Json.Str(_))))
    Json.obj("type" -> Json.Str("function"), "function" -> Json.obj("name" -> Json.Str("find"),
      "description" -> Json.Str("Finds a quantity from those known, by as many of the laws as it takes. " +
        "Give every value the question tells."),
      "parameters" -> Json.obj("type" -> Json.Str("object"), "properties" -> Json.obj("target" -> name,
        "known" -> Json.obj("type" -> Json.Str("array"), "items" -> Json.obj("type" -> Json.Str("object"),
          "properties" -> Json.obj("name" -> name, "value" -> Json.obj("type" -> Json.Str("string"),
            "description" -> Json.Str("a number with its unit, as 5 kg"))),
          "required" -> Json.Arr(Vector(Json.Str("name"), Json.Str("value")))))),
        "required" -> Json.Arr(Vector(Json.Str("target"), Json.Str("known"))))))
  def goal(arguments: Json): Either[String, Term] =
    def quantity(n: String) = Either.cond(quantities.contains(n), Term.atom(n),
      s"no law speaks of '$n'; they speak of: ${quantities.mkString(", ")}")
    scala.util.Try {
      // some templates give a list as its text
      val known = arguments("known") match { case Json.Str(s) => Json.fromText(s); case other => other }
      (arguments("target").string, known.list.toVector.map(k => k("name").string -> (k("value") match
        case Json.Str(s) => s
        case other => other.render))) }.toEither.left.map(_ => "find wants target and known: [{name, value}]")
      .flatMap { (target, known) => for
          t <- quantity(target)
          // the asked quantity at another moment is not the asked one
          ks <- known.filter(_._1 != target).foldLeft[Either[String, Vector[Term]]](Right(Vector.empty))((acc, k) => for
            all <- acc
            n <- quantity(k._1)
            q <- okay.calc.Quantity.parse(k._2).toRight(s"'${k._2}' is not a number with its unit")
          yield all :+ Term.of("=", n, Term.Num(q)))
        yield Term.of("find", t, Term.list(ks), Term.Var("Value", 0)) }

/** A PREDICATE AS A FUNCTION a model may call: its places by name; one left out is what is asked for. A name is chosen
 * among the program's: one it does not have is refused, for "no" would be a false answer to it */
final case class Predicate(key: Key, about: String, places: Vector[(String, String)], names: Vector[String])
    extends Function:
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

/** what is said to the person: `own`, the model's words and not the program's; `log`, the goals asked and answered */
final case class Spoken(text: String, log: Vector[String], own: Boolean)

/** WHAT THE LAWS TOLD, in the program's own words: no word of it is a model's.
 * `unused`: what the question tells and no step has used: a well of a told depth answered as one without end shows
 * here. `idle`: the values of ways that leave out more of what is told than the way that is the answer */
final case class Told(reading: Exam.Reading, answers: Answers, unused: Vector[String] = Vector.empty,
    idle: Vector[String] = Vector.empty):
  val name: String = reading.target.replace('_', ' ')
  val values: Vector[String] =
    answers.ways.map(_.values("Value")).collect { case Term.Num(q) => Functions.written(q) }.distinct
  /** why no more is told */
  def open: Vector[String] = answers.open ++ reading.unread.map(u => s"$u, which could not be read") ++
    reading.several.map(u => s"$u, values of more than one thing")
  /** "how much does it lose": a change with a minus, said as the loss it is */
  def less: String = values match
    case Vector(v) if name.startsWith("change in ") && v.startsWith("-") =>
      s", that is ${v.drop(1)} less than at the beginning"
    // "how strong is the force that stops it": its size, and that it is against
    case Vector(v) if v.startsWith("-") && Set("force", "acceleration", "velocity", "momentum")(name.split(' ').last) =>
      s", that is ${v.drop(1)} against the direction counted as positive"
    case _ => ""
  /** the answer alone */
  def sentence: String = values match
    case Vector() => s"The program does not tell the $name: ${open.mkString("; ")}"
    case Vector(v) => s"The $name is $v$less."
    case more => s"The program gives more than one value for the $name: ${more.mkString(", ")}."

  /** WHY, for a person: of each value its steps, what was taken to be so, and the book's words */
  def why(titles: Told.Titles = Told.english): String = (if unused.isEmpty then "" else
    s"${titles.unused} ${unused.map(_.replace('_', ' ')).mkString(", ")}\n\n") +
    (if idle.isEmpty then "" else s"${titles.idle} ${idle.mkString(", ")}\n\n") +
    answers.ways.map { w =>
    val value = w.values.get("Value").collect { case Term.Num(q) if values.size > 1 =>
      s"**$name = ${Functions.written(q)}**\n\n" }.getOrElse("")
    def list(title: String, all: Vector[String]) =
      if all.isEmpty then "" else s"$title\n${all.map("- " + _).mkString("\n")}\n\n"
    // that a law holds here is said by the law's own words below; other conditions are said as they are
    val (laws, taken) = w.because.filter(_.kind == "said").map(b => Told.condition(b.what))
      .partition(_.startsWith("the law "))
    val rounded = w.because.filter(_.kind == "rounded").map(_.what)
    val book = w.quotes.filter(q => q.kind == "stated" || q.kind == "proved")
      .map(q => s"“${q.quote}”${if q.book.isEmpty then "" else s" (${q.book})"}")
    value + list(titles.steps, w.steps.map(s => Told.plain(Functions.step(s)))) + list(titles.taken, taken ++ rounded ++
      Option.when(laws.nonEmpty)(titles.laws)) + list(titles.book, book.distinct)
  }.mkString.trim

object Told:
  /** the words around the reasons; the reasons themselves are the program's and the book's, in their language */
  final case class Titles(steps: String, taken: String, laws: String, book: String, unused: String,
      idle: String)
  val english: Titles = Titles("Steps:", "Taken to be so:", "the laws below apply to what happens", "The book:",
    "Told in the question and not used:", "Not taken, for it uses less of what the question tells:")
  val russian: Titles = Titles("Шаги:", "Принято, что:", "законы ниже действуют в этом случае", "Книга:",
    "Сказано в вопросе и не использовано:", "Не принято, ибо использует меньше сказанного в вопросе:")
  val ukrainian: Titles = Titles("Кроки:", "Прийнято, що:", "закони нижче діють у цьому випадку", "Книга:",
    "Сказано в питанні й не використано:", "Не прийнято, бо використовує менше сказаного в питанні:")
  def titles(question: String): Titles =
    if question.exists("іїєґІЇЄҐ".contains(_)) then ukrainian
    else if question.exists(c => c >= 'а' && c <= 'я') then russian else english

  private val holds = "holds\\(\"(.*)\"\\)".r
  /** of a law with a condition of its own, that condition: the law stands below by the book's words */
  private def condition(what: String) =
    val said = what match { case holds(c) => c; case other => other }
    said.indexOf(Joined.onlyIf) match
      case at if at >= 0 && said.startsWith(Joined.ofLaw) => said.drop(at + Joined.onlyIf.length)
      case _ => said
  private val unit = "([0-9])\\[([^\\]]*)\\]".r
  /** `4[m/s]` of the language, as people write it */
  private def plain(step: String) =
    unit.replaceAllIn(step, m => s"${m.group(1)} ${java.util.regex.Matcher.quoteReplacement(m.group(2))}")

  /** THE ANSWER IN THE QUESTION'S LANGUAGE, one sentence of the model. It counts only if it has the value found and no
   * number that neither the value nor the question has; the program's own sentence stands beside it anyway */
  def inWords[R[_]](told: Told, question: String)(using In[Llm, R]): Option[String] ! R = told.values match
    case Vector(value) =>
      val text = s"A question: $question\n\nIts answer was computed: ${told.name} = $value${told.less}. Tell it to " +
        "the one who asked in one short sentence, in the language of the question. Keep the number as it is; " +
        "add nothing."
      Llm.complete[R](Reader.say(text, 120)).map { f =>
        val said = f.reply.content.trim
        def numbers(s: String) = number.findAllIn(s).map(_.replace(',', '.')).toSet
        val found = numbers(value)
        Option.when(!said.contains('\n') && found.subsetOf(numbers(said)) &&
          numbers(said).subsetOf(found ++ numbers(question)))(said) }
    case _ => pure(None)
  private val number = "[0-9]+([.,][0-9]+)?".r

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
      Predicate(k, d.from.fold("Computes the one value left out.")(s =>
          s"${s.quote}. Computes the one value left out."),
        places, Vector.empty))
    val asked = rules.clauses.map(_.key).distinct.map { k =>
      val cs = rules.byKey(k)
      val known = cs.filter(_.body == Term.atom("true")).map(_.head).take(3)
      Predicate(k, (cs.flatMap(_.from).map(_.quote).distinct.take(2).mkString(". ") +
        (if known.isEmpty then "" else s". Known: ${known.mkString(", ")}")).stripPrefix(". ") +
        ". Leave out what is to be found.",
        Vector.tabulate(k.arity)(i => (if k.arity == 1 then "who" else s"arg${i + 1}") -> "a name"), all) }
    val quantities = Exam.names(rules)
    // several laws are asked through `find` alone: offered one by one, a model plans, and computes, by itself
    val some = laws(rules)
    if some.size < 2 then solvers ++ asked
    else Finding(quantities) +: (solvers.filterNot(f => some(f.key)) ++ asked)

  /** what a model is told of an answer: what it is, what it rests on, and that an unknown is not a no */
  def said(goal: Term, a: Answers): String =
    def way(w: Answer) = (if w.values.isEmpty then "yes" else w.values.map((n, v) =>
      s"${n.toLowerCase} = ${v match { case Term.Num(q) => written(q); case t => t.toString }}").mkString(", ")) +
      (if w.because.isEmpty then "" else s" (${w.because.map(b => s"${b.kind}: ${b.what}").mkString("; ")})")
    a.verdict match
      case Verdict.No => s"no: $goal does not hold"
      case Verdict.Unknown => s"not known: ${a.open.mkString("; ")}"
      case _ => a.ways.take(20).map(way).mkString("\n")
  /** exact, as the language has it */
  private[llm] def shown(q: okay.calc.Quantity) = Term.show(q).replace("[", " ").replace("]", "")
  /** for a person: a number that is short stays as it is, another is told to six digits, a very great or small one
   * with a power of ten */
  private[llm] def written(q: okay.calc.Quantity): String =
    val exact = shown(q)
    val number = exact.takeWhile(_ != ' ')
    if number.count(_.isDigit) <= 9 && !number.contains('/') then exact else digits(q) + exact.drop(number.length)
  private def digits(q: okay.calc.Quantity): String =
    val r = java.math.BigDecimal(q.value.n.bigInteger)
      .divide(java.math.BigDecimal(q.value.d.bigInteger), java.math.MathContext(6)).stripTrailingZeros
    val power = r.precision - r.scale - 1
    if r.signum == 0 || (power >= -4 && power < 9) then r.toPlainString
    else s"${r.movePointLeft(power).stripTrailingZeros.toPlainString}*10^$power"
  private val long = "(-?[0-9]+(?:\\.[0-9]+)?(?:/[0-9]+)?)\\[".r
  /** a step of the program with its numbers written so */
  private[llm] def step(s: String): String = long.replaceAllIn(s, m =>
    val number = m.group(1)
    java.util.regex.Matcher.quoteReplacement(
      (if number.count(_.isDigit) <= 9 && !number.contains('/') then number else
        val Array(n, d) = (number + "/1").split("/").take(2)
        digits(okay.calc.Quantity.parse(n).map(x => x.copy(value = x.value / okay.calc.Rational.parse(d).get)).get)) +
        "["))

  private val rule = "Answer by the functions, which hold what a book says. Never compute or recall yourself: " +
    "call a function, then say its answer in one short sentence, with the unit. If the functions say no or " +
    "not known, or none of them fits, say so."

  /** A QUESTION ASKED OF A PROGRAM: by its laws; what they do not speak of is left to `converse` */
  def ask[R[_]](program: Program, question: String)(using In[Llm, R]): Spoken ! R =
    byLaws[R](program, question).flatMap {
      case Some(t) => pure(Spoken(t.sentence, Vector(s"${t.reading.goal}  =>  ${said(t.reading.goal, t.answers)}"),
        false))
      case None => converse(program, question) }

  /** A QUESTION OF A PROGRAM OF SEVERAL LAWS: first read into `find` by a schema, what is asked and what is known,
   * chosen among the quantities; then found, its conditions put to the model with the question. None: the program has
   * no laws to join, or they do not speak of what is asked */
  def byLaws[R[_]](program: Program, question: String)(using In[Llm, R]): Option[Told] ! R =
    val names = Exam.names(program.rules)
    if !joins(program.rules) then pure(None)
    else Exam.read[R](names, question, Exam.fitting(program.rules.joined.quantities)).flatMap(r =>
      if r.target == "none" then pure(None)
      else found[R](program, question, r).flatMap(t => if t.values.nonEmpty then pure(Some(t)) else
        near[R](program.rules, question, r).flatMap(again =>
          if again == r then pure(Some(t)) else found[R](program, question, again).map(u =>
            Some(if u.values.isEmpty then t else u)))))

  /** ONE TAKEN FOR ANOTHER NEAR IT, `probability_of_finding` asked for `probability_of_passing`, `orbit_number` told
   * for `level_number`: where nothing is found, it is chosen again among those of one measure and one word, the asked
   * one by the first, a told one by the last and only of those that laws of the asked one speak of */
  private def near[R[_]](rules: Rules, question: String, r: Exam.Reading)(using In[Llm, R]): Exam.Reading ! R =
    val dims = rules.joined.quantities.toMap
    val names = Exam.names(rules)
    val laws = rules.solvers.toVector.sortBy(_._1.toString).map(_._2.solver.places.map(_._1))
    def alike(x: String, by: String => Option[String]) =
      names.filter(n => by(n).nonEmpty && by(n) == by(x) && dims.get(n) == dims.get(x))
    def first(n: String) = Option(n.indexOf("_of_")).filter(_ > 0).map(n.take)
    def last(n: String) = Option(n.lastIndexOf('_')).filter(_ > 0).map(n.drop)
    def asked(x: String, which: String, some: Vector[String]): String ! R = if some.size < 2 then pure(x) else
      def said(n: String) = n.replace('_', ' ')
      def by(n: String) =
        laws.filter(_.contains(n)).map(_.filter(_ != n).map(said).mkString(", ")).distinct.take(3)
      val none = "none of them"
      val schema = "{\"type\":\"object\",\"properties\":{\"which\":{\"enum\":[" +
        (some.map(said) :+ none).map(Json.Str(_).render).mkString(",") +
        "]}},\"required\":[\"which\"],\"additionalProperties\":false}"
      val text = s"A question: $question\n\n$which\n" + some.map(n =>
          s"- ${said(n)}${if by(n).isEmpty then "" else by(n).mkString(" (goes with: ", "; ", ")")}").mkString("\n") +
        s"\n- $none\nDo not solve the question. Reply as {\"which\":\"…\"}, the name alone."
      Llm.complete[R](Reader.held(Reader.say(text, 100), "near", schema)).map(f =>
        scala.util.Try(Json.fromText(f.reply.content)("which").string).toOption
          .flatMap(w => some.find(said(_) == w)).getOrElse(x))
    asked(r.target, "Which of these does it ask for?", alike(r.target, first)).flatMap { target =>
      val spoken = laws.filter(_.contains(target)).flatten.toSet
      r.known.toVector.sortBy(_._1).filterNot((x, _) => x == target || spoken(x))
        .foldLeft(pure[Exam.Reading, R](r.copy(target = target, known = r.known - target))) { case (acc, (x, q)) =>
          acc.flatMap { now =>
            val others = alike(x, last).filter(y => y != x && y != target && spoken(y) && !now.known.contains(y))
            asked(x, s"Which of these does it tell to be ${shown(q)}?", if others.isEmpty then others else x +: others)
              .map(y => now.copy(known = (now.known - x).updated(y, q))) } } }

  /** WHAT IS TOLD IN THE MEASURE OF ANOTHER QUANTITY, "after 3 half lives", is that many of it. If the other is not
   * told, two different values are put for it: what comes out the same of both does not depend on it, and is the
   * answer; what does not is not known. The conditions are those of one question, and are asked once */
  private def found[R[_]](program: Program, question: String, r: Exam.Reading)(using In[Llm, R]): Told ! R =
    type Asking[X] = (R + State % Exam.Told)[X]
    State.run[Exam.Told, Asking, R, Told](Map.empty)(tried[Asking](program, question, r)).map(_._2)
  private def tried[R[_]](program: Program, question: String, r: Exam.Reading)(using
      In[Llm, R], In[State % Exam.Told, R]): Told ! R =
    def ask(r: Exam.Reading) = program.ask[R](r.goal)(Exam.once[R](question,
      r.known.filter(_._2.value.isZero).keySet)).map(weighed(program.rules, r, _))
    def put(r: Exam.Reading) = r.copy(known = r.known ++ r.counts.flatMap { case (n, (k, of)) =>
      r.known.get(of).map(q => n -> q.copy(value = q.value * k)) })
    val dims = program.rules.joined.quantities.toMap
    val open = r.counts.values.map(_._2).toVector.distinct.sorted.filterNot(r.known.contains).filter(dims.contains)
    if open.isEmpty then ask(put(r)) else
      def at(v: Int) = ask(put(r.copy(known = r.known ++ open.map(n =>
        n -> okay.calc.Quantity(okay.calc.Rational(BigInt(v)), dims(n))))))
      at(1).flatMap(one => at(3).map { other =>
        def value(w: Answer) = w.values.get("Value").collect { case Term.Num(q) => q }
        val same = one.answers.ways.filter(w => value(w).exists(a =>
          other.answers.ways.flatMap(value).exists(Joined.near(a, _))))
        val why = open.map(n => s"$n is not told")
        one.copy(reading = r, answers = Answers(same.map(w => w.copy(steps =
          open.map(n => s"$n may be any: the answer is the same") ++
            w.steps.filterNot(s => open.exists(s.startsWith)))),
          if same.isEmpty then (one.answers.open ++ why).distinct else one.answers.open),
          idle = if same.isEmpty then Vector.empty else one.idle) })

  /** A QUESTION TELLS WHAT MATTERS: a way that uses all another one does, and more of what is told, is the answer, and
   * the other is said aside: a well of a told depth is not one without end. Ways that use different things are equal */
  private def weighed(rules: Rules, r: Exam.Reading, a: Answers): Told =
    def uses(w: Answer): Set[String] =
      val by = w.steps.flatMap(_.split(" by ").lift(1)).toSet
      val spoken = rules.solvers.toVector.filter(d => by(d._1.name)).map(_._2.term.toString) ++ w.steps
      r.known.keySet.filter(n => spoken.exists(s"\\b$n\\b".r.findFirstIn(_).nonEmpty))
    val ways = a.ways.map(w => w -> uses(w))
    val (best, less) = ways.partition((_, u) => !ways.exists((_, v) => u.subsetOf(v) && u != v))
    val told = Told(r, a.copy(ways = best.map(_._1)))
    val aside = Told(r, a.copy(ways = less.map(_._1))).values.filterNot(told.values.contains)
    told.copy(unused = if best.isEmpty then Vector.empty else (r.known.keySet -- best.flatMap(_._2)).toVector.sorted,
      idle = aside)

  /** whether there are laws to join: then `byLaws` reads the question */
  def joins(rules: Rules): Boolean = laws(rules).size >= 2
  private def laws(rules: Rules): Set[Key] = rules.solvers.filter(_._2.solver.isInstanceOf[Formula]).keySet

  private final case class Done(name: String, arguments: Json, reply: String, goal: String, told: Boolean)
  private val word = """[\p{L}\p{N}]+([.,][0-9]+)?""".r
  /** WHETHER THE PROGRAM SAID IT: something it told is in the answer, and no number is there which neither it nor the
   * question has. A call that had nothing to do with the answer does not make it the program's */
  def told(text: String, question: String, replies: Vector[String]): Boolean =
    def words(s: String) = word.findAllIn(s.toLowerCase.replace('_', ' ')).toSet
    val (answer, asked, by) = (words(text), words(question), replies.flatMap(words).toSet)
    replies.nonEmpty && answer.filter(_.head.isDigit).forall(n => by(n) || asked(n)) &&
      (answer.intersect(by) -- asked).nonEmpty

  /** THE MODEL RUNS THE PROGRAM: it writes a call, the program answers, it goes on, `turns` at most. What the program
   * asks of the world on its way, the same model answers: a condition by the question's words */
  def converse[R[_]](program: Program, question: String, turns: Int = 6)(
      using In[Llm, R]): Spoken ! R =
    val functions = of(program.rules)
    val world: Worlds.Handles[R] = Reader.holds[R](question).orElse(Reader.world[R])
    def msg(role: String, text: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(text))
    def go(messages: Vector[Json], left: Int, log: Vector[String], sent: Boolean,
        replies: Vector[String]): Spoken ! R =
      Llm.complete[R](Ask(messages, tools = functions.map(_.json), maxTokens = 300,
        sampling = Sampling(temperature = Some(0.0)))).flatMap { f =>
        // its own words are no answer of the program: once it is sent back
        if f.reply.toolCalls.isEmpty && log.isEmpty && !sent then
          val back = "You have not asked the functions. Call the one that fits; if none does, say so."
          go(messages :+ msg("assistant", f.reply.content) :+ msg("user", back), left, log,
            true, replies)
        else if f.reply.toolCalls.isEmpty || left == 0 then
          val text = f.reply.content.trim
          pure[Spoken, R](Spoken(text, log, !told(text, question, replies)))
        else
          val asked = f.reply.toolCalls.toVector.foldLeft(pure[Vector[Done], R](Vector.empty))((acc, c) =>
            acc.flatMap(all => {
              // one name may be of several predicates: the one the call fits
              val tried = functions.filter(_.key.name == c.name).map(_.goal(c.arguments))
              tried.find(_.isRight).orElse(tried.headOption).getOrElse(Left(s"no function ${c.name}"))
            } match
              case Left(why) => pure(all :+ Done(c.name, c.arguments, why, c.name, false))
              case Right(g) => program.ask[R](g)(world).map(a =>
                all :+ Done(c.name, c.arguments, said(g, a), g.toString,
                  a.verdict != Verdict.Unknown))))
          asked.flatMap { done =>
            val calls = Json.obj("role" -> Json.Str("assistant"), "content" -> Json.Str(f.reply.content),
              "tool_calls" -> Json.Arr(done.zipWithIndex.map((d, i) => Json.obj(
                "id" -> Json.Str(s"call_${log.size + i}"), "type" -> Json.Str("function"), "function" -> Json.obj(
                  "name" -> Json.Str(d.name), "arguments" -> d.arguments)))))
            val back = done.zipWithIndex.map((d, i) => Json.obj("role" -> Json.Str("tool"),
              "tool_call_id" -> Json.Str(s"call_${log.size + i}"), "content" -> Json.Str(d.reply)))
            go((messages :+ calls) ++ back, left - 1, log ++ done.map(d => s"${d.goal}  =>  ${d.reply}"),
              sent, replies ++ done.filter(_.told).map(_.reply)) } }
    go(Vector(msg("system", rule), msg("user", question)), turns, Vector.empty, false, Vector.empty)
