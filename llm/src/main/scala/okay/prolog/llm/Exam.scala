package okay.prolog.llm

import okay.calc.Quantity
import okay.effects.json.Json
import okay.llm.Llm
import okay.prolog.*
import okay.scala3.*
import okay.scala3.std.State
import scala.util.chaining.scalaUtilChainingOps

/** TWO BOOKS JOINED AND EXAMINED: the names of one put to those of the other, and questions run on each book and on
 * both */
object Exam:
  /** TWO BOOKS AS ONE PROGRAM: made ready (`Joined.ready`), and what is one quantity said by `same`. For each
   * name the model chooses among all it could be. `same` counts if each of
   * the two was chosen for the other, for nothing checks it later; what only one side says has a condition, asked at
   * each use */
  def join[R[_]](books: Rules, said: String => Unit)(using In[Llm, R]): Rules ! R =
    val r = books.copy(same = (books.same ++ Joined.sizes(books)).distinct)
    def words(name: String) = r.solvers.values.filter(_.term.toString.contains(s"$name:"))
      .flatMap(d => d.from.map(s => s"\"${s.quote}\"")).toVector.distinct.take(2).mkString("; ")
    def list(key: String, names: Vector[String]) = s"\"$key\":{\"type\":\"array\",\"items\":{\"enum\":[" +
      names.map(n => s"\"$n\"").mkString(",") + "]}}"
    Joined.candidates(r).foldLeft(pure[Vector[(String, String, String, String)],
        R](Vector.empty)) { case (acc, (x, ys)) =>
      acc.flatMap { got =>
        val question = s"The quantity `$x` of a physics book: ${words(x)}\n\n" +
          "Other names, measured in the same unit:\n" +
          ys.map(y => s"- `$y`: ${words(y)}").mkString("\n") +
          s"\n\nWhich of them are `$x` in other words? `same`: only another name of the very same quantity. " +
          "`if`: another " +
          s"quantity, but what the one is counts as the other under a condition " +
          "(the water in a jug is the water poured out, " +
          "if it was full at first and is empty now; the money paid is the price, if nothing was taken off). " +
          "A common unit alone is no reason. `why` says the condition: if what.\n" +
          "Reply as {\"why\":\"…\",\"same\":[],\"if\":[]}, `why` in a few words."
        val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"}," + list("same", ys) + "," +
          list("if", ys) + "},\"required\":[\"why\",\"same\",\"if\"],\"additionalProperties\":false}"
        Llm.complete[R](Reader.held(Reader.say(question, 400), "names", schema)).map { f =>
          val j = Json.fromText(f.reply.content)
          def of(k: String) = j(k).list.toVector.map(_.string)
          said(s"$x: same ${of("same").mkString(", ")}; if ${of("if").mkString(", ")} (${j("why").string})")
          got ++ of("same").map((x, _, "same", j("why").string)) ++
            of("if").filterNot(of("same").contains).map((x, _, "if", j("why").string)) } } }
      .map { all =>
        val by = all.map((x, y, k, why) => (x, y) -> (k, why)).toMap
        // whichever of two says that they are the very same, what a law tells apart from it is another
        def sure(x: String, y: String) = Vector((x, y), (y, x)).exists(by.get(_).exists(_._1 == "same"))
        def rival(x: String, y: String) = !sure(x, y) && by.keys.exists((a, b) =>
          (a == x || b == x) && sure(a, b) && Joined.told(r, y, if a == x then b else a))
        val same = by.toVector.filterNot { case ((x, y), _) => rival(x, y) || rival(y, x) }
          .sortBy(_._1).collect { case ((x, y), (k, why)) if x < y || !by.contains((y, x)) =>
          val k2 = by.get((y, x)).fold("none")(_._1)
          val kind = if k == "same" && k2 == "same" then "same" else "if"
          if kind == "same" then Same(x, y, None, Some(Source("said", s"$x is $y: $why")))
          else Same(x, y, Some(Joined.holds(Joined.one(x, y))), None) }
        (same, rival) }
      .flatMap((same, rival) => settled(r.copy(same = r.same ++ same), said).map(Joined.ready).map(j =>
        j.copy(same = j.same.filterNot(s => s.when.nonEmpty && (rival(s.a, s.b) || rival(s.b, s.a))))))

  /** names that cannot all be one quantity, for a law tells two of them apart: the model says which `same` is false,
   * until the laws agree with all that are left */
  private def settled[R[_]](r: Rules, said: String => Unit)(using In[Llm, R]): Rules ! R =
    Joined.contradiction(r) match
      case None => pure(r)
      case Some(path) =>
        val names = path.flatMap(s => Vector(s.a, s.b)).toSet
        val laws = r.solvers.values.toVector.filter(d => d.solver match
          case f: Formula => names.count(n => f.places.exists(_._1 == n)) > 1
          case _ => false)
          .map(d => s"- ${d.solver match { case f: Formula => s"${f.left} = ${f.right}"; case _ => "" }}" +
            d.from.fold("")(s => s" (\"${s.quote}\")"))
        val text = s"Laws of a physics book:\n${laws.mkString("\n")}\n\nThese names were taken for one quantity:\n" +
          path.zipWithIndex.map((s, i) => s"${i + 1}. `${s.a}` is `${s.b}`").mkString("\n") +
          "\n\nThey cannot all be right: the laws tell two of these quantities apart. Which one is false? A length " +
          "is not the change of it.\nReply as {\"why\":\"…\",\"false\":1}, `why` in a few words."
        val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"},\"false\":{\"enum\":[" +
          s"${(1 to path.size).mkString(",")}]}},\"required\":[\"why\",\"false\"],\"additionalProperties\":false}"
        Llm.complete[R](Reader.held(Reader.say(text, 300), "false", schema)).flatMap { f =>
          // a reply that cannot be read takes all of them away: no name is better than a false one
          val out = scala.util.Try(path(Json.fromText(f.reply.content)("false").render.toDouble.toInt - 1)).toOption
            .fold(path)(Vector(_))
          said(s"not the same: ${out.map(s => s"${s.a} and ${s.b}").mkString("; ")}")
          settled(r.copy(same = r.same.filterNot(out.contains)), said) }

  /** THE QUESTION ASKED OF THE PROGRAM by `find`; its conditions are put to the model with the question's words, each
   * once: `told` goes on to the next program asked the same */
  type Told = Map[Term, World.Reply]
  def answer(rules: Rules, reading: Reading, question: String, told: Told): (Told, Answers) ! Llm =
    type Asking[X] = (Llm + State % Told)[X]
    State.run[Told, Asking, Llm, Answers](told)(
      Solve.ask[Asking](rules, reading.goal)(Worlds.all[Asking](once[Asking](question, Set.empty))))
  /** a condition is asked of the model once, and its reply stands */
  private[llm] def once[R[_]](question: String, zeros: Set[String])(using In[Llm, R], In[State % Told, R]):
      Worlds.Handles[R] =
    case (goal @ Term.Struct("holds", _), because) => State.get[Told, R].flatMap(_.get(goal) match
      case Some(reply) => pure(reply)
      case None => Reader.holds[R](question, zeros)((goal, because)).flatMap(reply =>
        State.modify[Told, R](_.updated(goal, reply)).map(_ => reply)))

  /** a question read: what is asked and what is known, each a choice among the books' quantities; `unread`: values
   * whose number or unit could not be read, which are not known then, and are said; `counts`: values told in the
   * measure of another quantity, `3 half lives`: how many of which; `several`: what was told of two things by one name,
   * the masses of two bodies. None of them is the mass the laws speak of, so it is not known */
  final case class Reading(target: String, known: Map[String, Quantity], unread: Vector[String] = Vector.empty,
      counts: Map[String, (okay.calc.Rational, String)] = Map.empty, several: Vector[String] = Vector.empty):
    /** the reading as `read` is answered */
    def json: String = Json.obj("known" -> Json.Arr(known.toVector.sortBy(_._1).map((n, q) =>
      Json.obj("name" -> Json.Str(n), "value" -> Json.Str(Functions.shown(q))))), "target" -> Json.Str(target)).render
    def goal: Term = Term.of("find", Term.atom(target), Term.list(known.toVector.sortBy(_._1).map((n, q) =>
      Term.of("=", Term.atom(n), Term.Num(q)))), Term.Var("Value", 0))
  /** the quantities a question may give or ask for: a constant is told by nobody */
  def names(r: Rules): Vector[String] = r.joined.quantities.map(_._1).distinct
    .filterNot(r.constants.contains).filterNot(Joined.added(r))

  /** `fits`: the value as a quantity of that name is measured; ten metres a second are no distance */
  def read[R[_]](names: Vector[String], question: String, fits: (String, Quantity) => Option[Quantity] =
      (_, q) => Some(q))(using
      In[Llm, R]): Reading ! R =
    val quoted = (names :+ "none").map(n => s"\"$n\"").mkString(",")
    val schema = "{\"type\":\"object\",\"properties\":{\"known\":{\"type\":\"array\",\"items\":{\"type\":\"object\"," +
      s"\"properties\":{\"name\":{\"enum\":[$quoted]},\"value\":{\"type\":\"string\"}}," +
      "\"required\":[\"name\",\"value\"]," +
      s"\"additionalProperties\":false}},\"target\":{\"enum\":[$quoted]}},\"required\":[\"known\",\"target\"]," +
      "\"additionalProperties\":false}"
    def ask(more: String) = Llm.complete[R](Reader.held(Reader.say(asked(names, question) + more, 400), "reading",
      schema)).map(f => Json.fromText(f.reply.content))
    // a value the question tells and the reading leaves out is asked for, once, by its number
    ask("").flatMap { j =>
      val out = left(question, j)
      if out.isEmpty then pure[Json, R](j) else ask(s"\n\nA first reading was ${j.render}\nIt leaves out what the " +
        s"question tells with the number ${out.mkString(" and the number ")}. Read again: keep what is right, " +
        "and put that too under its name, or under `none` if it is of no name.").map(k =>
          if left(question, k).size < out.size && told(j).subsetOf(told(k)) then k else j) }.map { j =>
      val target = j("target").string
      // the asked quantity at another moment is not the asked one
      val told = j("known").list.toVector.filter(k => !Set("none", target)(k("name").string))
        .map(k => k("name").string -> k("value").string)
      val (known, unread) = told.partitionMap((n, v) =>
        value(v).flatMap(fits(n, _)).map(n -> _).toLeft(n -> v))
      // "after five half lives" put under `half_life`: that many of it is the one other thing so measured, the time
      def measure(n: String) = fits(n, Quantity(okay.calc.Rational(BigInt(0)), okay.calc.Dim.none)).map(_.dim)
        .filterNot(_.isNone)
      def other(n: String) = names.filter(m => m != n && m != target && !told.exists(_._1 == m) &&
        measure(n).nonEmpty && measure(m) == measure(n)) match
          case Vector(one) => Some(one)
          case _ => None
      val (counts, lost) = unread.partitionMap((n, v) =>
        counted(v, names.filterNot(_ == n)).map(n -> _)
          .orElse(counted(v, Vector(n)).flatMap(c => other(n).map(_ -> c))).toLeft(s"$n is '$v'"))
      // the last of two different values was taken: 2000 kg of two bodies that attract each other, and their weight
      val several = known.groupMap(_._1)(_._2).filter((_, qs) => qs.exists(!Joined.near(qs.head, _)))
      (Reading(target, known.toMap -- several.keys, lost, counts.toMap, several.toVector.sortBy(_._1).map((n, qs) =>
        s"$n is ${qs.distinct.map(Functions.shown).mkString(" and ")}")), told.toMap) }.flatMap { (r, told) =>
        // a zero that no number of the question is has to be in its words, unless it was another before or after:
        // what is thrown up at 7 m/s does stop
        def moves(x: String) = r.known.get(if x.startsWith(initial) then x.stripPrefix(initial) else s"$initial$x")
          .exists(!_.value.isZero)
        val zeros = if number.findAllIn(question).exists(n => BigDecimal(n.replace(',', '.')) == 0) then Vector.empty
          else r.known.filter(_._2.value.isZero).keys.toVector.sorted.filterNot(moves)
        zeros.foldLeft(pure[Reading, R](r))((acc, x) => acc.flatMap(r => nothing(x, question).map(yes =>
          if yes then r else r.copy(known = r.known - x)))).map(_ -> told) }.flatMap { (r, told) =>
        // one number of the question is not both the first and the last value, unless it does not change
        twice(r.known, told, question).foldLeft(pure[Reading, R](r))((acc, x) =>
          acc.flatMap(r => moment(r, x, question))) }.flatMap(highest(_, names.toSet, question))
      .map(alone(_, names.toSet)).flatMap(itself(_, question))
  /** whether the question tells in words that it is 0: "at rest", "stops". What those words say is a choice, and they
   * are to be the question's: "at a steady speed" was read as a speed of 0 */
  private def nothing[R[_]](x: String, question: String)(using In[Llm, R]): Boolean ! R =
    val name = x.replace('_', ' ')
    val none = s"there is no $name: something is at rest, begins from rest, stops, or gets none"
    val choices = Vector(none, s"the $name stays the same, and how great it is is not told",
      s"nothing is said of the $name")
    inWords(s"What do its words tell of the $name?", choices, question).map(_.contains(none))
  /** WHAT IS THROWN UP HAS NO VELOCITY WHERE IT IS HIGHEST: the question takes it for known, and the reading left
   * it out in two runs of three. That the highest place is asked for stands on words of the question too */
  private def highest[R[_]](r: Reading, names: Set[String], question: String)(using In[Llm, R]): Reading ! R =
    val (height, velocity) = ("height", "velocity")
    r.known.get(s"$initial$velocity").filter(v => !v.value.isZero && r.target == height && names(velocity) &&
      !r.known.contains(velocity) && !r.several.exists(_.startsWith(s"$velocity is "))).fold(pure[Reading, R](r)) { v =>
        val top = "the greatest one: it goes up by itself as far as it gets"
        inWords("Which height does it ask for?", Vector(top, "the height it is at after some time, or at some speed",
          "the height something else lifts it to, or another one"), question).map(w => if !w.contains(top) then r
            else r.copy(known = r.known.updated(velocity, v.copy(value = okay.calc.Rational(BigInt(0)))))) }
  /** WHAT IS ASKED FOR MAY BE IN NO LAW: `internal energy`, of which a book of mechanics does not speak, was taken for
   * its `total_energy`. Where the question puts another word before the one they share, it is asked whether the two
   * are one quantity */
  private def itself[R[_]](r: Reading, question: String)(using In[Llm, R]): Reading ! R =
    instead(r.target, question).fold(pure[Reading, R](r)) { spoken =>
      val name = r.target.replace('_', ' ').stripPrefix("change in ")
      val (same, another) = ("the same", "another")
      val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"},\"which\":{\"enum\":" +
        s"[\"$same\",\"$another\"]}},\"required\":[\"why\",\"which\"],\"additionalProperties\":false}"
      val text = s"A question: $question\n\nIt speaks of the $spoken. Is that the same quantity as the $name?\n" +
        s"- $same: two names of one quantity\n" +
        s"- $another: one can change while the other does not, or one is only a part of the other\n" +
        "Do not solve the question. Reply as {\"why\":\"…\",\"which\":\"…\"}: the reason in a few words, then " +
        s"`$same` or `$another`."
      Llm.complete[R](Reader.held(Reader.say(text, 200), "same", schema)).map(f =>
        if scala.util.Try(Json.fromText(f.reply.content)("which").string).toOption.contains(another)
        then r.copy(target = "none") else r) }
  /** `internal energy` of a question, for `change_in_total_energy`: the word that names the kind is there with another
   * word before it, and no word that tells the asked one from others of the kind is */
  def instead(target: String, question: String): Option[String] =
    val name = target.split('_').toVector
    val kind = name.takeWhile(_ != "of").lastOption.getOrElse("")
    val own = name.filterNot(w => w == kind || plainWords(w))
    val words = question.toLowerCase.split("[^\\p{L}]+").toVector
    if own.isEmpty || own.exists(words.contains) then None
    else words.zip(words.drop(1)).collectFirst {
      case (w, `kind`) if !plainWords(w) && !name.contains(w) => s"$w $kind" }
  private val plainWords = ("the a an its his her their this that what which of in is are how much many no and or to " +
    "by with for from at on as it own same some any all change initial final first second last new").split(' ').toSet
  /** a choice among `choices`, if the words it is made by are the question's */
  private def inWords[R[_]](asked: String, choices: Vector[String], question: String)(using
      In[Llm, R]): Option[String] ! R =
    def plain(s: String) = s.toLowerCase.split("[^\\p{L}\\p{N}]+").filter(_.nonEmpty).mkString(" ", " ", " ")
    val schema = "{\"type\":\"object\",\"properties\":{\"words\":{\"type\":\"string\"},\"which\":{\"enum\":[" +
      choices.map(Json.Str(_).render).mkString(",") +
      "]}},\"required\":[\"words\",\"which\"],\"additionalProperties\":false}"
    val text = s"A question: $question\n\n$asked\n" +
      s"${choices.map("- " + _).mkString("\n")}\nDo not solve the question. Reply as " +
      "{\"words\":\"…\",\"which\":\"…\"}: the words of the question that tell it, copied, and the words of one line."
    Llm.complete[R](Reader.held(Reader.say(text, 200), "nothing", schema)).map(f => scala.util.Try {
      val j = Json.fromText(f.reply.content)
      val words = plain(j("words").string)
      Some(j("which").string).filter(_ => !words.isBlank && plain(question).contains(words)) }.toOption.flatten)
  /** `3 half lives`: a number of another quantity, by its name */
  def counted(told: String, names: Vector[String]): Option[(okay.calc.Rational, String)] =
    def plain(s: String) = s.toLowerCase.split("[^a-z]+").toVector.filter(_.nonEmpty).map(w =>
      if w == "lives" then "life" else if w.length > 3 && !w.endsWith("ss") then w.stripSuffix("s") else w)
    val number = "\\s*([0-9]+(?:[.,][0-9]+)?|[a-z]+)[\\s*]+([^0-9]+)".r
    told.toLowerCase match
      case number(k, of) =>
        for
          n <- okay.calc.Rational.parse(k.replace(',', '.'))
            .orElse(Some(spoken.indexOf(k)).filter(_ > 0).map(i => okay.calc.Rational(BigInt(i))))
          name <- names.find(plain(_) == plain(of))
        yield n -> name
      case _ => None
  private val spoken = "zero one two three four five six seven eight nine ten".split(' ').toVector
  /** THE FIRST OF ONE IS IT: a book tells `first_pressure` from `second_pressure`, and a question of a gas in one state
   * is read by those names too. Where nothing second is spoken of, nor the same quantity twice, `first_pressure` is
   * the pressure. What is `initial_` is not so: it is the beginning of something that changes */
  def alone(r: Reading, names: Set[String]): Reading =
    val spoken = (r.known.keySet + r.target).filter(_ != "none")
    def plain(x: String) = Some(x.stripPrefix(first)).filter(y => y != x && names(y)).getOrElse(x)
    if spoken.exists(x => x.startsWith("second_") || x.startsWith("initial_") || x.startsWith("final_")) ||
      spoken.map(plain).size < spoken.size then r
    else r.copy(target = plain(r.target), known = r.known.map((n, q) => plain(n) -> q))
  private val first = "first_"
  private def told(j: Json): Set[(String, String)] =
    j("known").list.map(k => k("name").string -> k("value").string).filter(_._1 != "none").toSet
  /** the numbers of a question that no value of a reading has; of `9.11*10^-31` the first part tells it */
  def left(question: String, reading: Json): Vector[String] =
    def numbers(s: String) = power.replaceAllIn(s, "").pipe(number.findAllIn(_).toVector.map(_.replace(',', '.')))
    val put = reading("known").list.flatMap(k => numbers(k("value").string)).toSet
    numbers(question).distinct.filterNot(put)
  private val power = "\\s*[*·×]\\s*10\\s*\\^\\s*\\(?-?[0-9]+\\)?".r
  private val initial = "initial_"
  /** the quantities whose first and last value are one number that the question tells once */
  def twice(known: Map[String, Quantity], told: Map[String, String], question: String): Vector[String] =
    known.keys.toVector.sorted.filter(x => known.get(s"$initial$x").contains(known(x)) && !known(x).value.isZero &&
      number.findFirstIn(told(x)).exists(n => number.findAllIn(question).count(_ == n) == 1))
  private val number = "[0-9]+(?:[.,][0-9]+)?".r
  /** which of the two it is, a choice; what is not told is not known */
  private def moment[R[_]](r: Reading, x: String, question: String)(using In[Llm, R]): Reading ! R =
    val (first, name) = (s"$initial$x", x.replace('_', ' '))
    val zero = r.known(x).copy(value = okay.calc.Rational(BigInt(0)))
    val choices = Vector[(String, Map[String, Quantity] => Map[String, Quantity])](
      s"the first, and the last $name is 0: it stops" -> (_.updated(x, zero)),
      s"the last, and the first $name is 0: it was at rest" -> (_.updated(first, zero)),
      s"the first, and the last $name is not told" -> (_ - x),
      s"the last, and the first $name is not told" -> (_ - first),
      s"both: the $name does not change" -> identity)
    val schema = "{\"type\":\"object\",\"properties\":{\"which\":{\"enum\":[" +
      choices.map((c, _) => Json.Str(c).render).mkString(",") +
      "]}},\"required\":[\"which\"],\"additionalProperties\":false}"
    val text = s"A question: $question\n\nIt tells the $name ${Functions.shown(r.known(x))} once. Which $name " +
      "is that: the one something has at first, or the one it has at last, when what is told is over?\n" +
      s"${choices.map((c, _) => s"- $c").mkString("\n")}\n" +
      "Do not solve the question. Reply as {\"which\":\"…\"}, the words of one line."
    Llm.complete[R](Reader.held(Reader.say(text, 100), "moment", schema)).map(f =>
      scala.util.Try(Json.fromText(f.reply.content)("which").string).toOption.flatMap(w => choices.find(_._1 == w))
        .fold(r)((_, put) => r.copy(known = put(r.known))))
  /** as the laws of a program measure it; a name they do not speak of may be anything */
  def fitting(quantities: Vector[(String, okay.calc.Dim)]): (String, Quantity) => Option[Quantity] =
    val dims = quantities.groupMap(_._1)(_._2)
    // nothing is nothing in any unit: "initial velocity 0"
    (n, q) => dims.get(n).fold(Some(q))(ds =>
      if q.value.isZero && q.dim.isNone then ds.headOption.map(d => q.copy(dim = d))
      else Option.when(ds.contains(q.dim))(q))

  /** a number with its unit as the question's language writes it: `1000 Вт`, `9,8 м/с²`, `40 kg·s⁻²`, `12 секунд` */
  def value(told: String): Option[Quantity] =
    // `0 m/s (starts from rest)`: the remark is no value
    val said = told.replaceAll("\\s+\\([^)]*[A-Za-z]{2}[^)]*\\)\\s*$", "")
    // `0.001 per second`, `5 metres per second`
    val latin = raised.replaceAllIn(letters.replaceAllIn(said.replaceAll("\\s+per\\s+", "/"),
        m => units.getOrElse(m.matched, m.matched)),
        m => "^" + m.matched.map(c => "-0123456789"("⁻⁰¹²³⁴⁵⁶⁷⁸⁹".indexOf(c))))
      .replace('·', '*').replace('⋅', '*').replace('×', '*').replaceAll("([0-9]),([0-9])", "$1.$2")
    // `1.67*10^-27 kg`, `3·10⁸ m/s`, `3e8 m/s`: written out, so no digit is lost
    def plain(s: String) = "([0-9]+(?:\\.[0-9]+)?)\\s*(?:\\*\\s*10\\s*\\^\\s*\\(?([+-]?[0-9]+)\\)?|[eE]([+-]?[0-9]+))".r
      .replaceAllIn(s, m => BigDecimal(s"${m.group(1)}e${Option(m.group(2)).getOrElse(m.group(3))}").bigDecimal
        .toPlainString)
    // a power of ten alone: `10^13 m`
    val said_ = plain("^\\s*10\\s*\\^".r.replaceFirstIn(latin, "1*10^"))
    // a speed is told in parts of light's: `0.6c`
    def ofLight = "\\s*([0-9]+(?:\\.[0-9]+)?)\\s*\\*?\\s*(?:c|speed_of_light)\\s*".r.unapplySeq(said_)
      .flatMap(_.headOption).flatMap(okay.calc.Rational.parse)
      .flatMap(k => Constants.si.constants.get("speed_of_light").map(c => c.copy(value = c.value * k)))
    Quantity.parse(said).orElse(Quantity.parse(said_)).orElse(ofLight)
  private val raised = "[⁻⁰¹²³⁴⁵⁶⁷⁸⁹]+".r
  private val letters = "[A-Za-zЀ-ӿ]+".r
  private val units = Map("м" -> "m", "км" -> "km", "см" -> "cm", "мм" -> "mm", "кг" -> "kg", "г" -> "g", "т" -> "t",
    "с" -> "s", "сек" -> "s", "мс" -> "ms", "мин" -> "min", "хв" -> "min", "ч" -> "h", "год" -> "h", "Н" -> "N",
    "кН" -> "kN", "Дж" -> "J", "кДж" -> "kJ", "Вт" -> "W", "кВт" -> "kW", "Па" -> "Pa", "кПа" -> "kPa", "Гц" -> "Hz",
    "рад" -> "rad", "А" -> "A", "В" -> "V", "Ом" -> "ohm", "Кл" -> "C", "К" -> "K",
    "моль" -> "mol") ++ spelled
  /** the units' words, in the forms a number puts them in */
  private lazy val spelled: Map[String, String] =
    """m meter meters metre metres метр метра метров метри метрів
      |s second seconds секунда секунды секунд секунди
      |min minute minutes минута минуты минут хвилина хвилини хвилин
      |h hour hours час часа часов година години годин
      |kg kilogram kilograms килограмм килограмма килограммов кілограм кілограма кілограмів
      |N newton newtons ньютон ньютона ньютонов ньютони ньютонів
      |J joule joules джоуль джоуля джоулей джоулі джоулів
      |W watt watts ватт ватта ват вата ватів
      |V volt volts вольт вольта вольти вольтів
      |A amp amps ampere amperes ампер ампера ампери амперів
      |ohm ohms Ohm Ohms ом ома омов оми омів
      |C coulomb coulombs кулон кулона кулонов кулони кулонів
      |Pa pascal pascals паскаль паскаля паскалей паскалі паскалів
      |K kelvin kelvins кельвин кельвина кельвинов кельвін кельвіна кельвінів
      |mol mole moles моль моля молей молі молів
      |1 count counts decay decays nucleus nuclei
      |Hz hertz герц герца""".stripMargin.linesIterator.map(_.split(" ")).flatMap(ws => ws.tail.map(_ -> ws.head)).toMap

  /** how a question is given to be read */
  def asked(names: Vector[String], question: String): String =
    // a value told before a change is the one the change begins with
    val begins = names.filter(_.startsWith("initial_")).filter(n => names.contains(n.stripPrefix("initial_")))
      .map(n => s"`$n` is the ${n.stripPrefix("initial_").replace('_', ' ')} something has when what is told begins, " +
        s"before it changes; `${n.stripPrefix("initial_")}` is the one it has after, or where nothing changes it.\n")
    val changes = names.find(_.startsWith("change_in_")).fold("")(n => s"A change, as `$n`, is what there is at the " +
      "end less what there was at first: what is lost, `loses 5 J`, is a change of -5 J.\n")
    // what is thrown up was read without its last velocity, which the question takes for known
    val top = if Set("height", "velocity", "initial_velocity").subsetOf(names.toSet) then
      ", and so has what is thrown up, where it is highest" else ""
    "Read the question: the values it gives and the one it asks for. Do not solve it, and do not add " +
      "values it does not say. It may ask in everyday words: how heavy is a mass, how fast a velocity, how far a " +
      "distance or a displacement, how long a time or a length; `0.5c`, half the speed of light, is a velocity; what " +
      s"stops or is at rest has then a velocity of 0 m/s$top. " +
      "`none` is for what is not among the names.\n" +
      begins.mkString + changes +
      s"The names: ${names.mkString(", ")}\n" +
      "Reply as {\"known\":[{\"name\":\"…\",\"value\":\"5 kg\"}],\"target\":\"…\"}\n\n" +
      s"The question: $question"
