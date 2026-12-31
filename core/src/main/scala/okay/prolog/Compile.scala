package okay.prolog

import okay.calc.{Expr, Quantity, Rational}
import okay.scala3.*

/** a piece of a book, and which book */
final case class Passage(book: String, text: String)
final case class Refused(sentence: String, why: String)

/** THE READING OF A BOOK as an effect: who proposes sentences of the language for a passage (a model, code, a person)
 * is the handler's. Shown what was refused before, it may mend it. Nothing it says is believed */
enum Read[X]:
  case Propose(passage: Passage, known: Vector[Key], refused: Vector[Refused]) extends Read[Vector[String]]

/** a worked example of the book: a goal with nothing left to find, and whether the rules come to it */
final case class Example(goal: Term, quote: String, holds: Boolean, why: String)
/** A BOOK COMPILED: its rules, each with the book's words and `proved` or `stated`; its examples; what was refused;
 * what its rules ask and nobody in it answers: places for effects */
final case class Book(rules: Rules, examples: Vector[Example], refused: Vector[Refused], holes: Vector[Key]):
  def text: String = rules.text + examples.map(e =>
    s"% ${if e.holds then "holds" else s"DOES NOT HOLD (${e.why})"}: ${e.goal}   ${Term.text(e.quote)}\n").mkString +
    holes.map(k => s"% asked, and answered by nobody here: $k\n").mkString

object Compile:
  /** a saved page cut at its headings `# …`; what the site says of itself is left out, and not the text beside it:
   * a law may stand right under the title */
  def sections(page: String): Vector[String] = ("\n" + page).split("\n# ").toVector.drop(1)
    .map(_.split("\nRetrieved from")(0).linesIterator.filterNot(l =>
      l.contains("open books for an open world") || l.startsWith("< ")).mkString("\n").trim).filter(_.length > 30)

  /** a law's own condition as the book says it: what must hold, in words that can be asked, and the book's words */
  def condition(what: String, words: String): Term = Joined.holds(s"$what [$words]")
  private val conditioned = """(?s)(.*\S)\s*\[(.*)\]""".r

  /** the passages in their order, each proposed and judged, what was refused told back `mends` times */
  def book[R[_]](passages: Vector[Passage], base: Rules = Rules.none, mends: Int = 1)(using In[Read, R]): Book ! R =
    type Got = (Rules, Vector[(Term, String)], Vector[Refused])
    def one(p: Passage, got: Got, left: Int, before: Vector[Refused]): Got ! R =
      // a quantity has no places: one named already keeps its name
      val known = (got._1.byKey.keys ++ got._1.solvers.keys ++ dims(got._1).keys.map(Key(_, 0)))
        .toVector.distinct.sortBy(_.toString)
      perform[Read](Read.Propose(p, known, before)).flatMap { said =>
        val (ill, well) = said.partitionMap(s => judge(s, p, base, dims(got._1))
          .flatMap(agrees(_, got._1)).map(s -> _).left.map(Refused(s, _)))
        // a constant comes after the laws read with it, and is measured as they measure it
        val (constants, laws) = well.partition { case (_, Item.Rule(r)) => r.defaults.nonEmpty; case _ => false }
        val withLaws = laws.collect { case (_, Item.Rule(r)) => r }.foldLeft(got._1)(_ ++ _)
        val (odd, agreed) = constants.partitionMap((s, i) => agrees(i, withLaws).left.map(Refused(s, _)))
        val bad = ill ++ odd
        val next = (laws.map(_._2) ++ agreed).foldLeft(got) { case ((rules, examples, refused), item) => item match
          case Item.Rule(r) =>
            val fresh = r.copy(clauses = r.clauses.filterNot(c => rules.clauses.exists(_.copy(from = None) ==
              c.copy(from = None))))
            (rules ++ fresh, examples, refused)
          case Item.Worked(goal, quote) => (rules, (examples :+ (goal, quote)).distinct, refused) }
        // kept even if mended since: what a reading lost must be seen
        val told = (next._1, next._2, (next._3 ++ bad).distinct)
        if bad.nonEmpty && left > 0 then one(p, told, left - 1, bad) else pure[Got, R](told) }
    // each equality left out is asked about by itself: of a list of them a reader leaves out the same ones again
    def whole(p: Passage, got: Got): Got ! R = one(p, got, mends, Vector.empty).flatMap(first =>
      unread(p, first._1, first._3).filterNot(_.sentence.contains('∫')).foldLeft(pure[Got, R](first))((acc, l) =>
        acc.flatMap(g => if unread(p, g._1, g._3).contains(l) then one(p, g, mends, Vector(l)) else pure[Got, R](g))))
      .map(g => g.copy(_3 = g._3 ++ unread(p, g._1, g._3)))
    passages.foldLeft(pure[Got, R]((base, Vector.empty, Vector.empty)))((acc, p) =>
      acc.flatMap(whole(p, _))).map((rules, examples, refused) => prove(rules, examples, refused))

  /** THE EQUALITIES OF A PASSAGE NOTHING WAS READ FROM: a reader forgets a law now and then, and says nothing of it */
  private def unread(p: Passage, rules: Rules, refused: Vector[Refused]): Vector[Refused] =
    val read = (rules.solvers.values.flatMap(_.from) ++ rules.clauses.flatMap(_.from) ++
      rules.defaults.flatMap(_.from)).map(s => flat(s.quote)).toVector ++
      refused.map(r => flat(Parse.term(r.sentence).toOption.collect {
        case Term.Struct("@", Vector(_, Term.Struct(_, Vector(Term.Text(q))))) => q }.getOrElse(r.sentence)))
    p.text.split("\n").map(_.trim).toVector.filter(l => l.length >= 5 && l.length <= 300 && l.contains('=')).distinct
      // a line of a worked calculation is numbers put into a law, and no law; the value of a constant is told so
      .filterNot(l => !l.toLowerCase.contains("constant") &&
        "[0-9]\\s*[×x*⋅·]\\s*10\\s*\\^".r.findFirstIn(l.drop(l.indexOf('='))).nonEmpty)
      .filterNot(l => read.exists(q => q.contains(flat(l)) || (q.length >= 5 && flat(l).contains(q))))
      .map(l => Refused(s"law @ stated(${Term.text(l)}).", "nothing was read from this equality"))

  /** the quantities there are, and how each is measured */
  private def dims(r: Rules): Map[String, okay.calc.Dim] =
    r.constants.map((n, q) => n -> q.dim) ++ Joined(r).quantities

  private enum Item:
    case Rule(rules: Rules)
    case Worked(goal: Term, quote: String)

  private def flat(s: String) = s.replaceAll("[“”]", "\"").replace('’', '\'').replaceAll("\\s+", " ").trim.toLowerCase
  /** the numbers written in a text; a digit of a name (`x2`), of a power or of a variable's number is none.
   * Scala Native's regex looks at nothing behind: the character before is a part of the match */
  private val digits = "(^|[^A-Za-z_#0-9.^])([0-9]+(\\.[0-9]+)?)".r
  private def wordless(t: Term): Term = t match
    case Term.Num(_) => Term.atom("number")
    case Term.Struct(n, args) => Term.Struct(n, args.map(wordless))
    case _ => t
  private def numerals(s: String): Vector[String] = digits.findAllMatchIn(s).map(_.group(2)).toVector

  /** WHAT THE TEXT ALLOWS: the words quoted are in it, its numbers are the quote's, its names are the passage's, and a
   * clause says nothing of what its body does not find */
  private def judge(sentence: String, p: Passage, base: Rules, before: Map[String, okay.calc.Dim]):
      Either[String, Item] =
    def check(ok: Boolean, why: => String) = Either.cond(ok, (), why)
    for
      t <- Parse.term(sentence)
      said <- t match
        case Term.Struct("@", Vector(inner, Term.Struct(k @ ("stated" | "example"), Vector(Term.Text(q))))) =>
          Right((inner, k, q))
        case _ => Left("every sentence ends with @ stated(\"the book's words\") or @ example(\"the book's words\")")
      (proposed, kind, quote) = said
      // each condition is what must hold and the passage's words for it; a comparison is written by code
      whole <- proposed match
        case Term.Struct("when", Vector(law, c)) =>
          val dims = before ++ Rules.read(law).toOption.fold(Vector.empty)(Joined(_).quantities)
          def told(words: String) = check(flat(words).length >= 8 && flat(p.text).contains(flat(words)),
            "the words of its condition are not in the text")
          check(kind == "stated", "an example has no condition").flatMap(_ =>
            Compare.parts(c).foldLeft[Either[String, Vector[Term]]](Right(Vector.empty))((acc, part) =>
              acc.flatMap(done => Compare.read(part, dims).fold(part match
                case Term.Struct("holds", Vector(Term.Text(conditioned(_, words)))) => told(words).map(_ => part)
                case _ => Left("a condition is what must hold, and the passage's words for it"))(
                _.flatMap((t, words) => told(words).map(_ => t))).map(done :+ _))))
            .map(ps => Compare.all(ps.distinct).fold(law)(Term.of("when", law, _)))
        case _ => Right(proposed)
      constant = Option.when(kind == "stated")(whole).collect {
        case Term.Struct("=", Vector(Term.Struct(n, Vector()), v: Term.Num))
          if n.split('_').contains("constant") => n -> v }
      inner = whole match { case Term.Struct("when", Vector(s, _)) => s; case s => s }
      // an equality says much in little
      _ <- check(flat(quote).length >= (if quote.contains('=') then 5 else 8) && flat(p.text).contains(flat(quote)),
        "the words quoted are not in the text")
      // a quantity is looked for whole, below: the digits of its unit are not the book's
      _ <- numerals(wordless(inner).toString).filterNot(Set("0", "1", "2")).find(!numerals(quote).contains(_))
        .map(n => s"the number $n is not in the words quoted").toLeft(())
      _ <- check(inner.numbers.forall(q => Set("0", "1", "2")(Term.show(q)) || numbered(quote, q)),
        "a number, with its unit, is not in the words quoted")
      _ <- check(!labels(inner), "write the sentence itself, not inside fact(…), rule(…) or example(…)")
      item <- if kind == "example" then
          for
            _ <- check(inner.vars.isEmpty, "an example leaves nothing to find: put the book's answer in")
            _ <- check(goals(inner).forall(k => k != Key(":-", 1)), "an example is a goal")
          yield Item.Worked(inner, quote)
        // the value of a constant is a book's word too, but where the units are defined by it: that is exact
        else if constant.exists((n, _) => base.constants.contains(n)) then Right(Item.Rule(Rules.none))
        else if constant.nonEmpty then Rules.read(Term.of("@", Term.of(":-", Term.of("default", whole)),
          Source(kind, quote, p.book).term)).map(Item.Rule(_))
        else Rules.read(Term.of("@", whole, Source(kind, quote, p.book).term)).flatMap(r =>
          for
            _ <- check(r.handlers.isEmpty && r.effects.isEmpty && r.meanings.paths.isEmpty && r.same.isEmpty &&
                r.defaults.isEmpty,
              "a book states clauses and solvers only")
            _ <- r.clauses.flatMap(c => c.head.vars.diff(found(c.body))).headOption
              .map(v => s"$v of the head is not found by the body").toLeft(())
            _ <- r.clauses.flatMap(c => names(c.head)).find(n => !flat(p.text).contains(n.takeWhile(_ != '_').take(4)
              .toLowerCase)).map(n => s"'$n' is not a word of the text").toLeft(())
            _ <- Joined(r).quantities.map(_._1).flatMap(unnamed).headOption.toLeft(())
            _ <- r.solvers.values.toVector.flatMap(d => silent(d, quote)).headOption.toLeft(())
            _ <- r.clauses.map(_.key).find(k => base.effects.contains(k)).map(k => s"$k is asked of the world")
              .toLeft(())
          yield Item.Rule(r))
    yield item

  /** a law is read from words that say it: an equality, or two of its quantities named. "K: kinetic energy (J)" says
   * what a letter is, and no law */
  private def silent(d: Declared, quote: String): Option[String] = d.solver match
    case f: Formula =>
      val said = flat(quote)
      // "the amount m c^(2) is known as the rest energy" is an equality said in words
      val equal = said.contains('=') || Vector("known as", "called", "termed").exists(said.contains) &&
        (said.contains("^(") || "\\b[b-hj-z] [b-hj-z]\\b".r.findFirstIn(said).nonEmpty)
      // a part tells the quantity if no other quantity of the law has it: `energy` tells no kind of energy
      val parts = f.places.map(_._1.split('_').toSet.filter(_.length > 2))
      val named = parts.zipWithIndex.count((ps, i) =>
        (ps -- parts.indices.filter(_ != i).flatMap(parts)).exists(w => said.contains(w.take(5))))
      val law = s"${f.left} = ${f.right}"
      // a number said in words is lost first
      val lost = Vector("half" -> "2", "twice" -> "2", "double" -> "2", "third" -> "3", "quarter" -> "4").find((w, n) =>
        s"\\b$w\\b".r.findFirstIn(said).nonEmpty && !s"(^|[^0-9^])$n".r.findFirstIn(law).nonEmpty)
      // the rate of a change is of changes: F = (d p)/(d t) is no momentum by a time
      def rate = "\\(d [^()]*\\)\\s*/\\s*\\(d t\\)".r.findFirstIn(quote).nonEmpty && f.places.exists((n, d) =>
        d == okay.calc.Quantity.parse("1 s").get.dim && !n.startsWith("change"))
      lost.map((w, _) => s"the words quoted say '$w', and the formula does not").orElse(Option.when(rate)(
        "(d x)/(d t) is a change by a change: change_in_x / change_in_time")).orElse(
        Option.when(quote.trim.endsWith("...") && Compare.split(d.when)._1.isEmpty)(
          "the sum goes on where the words quoted end: say where what is left out is small")).orElse(
        Option.when(!equal && named < 2)(
          "the words quoted name one quantity or none: quote those that say the law")).orElse(
        Option.when(!equal)(unsaid(f, said)).flatten)
    case _ => None
  /** what a formula does with its quantities is in the words too: "describes mass and its distribution" multiplies
   * nothing. What it does with a number (a half, a sign) is no such doing, and is looked at above */
  private def unsaid(f: Formula, said: String): Option[String] =
    def two(a: Expr, b: Expr) = a.vars.nonEmpty && b.vars.nonEmpty
    def does(e: Expr): Vector[String] = e match
      case Expr.Mul(a, b) => Option.when(two(a, b))("*").toVector ++ does(a) ++ does(b)
      case Expr.Div(a, b) => Option.when(b.vars.nonEmpty)("/").toVector ++ does(a) ++ does(b)
      case Expr.Sub(a, b) => Option.when(two(a, b))("-").toVector ++ does(a) ++ does(b)
      case Expr.Add(a, b) => Option.when(two(a, b))("+").toVector ++ does(a) ++ does(b)
      case Expr.Pow(a, k) => Option.when(a.vars.nonEmpty)(s"^$k").toVector ++ does(a)
      case Expr.Sqrt(a) => "sqrt" +: does(a)
      case _ => Vector.empty
    // the units in brackets are no operation
    val signs = said.replaceAll("\\([^)]*\\)", "")
    (does(f.left) ++ does(f.right)).flatMap(o => done.get(o)).find((words, marks) =>
      !words.exists(said.contains) && !marks.exists(signs.contains(_))).map((words, _) =>
        s"the words quoted do not say what the formula does (${words.take(3).mkString(", ")}): quote those that do")
  private val done: Map[String, (Vector[String], String)] = Map(
    "*" -> (Vector("times", "product", "multipl"), "*·⋅×"),
    "/" -> (Vector("divided", "per ", "ratio", "rate", "over ", "quotient", "inverse", "reciprocal"), "/"),
    "-" -> (Vector("minus", "difference", "less", "subtract", "change"), "-−"),
    "+" -> (Vector("sum", "plus", "total", "add", "and"), "+"),
    "^2" -> (Vector("square"), "²^"), "^3" -> (Vector("cube"), "³^"), "sqrt" -> (Vector("root"), "√"))
  /** a law is of quantities called in words: a unit is no quantity, and a letter means another thing in each book */
  private def unnamed(name: String): Option[String] =
    if units(name.stripSuffix("s")) then Some(s"'$name' is a unit, not a quantity: how a unit is defined is no law")
    // `lorentz_gamma_factor` is called so in full words; `delta_time` is not
    else if name.split('_').exists(_.forall(_.isDigit)) then
      val one = name.replaceAll("_?[0-9]+", "")
      Some(s"'$name' has a number in its name, say it in words: of one thing at two moments initial_$one and $one, " +
        s"of two things first_$one and second_$one")
    else if name.length < 3 || name.split('_').count(p => p.length > 2 && !greek(p)) < 2 &&
        name.split('_').exists(greek) || name.split('_').exists(p => p.length == 1 || (p.length == 2 && !small(p))) then
      Some(s"'$name' is a letter: call the quantity in full words, as the passage does")
    else None
  private val greek = ("alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma " +
    "tau upsilon phi chi psi omega").split(' ').toSet
  private val small = Set("of", "in", "at", "to", "on", "by", "is", "or", "no", "up", "as", "it", "an", "be", "do", "go")
  private val units = Set("meter", "metre", "second", "minute", "hour", "gram", "kilogram", "newton", "joule", "watt",
    "pascal", "hertz", "kelvin", "ampere", "volt", "ohm", "coulomb", "mole", "radian", "degree", "newton_meter",
    "newton_metre", "watt_second")

  private def labels(t: Term) = t match
    case Term.Struct(":-", Vector(h: Term.Struct, _)) => label(h.name)
    case Term.Struct(n, _) => label(n)
    case _ => false
  private val label = Set("fact", "rule", "example")

  /** one quantity of a book is measured one way: `work` is not a pure number here and joules there */
  private def agrees(item: Item, before: Rules): Either[String, Item] = item match
    case Item.Rule(r) =>
      val known = dims(before)
      dims(r).find((n, d) => known.get(n).exists(_ != d)).map((n, d) =>
        s"'$n' was measured in ${known(n)} before, here in $d").toLeft(item)
    case _ => Right(item)

  /** the quantity is written in these words: a numeral and, for one with a unit, a unit that makes it so */
  private def numbered(quote: String, q: Quantity): Boolean =
    val n = """([0-9][0-9 ,]*(?:\.[0-9]+)?)\s*([A-Za-zΩµ/°^²³0-9*·]*)""".r
    // `6.63 × 10^(-34) J s`
    val powers = """([-−]?)\s*([0-9]+(?:\.[0-9]+)?)\s*[×⋅·*x]\s*10\s*\^\s*\(?([-−]?[0-9]+)\)?""".r
    powers.findAllMatchIn(quote).exists(m => Rational.parse(java.math.BigDecimal(
      s"${m.group(1)}${m.group(2)}e${m.group(3)}".replace('−', '-')).toPlainString).contains(q.value)) ||
    n.findAllMatchIn(quote).exists { m =>
      val value = Rational.parse(m.group(1).replaceAll("[ ,]", ""))
      value.exists(v => if q.dim.isNone then v == q.value
        // the unit may be said in words the units do not know ("36 kilometres"): then the numeral, scaled, is enough
        else okay.calc.Units.parse(m.group(2)).fold(scaled(v, q.value))(u => u.dim == q.dim && v * u.scale == q.value ||
          scaled(v, q.value))) }
  private def scaled(v: Rational, of: Rational): Boolean =
    // `36 kilometres an hour`, `0.1 an hour`
    !v.isZero && (Vector(1, 60, 3600, 86400, 31536000).exists(k => v * Rational(k) == of || v == of * Rational(k)) ||
      (-12 to 12).exists(k => v * Rational(10).pow(k) == of) || v * Rational(BigInt(5), BigInt(18)) == of)

  /** the names a term is made of, not its predicate's */
  private def names(t: Term.Struct): Vector[String] =
    def of(t: Term): Vector[String] = t match
      case Term.Struct("[]", _) => Vector.empty
      case Term.Struct(n, Vector()) => Vector(n)
      case Term.Struct(_, args) => args.flatMap(of)
      case _ => Vector.empty
    t.args.flatMap(of)
  private val control = Set(",", ";", "->", "not", "once", "sure", "~")
  private def goals(t: Term): Vector[Key] = t match
    case Term.Struct(n, args) if control(n) => args.flatMap(goals)
    case Term.Struct("near" | "with", Vector(_, g)) => goals(g)
    case Term.Struct("findall", Vector(_, g, _)) => goals(g)
    case Term.Struct(n, args) => Vector(Key(n, args.size))
    case _ => Vector.empty
  /** the variables a body gives values: what is only denied or compared gives none */
  private def found(t: Term): Vector[Term.Var] = t match
    case Term.Struct("not" | "<" | ">" | "=<" | ">=" | "=:=" | "\\=", _) => Vector.empty
    case Term.Struct(";", Vector(a, b)) => found(a).intersect(found(b))
    case Term.Struct("->" | ",", args) => args.flatMap(found)
    case other => other.vars

  /** THE BOOK IS THE JUDGE: an example that comes out proves the rules it went by — if it was not said by the very
   * words of a rule, and if a changed example does not come out as well (a rule that says yes to all proves nothing) */
  private def prove(rules: Rules, worked: Vector[(Term, String)], refused: Vector[Refused]): Book =
    def ask(g: Term) = Solve.alone(rules, g, steps = 20000)
    val judged = worked.map { (goal, quote) =>
      val got = ask(goal)
      val ways = got.ways.filter(_.because.forall(a => a.kind == "stated" || a.kind == "rounded"))
      val telling = changed(goal).exists(ask(_).verdict == Verdict.No)
      (Example(goal, quote, ways.nonEmpty, if ways.nonEmpty then "" else
        if got.open.isEmpty then "it does not follow" else got.open.mkString("; ")),
        ways.headOption.filter(_ => telling).fold(Vector.empty)(_.quotes.map(_.quote).filter(q =>
            flat(q) != flat(quote)))) }
    val all = rules.clauses.flatMap(_.from).map(_.quote) ++ rules.solvers.values.flatMap(_.from).map(_.quote)
    // words two rules share do not tell which of them was used
    val by = judged.flatMap(_._2).filter(q => all.count(_ == q) == 1).toSet
    def mark(s: Option[Source]) = s.map(s => if by(s.quote) then s.copy(kind = "proved") else s)
    val marked = rules.copy(clauses = rules.clauses.map(c =>
      if c.body == Term.atom("true") then c else c.copy(from = mark(c.from))),
      solvers = rules.solvers.map((k, d) => k -> d.copy(from = mark(d.from))))
    val asked = (marked.clauses.map(_.body) ++ marked.solvers.values.flatMap(_.when)).flatMap(goals).distinct
    // of the constants, those a law speaks of
    val spoken = Joined(marked).quantities.map(_._1).toSet ++ marked.solvers.values.flatMap(_.when).flatMap(atoms)
    Book(marked.copy(defaults = marked.defaults.filter(d => spoken(d.name))
      .distinctBy(d => (d.name, d.when))), judged.map(_._1), refused,
      asked.filterNot(k => Solve.words(k) || marked.byKey.contains(k) ||
      marked.solvers.contains(k) || marked.effects.contains(k)))

  private def atoms(t: Term): Vector[String] = t match
    case Term.Struct(n, Vector()) => Vector(n)
    case Term.Struct(_, args) => args.flatMap(atoms)
    case _ => Vector.empty

  /** the goal with one of its values another */
  private def changed(t: Term): Vector[Term] = t match
    case Term.Struct(n, args) => args.indices.toVector.flatMap(i => (args(i) match
      case Term.Num(q) => Vector(Term.Num(Quantity(q.value * Rational(3) + Rational(1), q.dim)),
        Term.Num(Quantity(-q.value - Rational(1), q.dim)))
      case Term.Text(s) => Vector(Term.Text(s + "?"))
      case Term.Struct(a, Vector()) => Vector(Term.atom("another " + a))
      case more => changed(more)).map(x => Term.Struct(n, args.updated(i, x))))
    case _ => Vector.empty
