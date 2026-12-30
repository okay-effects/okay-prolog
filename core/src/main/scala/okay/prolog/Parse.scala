package okay.prolog

import okay.calc.{Quantity, Rational, Units}

/** THE TEXT: Prolog's, with a unit after a number (`36[km/h]`), a meaning's index after a name (`bank#2`), `~ Goal`
 * for a goal taken by near meaning, and `Clause @ kind("quote")` for where a clause was read */
object Parse:
  final class Failed(val why: String) extends RuntimeException(why, null, false, false)

  /** each term of the text, up to its full stop */
  def terms(text: String): Either[String, Vector[Term]] = reading(text) { p =>
    val out = Vector.newBuilder[Term]
    while !p.ended do { out += p.term(1250); p.expect("."); p.unnamed = 0 }
    out.result() }
  def term(text: String): Either[String, Term] = reading(text) { p =>
    val t = p.term(1250)
    if !p.ended then p.expect(".")
    if !p.ended then p.fail("one term was expected")
    t }
  private def reading[A](text: String)(f: Reader => A): Either[String, A] =
    try Right(f(Reader(lex(text)))) catch case e: Failed => Left(e.why)

  private enum Token:
    case Name(s: String)
    case Sign(s: String)
    case Variable(s: String)
    case Number(q: Quantity)
    case Quoted(s: String)
    /** a bracket right after a name opens its arguments */
    case Open
  private final case class At(token: Token, line: Int)

  private val number = """[0-9]+(\.[0-9]+)?([eE][-+]?[0-9]+)?""".r
  private val word = """[a-z][A-Za-z0-9_]*(#[0-9]+)?""".r
  private val variable = """[A-Z_][A-Za-z0-9_]*""".r
  private val sign = """:-|->|\\=|=:=|=<|>=|\[\]|[-+*/^=<>:;,.|()\[\]~@]""".r

  private def lex(text: String): Vector[At] =
    val out = Vector.newBuilder[At]
    var i = 0
    var line = 1
    def fail(why: String) = throw Failed(s"line $line: $why")
    def skip(n: Int) = { line += text.substring(i, i + n).count(_ == '\n'); i += n }
    def quoted(q: Char): String =
      val b = StringBuilder()
      i += 1
      while i < text.length && text(i) != q do
        if text(i) == '\\' && i + 1 < text.length then { i += 1; b += (if text(i) == 'n' then '\n' else text(i)) }
        else b += text(i)
        i += 1
      if i >= text.length then fail(s"a text opened by $q does not end")
      i += 1
      b.result()
    def called() = if i < text.length && text(i) == '(' then { i += 1; out += At(Token.Open, line) }
    while i < text.length do
      val rest = text.substring(i)
      val c = text(i)
      if c.isWhitespace then skip(1)
      else if c == '%' then skip(rest.indexOf('\n') match { case -1 => rest.length; case n => n })
      else if c == '"' then out += At(Token.Quoted(quoted('"')), line)
      else if c == '\'' then { out += At(Token.Name(quoted('\'')), line); called() }
      else number.findPrefixOf(rest).map { n =>
        i += n.length
        // `6.63e-34`, written out: no digit is lost
        val value = Rational.parse(if n.exists("eE".contains(_)) then java.math.BigDecimal(n).toPlainString else n)
          .getOrElse(fail(s"not a number: $n"))
        val unit = Option.when(i < text.length && text(i) == '[') {
          val end = text.indexOf(']', i)
          if end < 0 then fail("a unit does not end")
          val u = text.substring(i + 1, end)
          i = end + 1
          Units.parse(u).getOrElse(fail(s"not a unit: $u")) }
        out += At(Token.Number(unit.fold(Quantity(value, okay.calc.Dim.none))(u =>
          Quantity(value * u.scale, u.dim))), line)
      }.orElse(word.findPrefixOf(rest).map { w =>
        i += w.length
        out += At(Token.Name(w), line)
        called()
      }).orElse(variable.findPrefixOf(rest).map { v => i += v.length; out += At(Token.Variable(v), line) })
        .orElse(sign.findPrefixOf(rest).map { s => i += s.length; out += At(Token.Sign(s), line) })
        .getOrElse(fail(s"'$c' was not expected"))
    out.result()

  private final class Reader(tokens: Vector[At]):
    import Token.*
    private var i = 0
    var unnamed = 0
    def ended: Boolean = i >= tokens.size
    private def peek: Option[Token] = tokens.lift(i).map(_.token)
    def fail(why: String): Nothing =
      throw Failed(s"line ${tokens.lift(i).orElse(tokens.lastOption).fold(1)(_.line)}: $why")
    private def said: String = peek.fold("the end") {
      case Name(s) => s; case Sign(s) => s; case Variable(s) => s; case Number(q) => Term.show(q)
      case Quoted(s) => Term.text(s); case Open => "(" }
    def expect(s: String): Unit = if peek.contains(Sign(s)) then i += 1 else fail(s"'$s' was expected, found $said")

    def term(most: Int): Term =
      var (left, power) = first(most)
      var going = true
      while going do
        val name = peek.collect { case Sign(s) => s; case Name(s) => s }
        name.flatMap(n => Term.infix.get(n).map(n -> _)) match
          case Some((n, op)) if op.power <= most && power <= op.left =>
            i += 1
            if peek.contains(Open) then fail(s"a space is wanted after $n")
            left = Term.of(n, left, term(op.right))
            power = op.power
          case _ => going = false
      left

    private def args(): Vector[Term] =
      val out = Vector.newBuilder[Term]
      out += term(999)
      while peek.contains(Sign(",")) do { i += 1; out += term(999) }
      expect(")")
      out.result()

    private def first(most: Int): (Term, Int) =
      val t = peek.getOrElse(fail("a term was expected, found the end"))
      i += 1
      def before(n: String): (Term, Int) =
        val op = Term.prefix(n)
        if op.power > most then fail(s"'$n' needs brackets here")
        term(op.right) match
          case Term.Num(q) if n == "-" => (Term.Num(Quantity(-q.value, q.dim)), 0)
          case arg => (Term.of(n, arg), op.power)
      t match
        case Number(q)      => (Term.Num(q), 0)
        case Quoted(s)      => (Term.Text(s), 0)
        case Variable("_")  => unnamed += 1; (Term.Var(s"_$unnamed", 0), 0)
        case Variable(v)    => (Term.Var(v, 0), 0)
        case Name(n) if peek.contains(Open) => i += 1; (Term.Struct(n, args()), 0)
        case Name(n) if Term.prefix.contains(n) => before(n)
        case Name(n)        => (Term.atom(n), 0)
        case Sign("(") | Open => val inner = term(1250); expect(")"); (inner, 0)
        case Sign("[]")     => (Term.nil, 0)
        case Sign("[") =>
          val xs = Vector.newBuilder[Term]
          xs += term(999)
          while peek.contains(Sign(",")) do { i += 1; xs += term(999) }
          val end = if peek.contains(Sign("|")) then { i += 1; term(999) } else Term.nil
          expect("]")
          (xs.result().foldRight(end)((x, rest) => Term.of(".", x, rest)), 0)
        case Sign(s) if Term.prefix.contains(s) => before(s)
        case Sign(s) => i -= 1; fail(s"a term was expected, found $s")
