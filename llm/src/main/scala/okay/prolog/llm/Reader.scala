package okay.prolog.llm

import okay.effects.json.Json
import okay.llm.{Ask, Llm, Sampling}
import okay.prolog.*
import okay.scala3.*

/** A LANGUAGE MODEL READS THE BOOK: the handler of `Read` over okay-llm's `Llm` */
object Reader:
  val card: String =
    """You turn a passage of a book into sentences of a small Prolog. Reply with JSON alone: a list, each
      |sentence with the passage's own words it was read from, copied letter for letter, and its kind:
      |
      |[{"quote":"Mars is a planet","kind":"fact","sentence":"planet(mars)","values":[]},
      |{"quote":"Every planet goes round the sun","kind":"rule","sentence":"orbits(X, sun) :- planet(X)","values":[]},
      |{"quote":"Density is mass divided by volume","kind":"formula","sentence":"density = mass / volume",
      |"values":[{"name":"density","unit":"kg/m^3"},{"name":"mass","unit":"kg"},{"name":"volume","unit":"m^3"}]},
      |{"quote":"6 kg in 3 cubic metres have a density of 2 kg/m3","kind":"example",
      |"sentence":"density(2[kg/m^3], 6[kg], 3[m^3])","values":[]},
      |{"quote":"the way is the speed times the time","kind":"formula","sentence":"way = speed * time",
      |"values":[{"name":"way","unit":"m"},{"name":"speed","unit":"m/s"},{"name":"time","unit":"s"}],
      |"only_if":{"condition":"the speed does not change","words":"If the speed does not change"}}]
      |
      |- `only_if`: a sentence often holds only in a case the passage names, in the same sentence or before it ("in this
      |  case", "for such forces", "if it is constant"). Then `condition` says the case in full, plain words that can
      |  be asked of any situation, and `words` are the passage's own words that name it, letter for letter. Leave
      |  `only_if` out where the passage names no case.
      |- `compares`, inside `only_if`: where the case is that one quantity is less or greater than another ("if u is
      |  much less than c", "at low speeds", "it breaks down near the speed of light"), say so: `quantity` far_below,
      |  below, above or far_above `than`, both called as in the formulas; else `relation` is none. The speed of light is
      |  `speed_of_light`.
      |- Names are lowercase English words of the passage, joined by _. Variables begin with a capital letter.
      |- Every variable of a rule's head is also in its body. A body is goals joined by commas; `not goal` denies.
      |- An equality between quantities is a formula, never a rule, also when it is said in words ("the work is the
      |  change in energy"). `values` has every quantity of it, each once, with its SI unit (1 for a pure number),
      |  called in
      |  full words, not by a letter: what the passage says the letter stands for. The formula is written with these
      |  words, by + - * / ^, with one equality. An example of it is a goal whose
      |  name is the formula's left side and whose arguments are its values, in their order.
      |- "The amount m v is known as the momentum" is an equality too: momentum = mass * velocity. The name goes with
      |  every word the passage gives it: total energy and rest energy are two.
      |- A velocity and its size, the speed, are one quantity here: call both velocity.
      |- Only numbers: no vectors, integrals or derivatives. Of a formula with them, take the plain case the passage
      |  gives: a rate is one quantity divided by the time.
      |- What the passage tells apart by a number is told apart in words. One thing at two moments, `P_1 V_1 = P_2 V_2`:
      |  initial_pressure * initial_volume = pressure * volume. Two things of one kind, `q_1 q_2`: first_charge *
      |  second_charge.
      |- A constant whose value the passage gives is a fact, an equality with its number: `rydberg_constant =
      |  number[unit]`. The formulas call it by the same name. Planck's is `planck_constant`.
      |- A number with a unit is 36[km], with a power of ten 6.0e-8[m]. Never compute: the numbers are the passage's.
      |- A worked example, or a conclusion the passage draws from its rules, is an example: the goal with the book's
      |  answer in it, nothing left to find, its quote other words than the rule's.
      |- What cannot be said so is left out.""".stripMargin

  /** the words a refused sentence was read from: shown the sentence itself, a model copies it whole into its reply */
  private def quoted(sentence: String) = sentence.drop(sentence.lastIndexOf(" @ ") + 3).stripSuffix(".")

  private def task(p: Passage, known: Vector[Key], refused: Vector[Refused]): String =
    val (quantities, predicates) = known.partition(_.arity == 0)
    s"$card\n\n" + (if predicates.isEmpty then "" else
      s"Predicates there are already: ${predicates.mkString(", ")}\n\n") + (if quantities.isEmpty then "" else
        s"Quantities named already: ${quantities.map(_.name).mkString(", ")}. Of one of these, use this very name; " +
          "of another quantity, another.\n\n") +
      s"The passage:\n${p.text}\n" + (if refused.isEmpty then "" else
        "\nWhat was read from these words was refused, or nothing was. Read them again, mended, or leave them out; " +
          "only these:\n" +
          refused.map(r => s"${quoted(r.sentence)}   refused: ${r.why}").mkString("\n"))

  /** a reply held to a JSON schema */
  def held(ask: Ask, name: String, schema: String): Ask = ask.copy(format = Some(Json.obj(
    "type" -> Json.Str("json_schema"), "json_schema" -> Json.obj("name" -> Json.Str(name),
      "schema" -> Json.fromText(schema)))))
  /** `planck_constant_constant`, `speed_of_light_constant`: what is one is not called so twice */
  private def once(s: String): String =
    "\\b([a-z_]*constant[a-z_]*|speed_of_light|elementary_charge)_constant\\b".r.replaceAllIn(s, "$1")
  /** `1/m` as the units' own language has it: `m^-1` */
  private[llm] def per(unit: String): String = "^1/([A-Za-z]+)$".r.replaceAllIn(unit, "$1^-1")
  private[llm] def offered: Vector[String] = units.map(per)
  /** a unit is chosen: a model asked to write one writes `joule` */
  private val units = Vector("1", "m", "m^2", "m^3", "kg", "s", "m/s", "m/s^2", "1/s", "Hz", "N", "N/m", "N*m", "J",
    "W", "Pa", "kg/m^3", "kg*m/s", "kg*m^2", "m^3/s", "K", "J/kg", "J/kg/K", "J*s", "1/m", "W/m^2", "A",
    "V", "ohm", "C", "V/m", "mol", "kg/mol",
    // both ways to write one: a model that begins with `s` for `s^-1` and is not offered it ends with seconds
    "s^-1", "m^-1", "J/mol", "J/(mol*K)", "J/(kg*K)", "J/K", "ohm*m", "N/C", "N*m^2/C^2", "J/m^3", "mol/m^3", "N/m^2")
  private lazy val form = "{\"type\":\"array\",\"items\":{\"type\":\"object\"," +
    "\"properties\":{\"quote\":{\"type\":\"string\"}," +
    "\"kind\":{\"enum\":[\"fact\",\"rule\",\"formula\",\"example\"]},\"sentence\":{\"type\":\"string\"}," +
    "\"values\":{\"type\":\"array\",\"items\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}," +
    s"\"unit\":{\"enum\":[${units.map(u => s"\"$u\"").mkString(",")}]}},\"required\":[\"name\",\"unit\"]," +
    "\"additionalProperties\":false}}," +
    "\"only_if\":{\"type\":\"object\",\"properties\":{\"condition\":{\"type\":\"string\"}," +
    s"\"words\":{\"type\":\"string\"},$compares},\"required\":[\"condition\",\"words\",\"compares\"]," +
    "\"additionalProperties\":false}}," +
    "\"required\":[\"quote\",\"kind\",\"sentence\",\"values\"],\"additionalProperties\":false}}"

  /** the end less the beginning is a change, one quantity under one name however the book writes it */
  def changes(formula: String, values: Vector[(String, String)]): (String, Vector[(String, String)]) =
    val d = """\(?\b([a-z_]+?)_(final|initial)\s*-\s*([a-z_]+?)_(final|initial)\b\)?""".r
    val f = d.replaceAllIn(formula, m => if m.group(1) != m.group(3) || m.group(2) == m.group(4) then m.matched
      else (if m.group(2) == "final" then "" else "-1 * ") + s"change_in_${m.group(1)}")
    val vs = values.flatMap { (n, u) =>
      if s"\\b$n\\b".r.findFirstIn(f).nonEmpty then Some(n -> u)
      else Some(s"change_in_${n.replaceAll("_(final|initial)$", "")}").filter(f.contains)
        .map(_ -> u).orElse(Some(n -> u)) }
    (f, vs.distinct)

  /** the language's own form is written by code: a model that knows the formula loses it in the brackets */
  private def sentence(j: Json, asked: Option[Term] = None, ends: Option[Term] = None): String =
    val said = once(j("sentence").string.trim.stripSuffix("."))
    val kind = j("kind").string
    val text = if kind != "formula" then "\\[1/([A-Za-z]+)\\]".r.replaceAllIn(said, "[$1^-1]") else
      val named = j("values").list.toVector.map(v => once(v("name").string.trim) -> per(v("unit").string.trim))
      // the size of a velocity beside it in one law is no other quantity
      def sized(n: String) = if named.exists((m, _) => m != n && m == Joined.size(n)) then Joined.size(n) else n
      val listed = named.map((n, u) => sized(n) -> u).distinct
      def name(n: String) = n.trim.toLowerCase.replaceAll("[^a-z0-9]+", "_")
      val whole = named.map(_._1).filter(n => sized(n) != n).foldLeft(said)((f, n) =>
        s"\\b$n\\b".r.replaceAllIn(f, sized(n)))
      val plain = listed.map(_._1).sortBy(-_.length).foldLeft(whole)((f, n) => f.replace(n, name(n)))
        .replace("⋅", "*").replace("·", "*").replace("×", "*").replace("one_half", "1/2")
        .replaceAll("=\\s*-\\s*", "= -1 * ")
        .replaceAll("\\s*\\^\\s*", "^")
      // `change_in(kinetic_energy)` is a quantity of its own, not a function
      val ofs = """([a-z_]{5,})\(([a-z_]+)\)""".r.findAllMatchIn(plain)
        .map(m => m.group(2) -> s"${m.group(1)}_${m.group(2)}").toMap
      val formula = ofs.foldLeft(plain) { case (f, (v, whole)) =>
        f.replace(s"${whole.stripSuffix(s"_$v")}($v)", whole) }
      val (law, given_) = changes(formula, listed.map((n, u) =>
        ofs.getOrElse(name(n), name(n)) -> u).distinct)
      val values = given_
      val places = values.map((n, u) => s"${name(n)}:${Term.text(u)}").mkString(", ")
      // `1 / total_resistance = …`: a name begins with a letter
      val called = name(law.takeWhile(_ != '=')).dropWhile(!_.isLetter)
      s":- solver($called($places), formula(${Term.text(law)}))"
    // the condition and the book's words for it, which the judge looks for in the text
    val only = scala.util.Try(j("only_if")).toOption.collect { case o: Json.Obj => o }
      .map(o => compared(o, o("words").string.trim).getOrElse(
        Compile.condition(o("condition").string.trim.stripSuffix("."), o("words").string.trim)))
      .orElse(asked)
    val conditions = (only.toVector ++ ends).distinct
    val when = Compare.all(conditions).fold("")(c => if conditions.size > 1 then s" when ($c)" else s" when $c")
    s"$text$when @ ${if kind == "example" then kind else "stated"}(${Term.text(j("quote").string)})."

  /** the comparison of a reply, where it makes one */
  private def compared(j: Json, words: String): Option[Term] =
    def name(n: String) = n.trim.toLowerCase.replaceAll("[^a-z0-9]+", "_")
    scala.util.Try {
      val c = j("compares")
      (c("relation").string, name(c("quantity").string), name(c("than").string))
    }.toOption.collect { case (r, a, b) if Compare.names.contains(r) => Compare.said(r, a, b, words) }
  private val compares = "\"compares\":{\"type\":\"object\",\"properties\":{\"quantity\":{\"type\":\"string\"}," +
    s"\"relation\":{\"enum\":[${("none" +: Compare.names).map(n => s"\"$n\"").mkString(",")}]}," +
    "\"than\":{\"type\":\"string\"}},\"required\":[\"quantity\",\"relation\",\"than\"]," +
    "\"additionalProperties\":false}"

  /** the sentences of a reply; one cut off by the limit is lost, and those before it are not */
  def sentences(reply: String): Vector[String] = items(reply).map(sentence(_))
  private def items(reply: String): Vector[Json] =
    val from = reply.indexOf('[')
    def read(s: String) = scala.util.Try(Json.fromText(s).list.toVector).toOption
    val whole = if from < 0 then None else read(reply.substring(from)).orElse(
      read(reply.substring(from, reply.lastIndexOf('}') + 1) + "]"))
    whole.getOrElse(Vector.empty)

  /** WHERE A LAW HOLDS, ASKED FOR EACH that was read with no condition: the sentence of the passage that names the case
   * is chosen among its sentences, so its words are the book's. A reader of a page forgets what stood two lines
   * above */
  private def case_[R[_]](p: Passage, j: Json)(using In[Llm, R]): Option[Term] ! R =
    val known = scala.util.Try(j("only_if")).toOption.exists { case _: Json.Obj => true; case _ => false }
    val lines = p.text.replaceAll("([.!?])\\s+", "$1\n").split("\n").map(_.trim).filter(_.length >= 12).toVector
    if known || j("kind").string != "formula" || lines.isEmpty then pure(None) else
      val numbered = lines.zipWithIndex.map((l, i) => s"${i + 1}. $l").mkString("\n")
      val text = s"The passage, its sentences numbered:\n$numbered" +
        s"\n\nThe law `${j("sentence").string}` was read from \"${j("quote").string}\". Does it hold in " +
        "every situation where these quantities are, or only in a case one of the sentences names? `line`: the " +
        "number of that sentence, 0 if it holds always or no sentence names the case. `condition`: the case in full, plain " +
        "words that can be asked of any situation. `compares`: where the case is " +
        "that one quantity is far below, below, above " +
        "or far above another, those two in the words of the law, the speed of light as `speed_of_light`; else its " +
        "`relation` is none.\nReply as {\"condition\":\"…\",\"line\":0,\"compares\":{\"quantity\":\"\"," +
        "\"relation\":\"none\",\"than\":\"\"}}."
      val schema = "{\"type\":\"object\",\"properties\":{\"condition\":{\"type\":\"string\"},\"line\":{\"enum\":[" +
        s"${(0 to lines.size).mkString(",")}]},$compares},\"required\":[\"condition\",\"line\",\"compares\"]," +
        "\"additionalProperties\":false}"
      Llm.complete[R](held(say(text, 200), "case", schema)).map(f => scala.util.Try {
        val r = Json.fromText(f.reply.content)
        lines.lift(r("line").render.toInt - 1).map(l => compared(r, l).getOrElse(
          Compile.condition(r("condition").string.stripSuffix("."), l)))
      }.toOption.flatten)

  /** WHERE A LAW ENDS: a passage may say it far from the law, "F = ma breaks down near the speed of light". Asked only
   * of the sentences that may say so, apart from the case: a law has both */
  private def ends[R[_]](p: Passage, j: Json, known: Vector[Key])(using In[Llm, R]): Option[Term] ! R =
    val than = known.filter(_.arity == 0).map(_.name)
    val lines = p.text.replaceAll("([.!?])\\s+", "$1\n").split("\n").map(_.trim).filter(l => l.length >= 12 &&
      Compare.mayEnd(l)).toVector
    if j("kind").string != "formula" || lines.isEmpty || than.isEmpty then pure(None) else
      val text = s"The law `${j("sentence").string}` was read from \"${j("quote").string}\". Sentences of the same " +
        s"passage:\n${lines.zipWithIndex.map((l, i) => s"${i + 1}. $l").mkString("\n")}\n\nDoes one of them say that " +
        "this very law, not another one, holds only while a quantity is far below, below, above or far above another " +
        "(as when it breaks down near it, or is an approximation for small ones)? " +
        "A law that holds everywhere has none. " +
        "`line`: the number of that sentence, or 0. " +
        s"`quantity`: in words, as velocity or mass; `than`: one of ${than.mkString(", ")}.\n" +
        "Reply as {\"line\":0,\"quantity\":\"\",\"relation\":\"none\",\"than\":\"\"}."
      val schema = "{\"type\":\"object\",\"properties\":{\"line\":{\"enum\":[" +
        s"${(0 to lines.size).mkString(",")}]},\"quantity\":{\"type\":\"string\"},\"relation\":{\"enum\":[" +
        s"${("none" +: Compare.names).map(n => s"\"$n\"").mkString(",")}]},\"than\":{\"enum\":[" +
        s"${("" +: than).map(n => s"\"$n\"").mkString(",")}]}},\"required\":[\"line\",\"quantity\",\"relation\"," +
        "\"than\"],\"additionalProperties\":false}"
      Llm.complete[R](held(say(text, 200), "ends", schema)).map(f => scala.util.Try {
        val r = Json.fromText(f.reply.content)
        lines.lift(r("line").render.toInt - 1).flatMap(compared(Json.obj("compares" -> r), _))
      }.toOption.flatten)

  def say(text: String, maxTokens: Int): Ask = Ask(Vector(Json.obj("role" -> Json.Str("user"),
    "content" -> Json.Str(text))), maxTokens = maxTokens, sampling = Sampling(temperature = Some(0.0)))

  def by[R[_], Rest[_], A](p: A ! R)(using Split[Read, R, Rest], In[Llm, Rest]): A ! Rest =
    handle(p, Handler.general[Read, Rest, A, A](pure)([X] => (op: Read[X], k: X => A ! Rest) => op match
      case Read.Propose(passage, known, refused) =>
        Llm.complete[Rest](held(say(task(passage, known, refused), 4000), "sentences", form)).flatMap(f =>
          items(f.reply.content).foldLeft(pure[Vector[String], Rest](Vector.empty))((acc, j) => acc.flatMap(all =>
            case_[Rest](passage, j).flatMap(c => ends[Rest](passage, j, known).map(e => all :+ sentence(j, c, e))))))
            .flatMap(k)))

  /** `holds(Condition)` ASKED OF WHAT A QUESTION TELLS: yes, no, or, when the reply cannot be read, not known.
   * `zeros`: what the question tells to be 0 */
  def holds[Rest[_]](question: String, zeros: Set[String] = Set.empty)(using In[Llm, Rest]): Worlds.Handles[Rest] =
    case (goal @ Term.Struct("holds", Vector(Term.Text(what))), _) =>
      val text = s"A question: $question\n\n" + (if what.startsWith(Joined.ofLaw) then
          s"May it be taken in this question that: $what?\nThink of everything that acts there, a machine or a " +
          "person too. What the question leaves unsaid may be taken in the law's favour; what it says may not be put " +
          // "only halving is needed, and not the decay constant" was a no to the law of decay
          "aside. That the question can be answered without the law is no reason for a no." +
          (if what.contains(Joined.onlyIf) then
            // it said no to a law for holding in more cases than its book tells, and yes for the same reason
            " Judge only the case after `only if`: yes if it is, or may be, the case of this question; no if the " +
              "question tells of another case, or what it tells of cannot be in that case. That the law would hold " +
              "in other cases too is no reason for a no."
          else "") + " Do not solve the question.\n"
        else s"May it be taken in this question that: $what?\n" +
          (if Joined.ofOne(what) then
            // that both numbers are told was reason enough for it: a crate a crane lifts does not fall
            "Do not solve the question. Think of what happens there and of everything that acts there, a machine or a " +
              "person too. Say `no` if the two would then not be one and the same, or if the question tells " +
              "against it.\n" +
              // "it gets no heat, so heat is no energy added": that there is none was taken for a no
              zeros.toVector.sorted.filter(z => s"\\b$z\\b".r.findFirstIn(what).nonEmpty).map(z =>
                s"The question tells that the ${z.replace('_', ' ')} is 0. That is a number as any other: that " +
                  "there is none of it is no reason for a no.\n").mkString
          else "Do not solve the question. Say `no` only if what the question tells is against it.\n")) +
        "Reply as {\"why\":\"…\",\"answer\":\"yes\"}, the reason in a few words."
      val schema = "{\"type\":\"object\",\"properties\":{\"why\":{\"type\":\"string\"},\"answer\":{\"enum\":" +
        "[\"yes\",\"no\"]}},\"required\":[\"why\",\"answer\"],\"additionalProperties\":false}"
      Llm.complete[Rest](held(say(text, 300), "holds", schema)).map(f =>
        scala.util.Try(Json.fromText(f.reply.content)("answer").string).toOption match
          case Some("yes") => World.Reply.of(goal)
          case Some("no") => World.Reply(Vector.empty)
          case _ => World.Reply.unknown(s"the model did not say whether $what"))

  /** the model as the world's `llm` and `choose` */
  def world[Rest[_]](using In[Llm, Rest]): Worlds.Handles[Rest] = Worlds.model[Rest]((question, options) =>
    val text = if options.isEmpty then question + "\nAnswer in a few words."
      else s"$question\nAnswer with one of these, letter for letter, or none:\n${options.mkString("\n")}"
    Llm.complete[Rest](say(text, 200)).map(f => Some(f.reply.content.trim).filter(_.nonEmpty)))
