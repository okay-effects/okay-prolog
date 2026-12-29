package okay.prolog.qwen

import okay.inlay.{Compile as Weigh, Forward, HeadW, Horn, Layout, LayerW, MlpW, Val, Weights}
import okay.llm.qwen.Safetensors
import okay.prolog.*
import java.nio.{ByteBuffer, ByteOrder}

/** THE FINITE LOGIC OF A PROGRAM: its rules with every variable a name there is. `outside` are the predicates that
 * stay with the solver, and why: they compute, ask the world, deny, or call one that does */
final case class Ground(facts: Vector[Term], rules: Vector[(Clause, Vector[Term], Term)], outside: Map[Key, String],
    sources: Map[Term, Option[Source]]):
  lazy val atoms: Vector[Term] = (facts ++ rules.flatMap((_, ps, c) => ps :+ c)).distinct

object Ground:
  private def goals(t: Term): Either[String, Vector[Term.Struct]] = t match
    case Term.Struct(",", Vector(a, b)) => for x <- goals(a); y <- goals(b) yield x ++ y
    case Term.Struct("true", Vector()) => Right(Vector.empty)
    case s: Term.Struct => Either.cond(!Solve.words(Key(s.name, s.args.size)), Vector(s), s"it uses ${s.name}")
    case other => Left(s"$other is not a goal")

  def of(rules: Rules, most: Int = Horn.MaxRules): Either[String, Ground] =
    def flat(t: Term) = t match { case Term.Struct(_, args) => args.forall {
      case Term.Struct(_, inner) => inner.isEmpty; case _ => true }; case _ => true }
    val read = rules.clauses.map(c => c -> goals(c.body))
    val first: Map[Key, String] = (rules.byKey.keySet ++ rules.solvers.keySet ++ rules.effects.keySet).flatMap(k =>
      if rules.effects.contains(k) then Some(k -> "it is asked of the world")
      else if rules.solvers.contains(k) then Some(k -> "it is computed")
      else read.filter(_._1.key == k).collectFirst {
        case (_, Left(why)) => k -> why
        case (c, Right(gs)) if !(c.head +: gs).forall(flat) => k -> "it builds terms"
        case (c, Right(gs)) if c.head.vars.exists(v => !gs.exists(_.vars.contains(v))) =>
          k -> "its head is open" }).toMap
    def spread(out: Map[Key, String]): Map[Key, String] =
      val more = read.collect { case (c, Right(gs)) if !out.contains(c.key) => gs.map(g => Key(g.name, g.args.size))
        .find(k => out.contains(k) || !rules.byKey.contains(k)).map(k => c.key -> s"it asks $k") }.flatten.toMap
      if more.isEmpty then out else spread(out ++ more)
    val outside = spread(first)
    val in = read.collect { case (c, Right(gs)) if !outside.contains(c.key) => (c, gs) }
    val facts = in.collect { case (c, Vector()) => c.head: Term }.distinct
    def matched(p: Term, t: Term, at: Map[Term, Term]): Option[Map[Term, Term]] = (p, t) match
      case (v: Term.Var, _) => at.get(v).fold(Some(at.updated(v, t)))(x => Option.when(x == t)(at))
      case (Term.Struct(n, xs), Term.Struct(m, ys)) if n == m && xs.size == ys.size =>
        xs.zip(ys).foldLeft(Option(at)) { case (acc, (x, y)) => acc.flatMap(matched(x, y, _)) }
      case _ => Option.when(p == t)(at)
    def put(t: Term, at: Map[Term, Term]): Term = t match
      case Term.Struct(n, args) => Term.Struct(n, args.map(put(_, at)))
      case v => at.getOrElse(v, v)
    def grow(known: Vector[Term]): Either[String, Vector[(Clause, Vector[Term], Term)]] =
      val made = in.filter(_._2.nonEmpty).flatMap((c, gs) =>
        gs.foldLeft(Vector(Map.empty[Term, Term]))((ats, g) => ats.flatMap(at => known.flatMap(matched(g, _, at))))
          .map(at => (c, gs.map(put(_, at)).distinct, put(c.head, at)))).distinct
        .filter((_, ps, h) => !ps.contains(h))
      val more = (known ++ made.map(_._3)).distinct
      if made.size > most then Left(s"more than $most rules once its variables are names")
      else if more.size > Horn.MaxAtoms then Left(s"more than ${Horn.MaxAtoms} facts once its variables are names")
      else if more.size == known.size then Right(made) else grow(more)
    grow(facts).map(Ground(facts, _, outside, in.collect { case (c, Vector()) => (c.head: Term) -> c.from }.toMap))

/** THE LOGIC AS WEIGHTS: okay-inlay's recurrent block, two transformer layers run until nothing is added. The facts
 * are its input, so other facts need no other weights */
final class Block(val ground: Ground, given_ : Option[Vector[LayerW]] = None):
  private val names = ground.atoms.map(_.toString)
  private val horn = Horn.Block(names, ground.rules.zipWithIndex.map { case ((_, ps, c), i) =>
    Horn.Rule(s"r$i", ps.map(_.toString), c.toString) })
  val weights: Weights = given_.fold(Weigh(horn.program))(Weights(Layout.of(horn.program), _, horn.program.maxLen))

  /** what follows, and what each rests on: the words of the rules it went by which no example proves */
  def run(facts: Set[Term]): Map[Term, Vector[Assumption]] =
    val byName = ground.atoms.map(t => t.toString -> t).toMap
    def round(known: Map[String, Vector[Assumption]]): Map[String, Vector[Assumption]] =
      val out = Forward.run(horn.program, weights, Vector(Map(horn.known.name -> Val.M(known.keySet)))).head
      val next = out(horn.next.name) match { case Val.M(xs) => xs; case other => sys.error(s"a set expected: $other") }
      val fired = ground.rules.zip(horn.fired).flatMap { case ((c, ps, _), f) => out(f.name) match
        case Val.C(Some(a)) if !known.contains(a) =>
          Some(a -> (stated(c.from) ++ ps.flatMap(p => known(p.toString))).distinct)
        case _ => None }
      val more = known ++ fired.distinctBy(_._1)
      require(more.keySet == next, "the block's facts are not those of the rules that fired")
      if more.size == known.size then known else round(more)
    round(facts.map(f => f.toString -> stated(ground.sources.getOrElse(f, None))).toMap).map((n, a) => byName(n) -> a)
  private def stated(s: Option[Source]) = s.filter(_.kind != "proved").map(s => Assumption(s.kind, s.quote)).toVector

  def tensors: Vector[(String, String, Vector[Int], Array[Byte])] = weights.layers.zipWithIndex.flatMap { (l, i) =>
    l.heads.zipWithIndex.flatMap((h, j) => Vector(Block.matrix(s"block.layers.$i.heads.$j.qk", h.qk),
      Block.matrix(s"block.layers.$i.heads.$j.ov", h.ov))) ++
      Vector(Block.matrix(s"block.layers.$i.mlp.w1", l.mlp.w1), Block.matrix(s"block.layers.$i.mlp.w2", l.mlp.w2)) }

object Block:
  def bytes(name: String, s: String): (String, String, Vector[Int], Array[Byte]) =
    val b = s.getBytes("UTF-8"); (name, "U8", Vector(b.length), b)
  def ints(name: String, xs: Vector[Int]): (String, String, Vector[Int], Array[Byte]) =
    val b = ByteBuffer.allocate(xs.size * 4).order(ByteOrder.LITTLE_ENDIAN)
    xs.foreach(b.putInt); (name, "U32", Vector(xs.size), b.array)
  private def matrix(name: String, m: Array[Array[Float]]) =
    val b = ByteBuffer.allocate(m.map(_.length).sum * 4).order(ByteOrder.LITTLE_ENDIAN)
    m.foreach(_.foreach(b.putFloat)); (name, "F32", Vector(m.length, m.headOption.fold(0)(_.length)), b.array)

  /** the block of a file: its weights are the file's, nothing is compiled again */
  def from(ground: Ground, st: Safetensors): Block =
    def read(name: String) =
      val xs = st.floats(name); val cols = st.shape(name)(1)
      if cols == 0 then Array.empty[Array[Float]] else xs.grouped(cols).toArray
    val layers = Iterator.from(0).takeWhile(i => st.has(s"block.layers.$i.mlp.w1")).map { i =>
      LayerW(Iterator.from(0).takeWhile(j => st.has(s"block.layers.$i.heads.$j.qk")).map(j =>
        HeadW(read(s"block.layers.$i.heads.$j.qk"), read(s"block.layers.$i.heads.$j.ov"))).toVector,
        MlpW(read(s"block.layers.$i.mlp.w1"), read(s"block.layers.$i.mlp.w2"))) }.toVector
    Block(ground, Some(layers))
