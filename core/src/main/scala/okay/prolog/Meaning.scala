package okay.prolog

/**
 * THE BITS OF MEANING (specs/concept.md §4): each name has a path in one tree of meanings, `0110…`; the longer the
 * beginning two paths share, the nearer the two names. A name with several meanings has a path for each: `bank#1`,
 * `bank#2`. Bits propose, they never prove: whatever is taken by nearness is an assumption of the answer.
 */
final case class Meanings(paths: Map[String, String]):
  private lazy val senses: Map[String, Vector[String]] =
    paths.toVector.filter(_._1.contains('#')).groupMap(_._1.takeWhile(_ != '#'))(_._2)
  private def of(name: String): Vector[String] = paths.get(name).toVector ++ senses.getOrElse(name, Vector.empty)
  /** how many bits the two share from the top, if both have a path */
  def shared(a: String, b: String): Option[Int] =
    (for x <- of(a); y <- of(b) yield x.zip(y).takeWhile(_ == _).size).maxOption
  def near(a: String, b: String, bits: Int): Boolean = shared(a, b).exists(_ >= bits)
  def ++(other: Meanings): Meanings = Meanings(paths ++ other.paths)

object Meanings:
  val none: Meanings = Meanings(Map.empty)

  /** THE TREE from vectors, whoever made them (a ready model, a book's own counts): each group cut in two by its two
   * farthest directions, `depth` times; the first bits are the coarse ones */
  def of(vectors: Map[String, Array[Float]], depth: Int): Meanings =
    type Named = (String, Array[Float])
    def dot(a: Array[Float], b: Array[Float]) = a.indices.map(i => a(i).toDouble * b(i)).sum
    def unit(a: Array[Float]) = { val n = math.sqrt(dot(a, a)); if n == 0 then a else a.map(x => (x / n).toFloat) }
    def centre(xs: Vector[Named]) = unit(xs.head._2.indices.map(i => xs.map(_._2(i)).sum).toArray)
    def halves(xs: Vector[Named]): (Vector[Named], Vector[Named]) =
      val far = xs.minBy(x => dot(x._2, centre(xs)))._2
      val other = xs.minBy(x => dot(x._2, far))._2
      def part(a: Array[Float], b: Array[Float]) = xs.partition(x => dot(x._2, a) >= dot(x._2, b))
      (1 to 10).foldLeft(part(far, other)) { case ((l, r), _) =>
        if l.isEmpty || r.isEmpty then (l, r) else part(centre(l), centre(r)) }
    def paths(xs: Vector[Named], path: String): Vector[(String, String)] =
      if path.length == depth || xs.size < 2 then xs.map(_._1 -> path.padTo(depth, '0'))
      else
        val (l, r) = halves(xs)
        if l.isEmpty || r.isEmpty then xs.map(_._1 -> path.padTo(depth, '0'))
        else paths(l, path + "0") ++ paths(r, path + "1")
    if vectors.isEmpty then none
    else Meanings(paths(vectors.toVector.sortBy(_._1).map((n, v) => n -> unit(v)), "").toMap)
