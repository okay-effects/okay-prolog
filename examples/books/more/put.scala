//> using scala 3.3.8
import java.nio.file.*
/** A BOOK'S PROGRAM WITH WHAT WAS ADDED BY HAND: `scala-cli run put.scala -- <book.pl> <more.pl> <out.pl>`. A line
 * `% instead of: name/places` in the additions takes the laws of that name and number of places out of the program */
@main def put(book: String, more: String, out: String) =
  val added = Files.readString(Path.of(more))
  val instead = "(?m)^% instead of: ([a-z0-9_]+)/([0-9]+)$".r.findAllMatchIn(added)
    .map(m => m.group(1) -> m.group(2).toInt).toVector
  def of(line: String, name: String, places: Int) = line.startsWith(s":- solver($name(") &&
    line.drop(s":- solver($name(".length).takeWhile(_ != ')').count(_ == ':') == places
  val (gone, kept) = Files.readString(Path.of(book)).linesIterator.toVector
    .partition(l => instead.exists((n, k) => of(l, n, k)))
  instead.foreach((n, k) => require(gone.exists(of(_, n, k)), s"the book has no law $n/$k"))
  Files.writeString(Path.of(out), (kept :+ "").mkString("\n") + added)
  println(s"$out: ${gone.size} laws taken out, ${added.linesIterator.count(_.startsWith(":-"))} declarations added")
