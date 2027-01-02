package okay.prolog.code

import okay.scala3.*
import java.nio.file.{Files, Path}

/** the door, by a program that says what symdex would */
class SymdexSuite extends munit.FunSuite:
  private def text(id: Int, said: String) =
    s"""{"jsonrpc":"2.0","id":$id,"result":{"content":[{"type":"text","text":"$said"}]}}"""
  private val hello = """{"jsonrpc":"2.0","id":1,"result":{}}"""
  /** a line read, then the lines said to it */
  private def speaks(turns: Vector[String]*): Process =
    val f = Files.createTempFile("symdex", ".sh")
    Files.writeString(f, turns.map(said => "read line\n" + said.map(l => s"printf '%s\\n' '$l'\n").mkString).mkString)
    ProcessBuilder("/bin/sh", f.toString).start()
  // the second line read is the word that the client is ready, and wants no answer
  private def asked[A](said: String*)(f: Symdex => Either[String, A]): Either[String, A] =
    Symdex.of(speaks(Vector(hello), Vector.empty, said.toVector)).flatMap(s => try f(s) finally s.close())

  test("a question has its own answer, whatever else is said") {
    val answers = """{\"answers\":[{\"X\":\"A.f\"},{\"X\":\"B.g\"}]}"""
    assertEquals(asked("no json", text(7, "of another"), text(2, answers))(_.query("calls(X, _)")),
      Right(Vector(Map("X" -> "A.f"), Map("X" -> "B.g"))))
  }

  test("what was not found out is no empty answer") {
    assertEquals(asked(text(2, """{\"error\":\"no relation foo\"}"""))(_.query("foo(X)")), Left("no relation foo"))
    assert(asked(text(2, "not json"))(_.query("calls(X, _)")).isLeft)
    assertEquals(asked()(_.query("calls(X, _)")), Left("symdex ended without an answer"))
    assert(Symdex.of(speaks()).isLeft)
  }

  test("the edited sources are all named, and not the first ten as in the status") {
    val files = Vector.tabulate(12)(i => s"a/A$i.scala")
    val quoted = files.map(f => s"""\\"$f\\"""").mkString(",")
    val said = text(2, s"""{\\"edited\\":[$quoted],\\"unseen\\":[],\\"answers\\":[]}""")
    assertEquals(asked(said)(_.edited), Right(files))
    assertEquals(asked(text(2, """{\"answers\":[]}"""))(_.edited), Right(Vector.empty))
    assert(asked(text(2, """{\"error\":\"nothing is indexed here\"}"""))(_.edited).isLeft)
  }

  test("the text of a definition is given; of one whose file was edited since, it is not found out") {
    def shown(said: String) =
      val c = Checkout(Path.of("."), _ => Symdex.of(speaks(Vector(hello), Vector.empty, Vector(text(2, said)))))
      try run(c.on[Code, Pure, Either[String, String]](perform[Code](Code.Text("A.f")).into[Code])) finally c.close()
    val head = "A.f  a/A.scala:3:7  (1 lines)"
    val line = "    3    def f = \\\"  EDITED SINCE IT WAS COMPILED\\\""
    assert(shown(s"$head\\n$line").exists(_.contains("def f")), "its own words are no mark of symdex's")
    assertEquals(shown(s"$head\\n  EDITED SINCE IT WAS COMPILED: these lines\\n$line"),
      Left("the file of A.f was edited since it was compiled"))
  }
