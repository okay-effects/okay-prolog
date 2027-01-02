package okay.prolog.code

import okay.scala3.*
import java.nio.file.{Files, Path}

/** git's part of a checkout, on one made here; the index's part wants symdex and a compiled project */
class CheckoutSuite extends munit.FunSuite:
  private def git(dir: Path, args: String*): Unit =
    val p = ProcessBuilder(("git" +: args)*).directory(dir.toFile).redirectErrorStream(true).start()
    val said = String(p.getInputStream.readAllBytes())
    assertEquals(p.waitFor(), 0, said)
  private def asked[X](dir: Path, op: Code[X]): X =
    val c = Checkout(dir)
    try run(c.on[Code, Pure, X](perform[Code](op).into[Code])) finally c.close()

  test("what differs from the last commit, and every source file, compiled or not") {
    val dir = Files.createTempDirectory("checkout")
    def put(f: String, text: String): Unit =
      Files.createDirectories(dir.resolve(f).getParent)
      Files.writeString(dir.resolve(f), text)
    git(dir, "init", "-q")
    for f <- Vector("src/A.scala", "src/B.scala", "project/Build.scala", "src/resources/C.java", "src/note.txt") do
      put(f, "one")
    git(dir, "add", ".")
    git(dir, "-c", "user.name=t", "-c", "user.email=t@t", "-c", "commit.gpgsign=false", "commit", "-q", "-m", "one")
    assertEquals(asked(dir, Code.Changed), Right(Vector.empty))
    put("src/A.scala", "two")
    put("src/With space.scala", "new")
    assertEquals(asked(dir, Code.Changed), Right(Vector("src/A.scala", "src/With space.scala")))
    assertEquals(asked(dir, Code.Sources).map(_.toSet),
      Right(Set("src/A.scala", "src/B.scala", "src/With space.scala")))
  }

  test("a program that has asked for its time is told so, and not answered no") {
    val c = Checkout(Files.createTempDirectory("slow"), _ => fail("asked after its time"), seconds = 0)
    val a = run(c.on[Code, Pure, Either[String, Vector[Map[String, String]]]](
      perform[Code](Code.Ask("defined_in(S, F)")).into[Code]))
    assert(a.left.exists(_.contains("narrower")), a)
  }

  test("where there is no git, it is said so") {
    assert(asked(Files.createTempDirectory("plain"), Code.Changed).isLeft)
  }
