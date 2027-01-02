package okay.prolog.code

import okay.llm.{HttpBackend, Llm}
import okay.prolog.*
import okay.scala3.*
import java.nio.file.{Files, Path}

/** `goal <checkout> <goal> [rules.pl]`: with a model only where the goal asks `about`. `ask <checkout> <question>`: the
 * model names the goal */
object Main:
  private def model = HttpBackend(sys.env.getOrElse("LLM_URL", "http://127.0.0.1:8090/v1"),
    sys.env.getOrElse("LLM_MODEL", "plain/mlx-community/Qwen4-35B-A3B-oQ4e-mtp"))
  private def right[A](e: Either[String, A]): A = e.fold(why => { System.err.println(why); sys.exit(1) }, identity)

  def main(args: Array[String]): Unit = args.toVector match
    case Vector("goal", root, goal, more*) =>
      val rules = more.map(f => right(Rules.parse(Files.readString(Path.of(f))))).foldLeft(Code.prelude)(_ ++ _)
      println(answer(root, rules, right(Parse.term(goal))))
    case Vector("ask", root, question) =>
      println(run(Llm.on(model)(Question.read[Llm](question))).fold(identity, answer(root, Code.prelude, _)))
    case _ => println("goal <checkout> <goal> [rules.pl …] | ask <checkout> <question>")

  private def answer(root: String, rules: Rules, goal: Term): String =
    val checkout = Checkout(Path.of(root).toAbsolutePath)
    try Question.told(goal, run(Llm.on[Llm, Pure, Answers](model)(checkout.on[Llm + Code, Llm, Answers](
      Code.ask[Llm + Code](rules, goal)(Code.reader[Llm + Code])))))
    finally checkout.close()
