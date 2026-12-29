package okay.prolog.qwen

import okay.effects.json.Json
import okay.llm.qwen.{Safetensors, Tokenizer}
import okay.prolog.*
import okay.prolog.llm.{Functions, Program}
import okay.scala3.*
import java.nio.file.{Files, Path}

/**
 * A PROGRAM AS QWEN3 AND QWEN4 EXECUTE IT (specs/concept.md §6), a directory beside the model's own:
 *   model.safetensors  `block.*` the finite logic as exact weights; `names.*` each name's token ids in the host's
 *                      vocabulary and its path of meaning; `program` the text all of it was made from
 *   tools.json         its predicates as the functions both models' chat templates take
 *   config.json        whose vocabulary it is, what runs as weights and what is asked of the solver, and why
 */
final case class Package(rules: Rules, ground: Ground, block: Option[Block]) extends Program:
  /** the goal's answers: by the weights when all it asks is in them, else by the solver */
  def answer(goal: Term): Answers = (goal, block) match
    case (g: Term.Struct, Some(b)) if ground.atoms.exists(Package.key(_) == Key(g.name, g.args.size)) &&
        !ground.outside.contains(Key(g.name, g.args.size)) =>
      val all = b.run(ground.facts.toSet)
      val as = Rules.none.copy(clauses = all.keys.toVector.collect { case s: Term.Struct =>
        Clause(s, Term.atom("true"), None) })
      val got = Solve.alone(as, g)
      def rests(w: Answer) =
        all.collectFirst { case (t, because) if t == fill(g, w.values) => because }.getOrElse(Vector.empty)
      got.copy(ways = got.ways.map(w => w.copy(because = rests(w))),
        open = if all.keys.exists(Package.key(_) == Key(g.name, g.args.size)) then got.open else Vector.empty)
    case _ => Solve.alone(rules, goal)
  /** the same, what is asked of the world answered by `world` */
  def ask[Rest[_]](goal: Term)(world: Worlds.Handles[Rest]): Answers ! Rest = goal match
    case g: Term.Struct if ground.atoms.exists(Package.key(_) == Key(g.name, g.args.size)) => pure(answer(goal))
    case _ => Solve.ask[Rest](rules, goal)(Worlds.all[Rest](world))
  private def fill(t: Term, at: Map[String, Term]): Term = t match
    case Term.Var(n, _) => at.getOrElse(n, t)
    case Term.Struct(n, args) => Term.Struct(n, args.map(fill(_, at)))
    case other => other

  def save(dir: Path, host: String, tokenizer: Option[Tokenizer]): Unit =
    Files.createDirectories(dir)
    val names = rules.meanings.paths.keys.toVector.sorted
    val ids = tokenizer.toVector.flatMap(t => names.map(n =>
      t.encode(" " + n.takeWhile(_ != '#').replace('_', ' ')).toVector))
    val tensors = Vector(Block.bytes("program", rules.text), Block.bytes("names", names.mkString("\n")),
      Block.bytes("names.meaning", names.map(rules.meanings.paths).mkString("\n"))) ++
      Option.when(ids.nonEmpty)(Vector(Block.ints("names.rows", ids.scanLeft(0)(_ + _.size)),
        Block.ints("names.ids", ids.flatten))).toVector.flatten ++ block.toVector.flatMap(_.tensors)
    Files.write(dir.resolve("model.safetensors"), Safetensors.write(tensors))
    Files.writeString(dir.resolve("tools.json"), Json.Arr(Functions.of(rules).map(_.json)).render)
    Files.writeString(dir.resolve("config.json"), Json.obj("model_type" -> Json.Str("okay-prolog"),
      "host" -> Json.Str(host), "atoms" -> Json.Num(ground.atoms.size), "rules" -> Json.Num(ground.rules.size),
      "by_solver" -> Json.obj(ground.outside.toVector.sortBy(_._1.toString)
        .map((k, why) => k.toString -> Json.Str(why))*)).render)

object Package:
  private def key(t: Term): Key = t match { case Term.Struct(n, as) => Key(n, as.size); case _ => Key("", 0) }

  def of(rules: Rules): Either[String, Package] = Ground.of(rules).map(g =>
    Package(rules, g, Option.when(g.rules.nonEmpty)(Block(g))))

  def load(dir: Path): Either[String, Package] =
    val st = Safetensors(Files.readAllBytes(dir.resolve("model.safetensors")))
    for
      rules <- Rules.parse(String(st.raw("program"), "UTF-8"))
      ground <- Ground.of(rules)
    yield Package(rules, ground, Option.when(st.has("block.layers.0.mlp.w1"))(Block.from(ground, st)))
