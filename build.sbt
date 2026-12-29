/** okay-prolog: Prolog whose predicates are operations and whose solvers, models and memory are their handlers
 * (specs/concept.md) */
ThisBuild / organization := "io.github.okay-effects"
ThisBuild / version := "0.1.0"
ThisBuild / scalaVersion := "3.3.8"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all", "-Werror")
ThisBuild / resolvers ++= Seq("okay-scala" at "https://okay-effects.github.io/okay-scala/maven",
  "okay-llm" at "https://okay-effects.github.io/okay-llm/maven",
  "okay-calc" at "https://okay-effects.github.io/okay-calc/maven",
  "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
  "okay-frames" at "https://okay-effects.github.io/okay-frames/maven")

val effects = "io.github.okay-effects"
val munit = "org.scalameta" %% "munit" % "1.2.3" % Test

/** the language, its engine, the bits of meaning, the compiler of books: no device, no network */
lazy val core = project.settings(name := "okay-prolog",
  libraryDependencies ++= Seq(effects %% "okay-scala" % "0.1.1", effects %% "okay-calc" % "0.1.0", munit))

/** a language model over HTTP as the handler of `llm`, `choose` and the compiler's reading */
lazy val llm = project.dependsOn(core).settings(name := "okay-prolog-llm",
  libraryDependencies += effects %% "okay-llm" % "0.1.0", fork := true,
  run / baseDirectory := (ThisBuild / baseDirectory).value)

/** THE PROGRAM IN A FORM QWEN3 AND QWEN4 EXECUTE (specs/concept.md §6): the finite logic as weights, the rest as calls */
lazy val qwen = project.dependsOn(core, llm).settings(name := "okay-prolog-qwen",
  libraryDependencies ++= Seq(effects %% "okay-inlay" % "0.1.0", effects %% "okay-llm-qwen" % "0.1.0", munit),
  fork := true, run / baseDirectory := (ThisBuild / baseDirectory).value)

lazy val root = (project in file(".")).aggregate(core, llm, qwen).settings(publish / skip := true)
