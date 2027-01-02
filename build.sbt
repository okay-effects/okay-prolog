/** okay-prolog: Prolog whose predicates are operations and whose solvers, models and memory are their handlers
 * (specs/concept.md) */
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}

ThisBuild / organization := "io.github.okay-effects"
ThisBuild / version := "0.1.0"
ThisBuild / scalaVersion := "3.3.8"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all", "-Werror")
ThisBuild / resolvers ++= Seq("okay-scala" at "https://okay-effects.github.io/okay-scala/maven",
  "okay-llm" at "https://okay-effects.github.io/okay-llm/maven",
  "okay-calc" at "https://okay-effects.github.io/okay-calc/maven",
  "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
  "okay-frames" at "https://okay-effects.github.io/okay-frames/maven")
ThisBuild / homepage := Some(url("https://github.com/okay-effects/okay-prolog"))
ThisBuild / licenses := List("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0.txt"))
ThisBuild / versionScheme := Some("early-semver")

/** RELEASES, ON GITHUB PAGES: `sbt publish` writes into `target/pages-maven/` (RELEASING.md) */
val pagesRepository = settingKey[File]("the Maven repository a release is written to, for GitHub Pages")
ThisBuild / pagesRepository := (ThisBuild / baseDirectory).value / "target" / "pages-maven"
ThisBuild / publishTo := Some(MavenCache("pages", (ThisBuild / pagesRepository).value))
ThisBuild / Compile / packageDoc / publishArtifact := false

val effects = "io.github.okay-effects"

/** the language, its engine, the bits of meaning, the compiler of books: no device, no network */
lazy val core = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("core"))
  .settings(name := "okay-prolog", libraryDependencies ++= Seq(effects %%% "okay-scala" % "0.1.1",
    effects %%% "okay-calc" % "0.1.0", "org.scalameta" %%% "munit" % "1.2.3" % Test))

/** a language model as the handler of `llm`, `choose` and the compiler's reading; a question read into the program's
 * functions. Native too: okay-mlx's gateway asks programs in its own process */
lazy val llm = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("llm")).dependsOn(core)
  .settings(name := "okay-prolog-llm", libraryDependencies ++= Seq(effects %%% "okay-llm" % "0.1.0",
    "org.scalameta" %%% "munit" % "1.2.3" % Test))

/** a checkout asked as a book is: the compiler's index, git and a model as handlers (specs/concept.md §11) */
lazy val code = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("code")).dependsOn(llm)
  .settings(name := "okay-prolog-code", libraryDependencies += "org.scalameta" %%% "munit" % "1.2.3" % Test)

/** THE PROGRAM IN A FORM QWEN3 AND QWEN4 EXECUTE (specs/concept.md §6): the finite logic as weights, the rest as calls */
lazy val qwen = project.dependsOn(core.jvm, llm.jvm).settings(name := "okay-prolog-qwen",
  // okay-inlay is on no Maven repository yet
  publish / skip := true,
  libraryDependencies ++= Seq(effects %% "okay-inlay" % "0.1.0", effects %% "okay-llm-qwen" % "0.1.0",
    "org.scalameta" %% "munit" % "1.2.3" % Test),
  fork := true, run / baseDirectory := (ThisBuild / baseDirectory).value)

lazy val root = (project in file(".")).aggregate(core.jvm, core.native, llm.jvm, llm.native, code.jvm,
  code.native, qwen).settings(publish / skip := true)
