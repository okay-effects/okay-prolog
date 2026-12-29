# okay-prolog

A book becomes a program, and a language model runs it: the model reads the question and names the goal; clauses,
solvers, a memory or another model answer it; every answer says what it rests on.

```
sbt "qwen/run compile examples/ships.txt runs/ships"      # the model on :8090 reads, the book judges
sbt "qwen/run ask runs/ships/qwen4 'What is the mass of 3 cubic metres of oak?'"
sbt "qwen/run goal runs/ships/qwen4 'carries(X, sailor)'"  # with no model
```

The design, what is built and what is not: [specs/concept.md](specs/concept.md).

## Build

`core` (the language) and `llm` (a model as the handler of reading and choosing) build from published libraries, for the
JVM and Scala Native: `sbt coreJVM/test llmJVM/test`. `qwen` (the logic as weights, the command line) also needs
[okay-inlay](https://github.com/okay-effects/okay-inlay), which is on no Maven repository yet: clone it and run
`sbt publishLocal` there first.

As a library, for the JVM and Scala Native:

```scala
resolvers += "okay-prolog" at "https://okay-effects.github.io/okay-prolog/maven"
libraryDependencies += "io.github.okay-effects" %% "okay-prolog-llm" % "0.1.0"   // or okay-prolog, the language alone
```

An early work: what was measured, on how little, and what does not work yet is in the design, §10.

## Licence

Apache-2.0. The two chapters in `examples/physics/*.txt` are from Wikibooks, by its contributors, under CC BY-SA 4.0;
each file begins with its address.
