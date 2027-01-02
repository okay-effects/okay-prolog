# AGENTS.md — okay-prolog

A Prolog whose predicates are operations and whose solvers, models and memory are their handlers; a compiler of books
into it; a package Qwen3 and Qwen4 execute. Read `specs/concept.md` first: the design changes there before the code.
Work from `SPRINT.md`.

- `core`: the language, the engine (`Solve`), the bits (`Meanings`), the compiler (`Compile`). No device, no network.
- `llm`: a model over okay-llm as the handler of `Read`, `llm` and `choose`.
- `code`: a checkout asked as a book is: symdex's index, git and a model as handlers (§11).
- `qwen`: the finite logic as weights (`Block`), the package, the predicates as functions, the command line (`Main`).
- The laws of concept.md §7 are tests. A new effect or kind of solver comes with the law it keeps.
- Scala 3, `-Werror`, lines at most 120 characters, English in code and docs, scripts are scala-cli. No attribution
  trailers in commits. One version (0.1.0) while unused.
- The model on :8090 is shared: short requests to the model that is loaded, never a switch of model.
