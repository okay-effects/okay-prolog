# okay-prolog

A book becomes a program, and a language model runs it: the model reads the question and names the goal; clauses,
solvers, a memory or another model answer it; every answer says what it rests on.

```
sbt "qwen/run compile examples/ships.txt runs/ships"      # the model on :8090 reads, the book judges
sbt "qwen/run ask runs/ships/qwen4 'What is the mass of 3 cubic metres of oak?'"
sbt "qwen/run goal runs/ships/qwen4 'carries(X, sailor)'"  # with no model
```

The design, what is built and what is not: [specs/concept.md](specs/concept.md).
