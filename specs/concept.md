# okay-prolog: a book compiled into a program a language model executes

The operator's aim (2026-12-29): Prolog extended with effects, solvers as their handlers, hierarchical matrices of
meaning as additional bits; a compiler of books into it, with the effects LLM and Memory, extensible by new effects
made of these; and all of it compiled into a form Qwen3 and Qwen4 execute.

What is marked *built* is in this repository, under tests. The rest is marked *planned*.

## 1. One idea

**A predicate is an operation; whoever answers it is its handler.** A goal is performed, a handler gives every answer
it has, the program goes on from each. Clauses are only the usual handler.

| in Prolog | as an effect | here |
|---|---|---|
| a goal `p(X)` | an operation performed | the one form of asking |
| clauses of `p` | a handler written in the language | Horn rules |
| several solutions | the rest resumed once for each | `Choose` of okay-scala, multi-shot, no replay |
| failure | not resumed | |
| a solver | a handler that computes | `:- solver(speed(v:"m/s", …), formula("v = way / time"))` |
| a language model | a handler outside | `llm(Q, A)`, `choose(Q, Options, A)` |
| memory | a handler outside, with a state | `remember(F)`, `recall(F)`, `forget(F)` |
| nobody answers | an unhandled effect | **unknown**, which is not "no" |

So a book, a solver, a model and a memory are asked alike, and any may take another's place with no change to the
program that asks.

```
book ──Read──▶ sentences ──judge──▶ program (.pl) ──pack──▶ tensors + functions ──▶ Qwen3 / Qwen4
        (model, code, person)   (the book itself)            │                         │ writes a goal
                                                             └── handlers ◀────────────┘ goes on from the answer
```

## 2. The language (*built*, `core`)

Prolog's text with four additions:

```prolog
:- effect(llm/2, said).                      % asked of the world; its answers are only `said`
:- solver(speed(v:"m/s", way:"m", time:"s"), formula("v = way / time")) @ proved("speed is way by time").
mammal(X) :- whale(X) @ stated("Every whale is a mammal").      % where it was read, and how far it is trusted
memo:llm(Q, A) :- (recall(told(Q, B)) -> A = B ; llm(Q, A), remember(told(Q, A))).    % a handler
:- meaning(bank#1, "0110").                  % the bits of a name's meaning
```

- **A new effect is made of those there are.** `handler:head :- body` is a clause of a handler; `with(memo, Goal)` puts
  it around a goal. Its own body asks what is *outside* it, so `memo` above asks the real model once and memory after.
- **A new kind of solver** is a word in `Solver.kinds`: how its declaration is read, how it answers. `formula` is one.
- `sure(G)`: only what is proved. `not`, `->`, `once`, `findall` as in Prolog, but see §3. No cut `!`: `once` and `->`
  do its work and can be reasoned about.
- **What a handler cannot do**: hold the rest of the program as a value. It resumes by succeeding, several times by
  several solutions, never by failing. Handlers that need more are written in Scala over okay-scala's `Handler`.

## 3. What an answer rests on (*built*)

A model in the middle of logic is dangerous for one reason: a guess comes out looking like a conclusion. So each answer
carries its **assumptions**, and there are four verdicts.

| verdict | when |
|---|---|
| `Proved` | a way that assumes nothing |
| `Assuming` | ways, each with what it takes on trust: `said` by a model, `near` in meaning, `stated` by the book and by no example, `rounded` |
| `No` | everything was looked at, and nothing found |
| `Unknown` | nothing found, and something was not looked at: nobody answered, a value was missing, the steps ran out |

- A handler cannot launder a guess: the engine adds the assumption by the effect's *declaration*, and memory gives a
  fact back with what it rested on when it was remembered.
- `not G` succeeds only if `G` is a `No`. If `G` holds by an assumption or was left open, `not G` is unknown.
- "Proved" is **relative to the book**: the book's rule came out by the book's example. A book may be wrong.

## 4. The bits of meaning (*built*: the bits and the tree; *planned*: real vectors)

A name's meaning is a **path in one tree**, `0110…`: the first bits say the broad subject, the later ones the finer
difference. The shared beginning of two paths is how near they are. A word of several meanings is several names,
`bank#1` and `bank#2`, each with its path.

- `~ Goal`, or `near(N, Goal)`, takes names for one another when they share N bits. Nothing is near unless asked.
- **Bits propose, they never prove.** Laws, tested on random programs: exact answers are all kept; fewer bits asked
  give more answers, never fewer; everything added carries a `near` assumption.
- `Meanings.of(vectors, depth)` makes the tree from any vectors by cutting each group in two.
- **Which vectors.** book-matrix measured it (2026-12-29): the index of a meaning is right 95% between far subjects
  and 77% within one; on questions in one's own words a ready model's vectors found 48.7% in ten, the book's own
  matrix 22.1%. So the tree is to come from a ready model's vectors, the book's counts only tell the meanings of one
  word apart, and the **upper bits are trustworthy, the lower ones are not**. That is the case for a hierarchy.

## 5. The compiler of books (*built*)

`Read.Propose(passage, known, refused)` is an effect: a model, code or a person proposes sentences. **Nothing it says is
believed**; `Compile.book` judges, and tells back what was refused, once.

1. *The text allows it*: the quoted words are in the passage; numbers are in the quote with their units; names are the
   passage's words; no variable of a head is left open.
2. *The book is the judge*: a worked example that comes out marks the rules it went by `proved`. Not if the example's
   words are the rule's own, and not if a changed example comes out as well: a rule that says yes to all proves nothing.
3. *What is missing is named*: a predicate the rules ask and nobody answers is a **hole**. It is where an effect goes:
   a person, a memory, a model, another book.

Books join by putting programs together (`++`), and one book's holes are filled by another's clauses.

Measured by others here, and followed: a local 35B did not write a Datalog theory in one piece (okay-study §4.2–4.3:
0 of 10), but chooses and mends single sentences well. Hence one sentence at a time, each with its quote.

## 6. The form Qwen3 and Qwen4 execute (*built*, `qwen`)

Three ways a transformer can execute a program, and what each guarantees:

| | what runs | guarantee | state |
|---|---|---|---|
| **weights** | the finite logic as an okay-inlay block: two transformer layers, repeated until nothing is added | equals the rules exactly | *built*; runs by `Forward` on the CPU. On the GPU beside the host: *planned* (`OnMlx` exists) |
| **calls** | the model writes a goal as a function call, the handler answers, the model goes on | the answer is exact; which goal to ask is the model's choice | *built*, Qwen3 and Qwen4 alike |
| **learned rows** | the bits of meaning and the book's words in the model's own memory: Qwen4's n-gram rows (PLE), for Qwen3 a LoRA | none: it helps to *read*, never to compute | *planned*; the rows' training is in okay-mlx `ple-rows` |

**What is not possible.** An exact program cannot be written *into* Qwen's own weights: okay-inlay tried and closed it.
It runs as a block beside the model. What Qwen itself does is read the question and choose the goal.

A package is a directory for one host:

```
model.safetensors   block.layers.*   the logic as weights        program        the text it was made from
                    names.ids/rows   names in the host's tokens  names.meaning  their bits
tools.json          the predicates as functions, for the chat template
config.json         the host; what is weights, what goes to the solver, and why
```

- The facts are the block's *input*: other facts need no other weights.
- Bounds of the block: 64 facts and 64 rules once every variable is a name. Past them a program is refused, not cut.
- What computes, denies or asks the world stays with the solver; `config.json` says which and why.
- `names.ids` are written for the rows' training and not read by anything yet.

## 7. Laws (tests)

1. Printing and reading a program gives the same program.
2. `No` never comes from what was left open.
3. Bits only add answers; what they add is never `Proved`.
4. A guess stays a guess through memory, `not` and `sure`.
5. A model that chooses cannot answer what was not offered; a name the program does not have is refused, not denied.
6. The weights, written to a file and read back, give what the rules give, with the same reasons.
7. An example proves nothing by its own words, or by a rule that says yes to all.

## 8. Whose is what

| part | where it lives | here |
|---|---|---|
| effects, multi-shot choice | okay-scala | used |
| exact numbers and units | okay-calc | used |
| logic in weights | okay-inlay `Horn` | used |
| tokenizer, safetensors, model over HTTP | okay-llm | used |
| formulas read by code; solvers of a page | okay-teach `Learn`, `Solvers` | *planned*: a second handler of `Read`, and its books read as programs |
| the book as counts, meanings of a word | book-matrix | *planned*: `Meanings.of` over its indexed rows |
| rows trained into Qwen4 | mlx-scala, okay-mlx `ple-rows` | *planned* |
| recursion that must end, large facts | okay-datalog | *planned*: a kind of solver, `table` |
| steps proved by a kernel | okay-weft `steps`, okay-proof | *planned*: a handler whose answers are theorems |

## 9. Limits

- What a book states as facts, rules and formulas is compiled. Argument, opinion and narrative are not.
- A left-recursive rule runs until the steps are out, and then says `Unknown`. `table` is for that.
- A rule read wrongly, with no example to catch it, stays: it is `stated`, and every answer by it says so, with the quote.
- `No` means *it does not follow from the book*: "iron does not float" is said because the page never says that it does.
- The last sentence to the person is the model's own. What the program said is printed above it, and an answer given
  without asking the program is marked so.
- The names of two books agree only by chance, or by `~`. Making them agree is the open problem of joining books.

## 10. Measured

2026-12-29, Qwen4-35B-A3B on the shared gateway. **One page of 14 sentences written here** (`examples/ships.txt`), and
six questions: it shows that the whole path works, and measures nothing about books in general.

**The page compiled**, 3 minutes with the gateway busy: one formula and two rules proved by the page's examples, one
rule and four facts stated, `captain_aboard/1` found as a hole. By a person's look:
- `ready(X) :- loaded(X), captain_aboard(X)` lost "a *ship* is ready if": no example catches it, it stays `stated`.
- The pressure formula was lost: the card called a value `rho`, and the model made up `pascal` for another. Nothing said
  so, as refusals of the first round were forgotten; they are kept now. With the card mended, the two passages read again
  gave the formula, proved by the page's example.
- In the first run the model wrote `fact(wood(oak))`, after the labels of its own card. The labels are gone, and such
  sentences are refused.
- Most sentences come without their quote at first and are mended in the second round: about half the time goes there.

**The questions**, the model running the package:

| | first run | names chosen from the program's |
|---|---|---|
| right | 4 of 6 | 6 of 6 |
| wrong | "oak cannot carry a sailor": it had asked of `a_sailor` | |
| not asked of the program | "What can carry a sailor?" | |

The six are the ones the mending was made on, so 6 of 6 is no estimate. The lesson is general: **a name the book does
not have must be refused, not answered "no"**, and what a model fills in must be a choice.

Not measured: Qwen3 (it would switch the shared gateway's model), the block on a GPU, bits from real vectors.
