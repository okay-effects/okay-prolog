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
| a solver, `find` too | an effect: its answers are facts on demand | `:- solver(speed(v:"m/s", …), formula("v = way / time"))` |
| a language model | a handler outside | `llm(Q, A)`, `choose(Q, Options, A)` |
| memory | a handler outside, with a state | `remember(F)`, `recall(F)`, `forget(F)` |
| nobody answers | an unhandled effect | **unknown**, which is not "no" |

So a book, a solver, a model and a memory are asked alike, and any may take another's place with no change to the
program that asks.

**A solver is an effect, and gives facts on demand** (`Solvers`). `speed(V, 36[km], 2[h])` is performed, and
`speed(5[m/s], 36[km], 2[h])` comes back as if it had always been written: with what it rests on, the book's words, the
steps, and the goals it holds under (`World.Known`). The engine knows of no formula and no joining of laws, only of
facts. It asks each fact's conditions as goals, once; those that do not hold it tells to whoever answered, who may know
another way. A solver asks for nothing itself: it may say which facts it needs first (`World.Reply.wants`), and is
performed again with them. So `with(memo, find(…))` keeps what was solved, and a clause of a handler may stand in a law's place.

```
book ──Read──▶ sentences ──judge──▶ program (.pl) ──pack──▶ tensors + functions ──▶ Qwen3 / Qwen4
        (model, code, person)   (the book itself)            │                         │ writes a goal
                                                             └── handlers ◀────────────┘ goes on from the answer
```

## 2. The language (*built*, `core`)

Prolog's text with these additions:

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
- **`facts([mass, width])`** in a solver's place joins any predicate of quantities to the laws: `:- solver(level(mass:"kg",
  width:"m", number:"1", energy:"J"), facts([mass, width])).` Once those named are known, `level(…)` is asked as a goal
  and all its facts are used, each with its values together: the energy goes with its number. Clauses answer it, or a
  handler, a program outside, a model; what it says is trusted as it is declared. So `find` goes through a law, a
  numerical solver and a law again, and nobody writes the plan.
- **The wave equation is such a solver** (`Waves`, always there): `wave_level(Potential, Mass, N, Energy)`,
  `wave_part(Potential, Mass, N, From, To, P)`, `wave_through(Potential, Mass, Energy, P)`. The potential is data:
  `well([piece(From, To, V), …], Left, Right)`, an end a `wall` or an energy, a `V` also `field("1/2 * k * x^2", [k = K])`.
  Even pieces are solved exactly, a field is cut finer until nothing changes, and the numbers are told as `rounded`.
  A level is found by counting the zeros of its wave, so none is passed over; one that is not there is said not to be.
- **A condition**: `Sentence when Goal`, for a law, a name or a default; it is used only where the goal holds. The goal is
  asked like any other: clauses, a handler, a model, a memory or a person may answer it. Not known is not held.
- **A condition that compares quantities**, `when speed < 1/10 * light`, is computed and nobody is asked: the names
  stand for the law's own values, those found on the way, and the defaults that have no condition. False, the law is
  not used; a value not known leaves it open, which is no yes. This is how two laws divide a border between them.
- `:- same(height, elevation) when Goal @ said("why")`: one quantity under two names.
- `:- default(angle = 0) when Goal`: the value of a quantity nobody gives.
- **`find(Target, [force = 100[N], …], Value)`**: the laws joined by the quantities they share; nobody writes the plan.
  Each condition its ways stand on is asked once; a way whose condition fails is left, and another looked for. All
  values found are given. That none is found is `Unknown`, never `No`. `~ find(…)` also takes names near by their bits.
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
| `Assuming` | ways, each with what it takes on trust: `said` by a model, `near` in meaning, `stated` by the book and by no example, `rounded`, a list of all taken to be `whole` |
| `No` | everything was looked at, and nothing found |
| `Unknown` | nothing found, and something was not looked at: nobody answered, a value was missing, the steps ran out |

- A handler cannot launder a guess: the engine adds the assumption by the effect's *declaration*, and memory gives a
  fact back with what it rested on when it was remembered.
- `not G` succeeds only if `G` is a `No`. If `G` holds by an assumption or was left open, `not G` is unknown.
- `findall(X, G, L)` is proved only if all of `G` was looked at. Else `L` is what was found, and that it is `whole` is an
  assumption that names what was not looked at.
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

Books join by putting programs together (`++`), and one book's holes are filled by another's clauses. Their laws meet
in `find`, by `same` where the names differ (§9).

Measured by others here, and followed: a local 35B did not write a Datalog theory in one piece (okay-study §4.2–4.3:
0 of 10), but chooses and mends single sentences well. Hence one sentence at a time, each with its quote.

## 6. The form Qwen3 and Qwen4 execute (*built*, `qwen`)

Three ways a transformer can execute a program, and what each guarantees:

| | what runs | guarantee | state |
|---|---|---|---|
| **weights** | the finite logic as an okay-inlay block: two transformer layers, repeated until nothing is added | equals the rules exactly | *built*; runs by `Forward` on the CPU. On the GPU beside the host: *planned* (`OnMlx` exists) |
| **calls** | the model writes a goal as a function call, the handler answers, the model goes on | the answer is exact; which goal to ask is the model's choice | *built*, Qwen3 and Qwen4 alike |
| **learned rows** | the bits of meaning and the book's words in the model's own memory: Qwen4's n-gram rows (PLE), for Qwen3 a LoRA | none: it helps to *read*, never to compute | the pairs to train on *built* (`Practice`); nothing trained on them yet |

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

### 6.4 An addition to the model there is (*built* in okay-mlx, installed)

A book is not a model of its own. `<model>+<book>` is any model and what an addition of that name has in one folder,
`~/.okay-mlx/adapters/<book>/`:

| file | what it is | what it gives |
|---|---|---|
| `book.pl` | the program | the answer, exact, with its steps, conditions and the book's words |
| `<org>--<model>.safetensors` | PLE rows (or a LoRA) trained on the book, if any | a better reading; the model's own words nearer the book |

- Both are of one request: the model is not switched, requests beside it have it as it is.
- A turn: the question is read by a schema, the program finds, its words are the answer. For a question in another
  language the model says the answer in one sentence, kept only if its numbers are the program's; the program's own line
  stands under it.
- What the program does not tell, the model answers, and the first line says so, always. An agent's step after a tool,
  a title, a reply held to a format go by.
- **Pairs to train on** (`practice <program> <count> <out>`, taken by okay-mlx's `/admin/ple` as `pairs`): the program
  makes a goal its laws answer, the model only puts it into words, and words that lose or add a number are thrown away.
  So the right reading is known also where the model reads wrong. And each sentence of the program with the book's
  words it was read from: the language itself. Whether rows trained so read better is not measured.
- `core` and `llm` run on Scala Native, as the gateway does.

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
- Which names of two books are one quantity, and whether a condition holds in a question, the model says, and its word
  changes from run to run (§10). A false law with a quote and no example to catch it is used like a true one.
- Joining (`Join`) is of formulas only. Facts and rules of two books meet by equal names or `~`.

### Joining two books (*built*, in the language)

Two books joined are **one program**: `join a.pl b.pl ab.pl` writes their laws, the `same` the model proposed, and the
conditions, as text that a person may read and mend; `pack` makes the package for Qwen of it, where `find` is the one
function for all the laws (offered one by one, a model planned and computed by itself). Even so, free to call or not, it left the program unasked
in half of 26 questions, and some of its own answers were wrong. So `ask` first reads the question into `find` by a schema,
and the program's words are the answer; and a condition met on the way is put to the same model with the question's words. `Joined.ready` gives a law
no example proves the condition that it applies to what happens. What is exact in `find`:
- a unit or a letter is refused as a quantity's name; `x_final - x_initial` is read as `change_in_x`;
- two names met in one law are two quantities, and are not asked about;
- a chain that gives one quantity two values is no answer;
- several values are all shown: none is chosen silently.

How it chooses among the ways (`Join`), each rule here after an answer it had spoiled:
- a border told by numbers is computed: "low speed" is `velocity` far less than `speed_of_light`, compared as soon as
  the value is known. A border is given only to laws that do not themselves count with that relation;
- a law of a moment holds at the beginning too (`at_first_…`), so a change is computed and not taken on trust;
- a value told of a changing thing may be its first or its last one: whoever works out the beginning from it asks;
- the mean over a time and the value at a moment are not mixed in one way;
- a whole is no kind of its part (total energy is no kinetic energy), and a renaming taken on trust answers nothing;
- mass and time are not negative; the origin of a position is a choice, said as one;
- of two ways to different values, the one that stands on less stays; where neither does, both are shown.
- where the laws give the value by their own names, a quantity taken on trust for another (`work` for `work_function`)
  gives no second one. If what the laws stand on is refused, that way is heard again;
- what follows from a law that ends somewhere ends there too: `wavelength = h / (mass * velocity)` is the wave of the
  momentum of low speeds. A law of a quantity told by the velocity and the speed of light, as `mass * gamma * velocity`,
  takes no such border;
- two values less than one part in a hundred apart, one of them by a law of low speeds, are one value.

What the model says: `same` with no condition (both names must choose each other), or `when holds("…")` (one side is
enough). `holds/1` is an effect, its answers only `said`; a reply that cannot be read is not known, and so not used.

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

### Two chapters of physics

2026-12-29, the same model. A = "Force, work, power" (A-level Physics), B = "Energy" (Physics Study Guide), Wikibooks.
How many conclusions come only from both? Set 1 was written before any reading; set 2 after the first exam was seen and
before what it showed was mended. "Several" means that more than one value was given.

| questions needing both books | right | several | none | wrong |
|---|---|---|---|---|
| set 1, either book alone, or both with no names joined, first exam | 0 | 0 | 6 | 0 |
| set 1, joined, first exam: nothing was tuned on it | 2 | 2 | 2 | 0 |
| set 1, joined, after mending, run 1 | 5 | 0 | 1 | 0 |
| set 1, joined, after mending, run 2 | 1 | 2 | 3 | 0 |
| set 2, joined, run 1 (stopped by a crash after 7 of 8) | 3 | 2 | 2 | 0 |
| set 2, joined, run 2 | 1 | 4 | 3 | 0 |

- **Both books give what neither gives**: in set 2 a book alone, or both unjoined, answered 0 of 8 in both runs. Joined,
  the right value was there in 5 of 7 and 5 of 8 (alone or among several).
- **Runs 1 and 2 are of one reading and one method.** Run 2 only asks each condition once for a question, not once for
  each program, and takes a reply cut short for a no. The difference is the model's verdicts (and its reading of a
  question), so 5 of 6 is no result by itself: a verdict asked once is not to be relied on.
- **A right number is not a right reason.** In run 1 motor, spring and pump got theirs by taking the change in *kinetic*
  energy for the potential one; "lifted 2 m" was got by taking the height for the way, a badly made question (book B
  alone "answers" it too). By a person's look 4 of the 8 right answers of run 1 are soundly derived.
- **Most second values are a lost condition or a false law**: "ΔK = -ΔU" (only where no other force works) gives the
  minus sign; `kinetic_energy = mass * velocity^2`, "read" from "K: Kinetic energy (J)", gives twice the power.
- The four questions neither book answers were left unanswered in every run.

**The same two readings, the joining in the language** (joined anew, conditions worded anew, 3 runs, all alike):

| questions needing both books | right | several, the right one among them | none | wrong |
|---|---|---|---|---|
| set 1 | 5 of 6 | 0 | 1 | 0 |
| set 2 | 6 of 8 | 2 | 0 | 0 |

Either book alone: 0 of 8 on set 2, 0 and 1 of 6 on set 1 (the badly made question). By a person's look the reasons are
now sound but for that question. Why it is steadier is not known: names and conditions were put to the model in other
words, once; another joining or reading may do worse. The sets have been seen by now: the next estimate needs new
questions.

**The packed program asked by `ask`**, all 26 questions, one run: of the 22 the books answer, 19 right, 2 with several
values, 1 "does not tell", none wrong. Of the 4 they do not, the model answered 2 from its own head. One of these was
not marked so, as it had called a function that has nothing to do with it.

**The conditions read from the book** (a new reading: `only_if`, and each law asked for its case among the passage's
sentences; one run). ΔK = -ΔU now stands on "the force is conservative", work on "the force is constant and the object
travels in a straight line", and "one-half" is not lost. Set 3 was written before the reader learned this:

| questions needing both books | right | several, the right one among them | none | wrong |
|---|---|---|---|---|
| set 1 | 3 of 6 | 2 | 1 | 0 |
| set 2 | 4 of 8 | 4 | 0 | 0 |
| set 3, new | 5 of 8 | 3 | 0 | 0 |

Either book alone: 0 of 8 on sets 2 and 3. The questions neither answers: none answered. The readings before gave more
single answers on sets 1 and 2 (5 and 6): this one has more laws, so more ways, and the model says yes to "the force is
conservative" of a motor. In every "several" the right value came first, by the shortest way. That is seen, not proved,
so all the values are given.

**Questions in Russian** (12, `questions-ru.tsv`, 9 of them the books'): 2 right of 9 at first, then 9 of 9 in two
runs, the other 3 unanswered. The model had read them well, but `1000 Вт` was no quantity to the program and was
dropped without a word. Now units are read as the language writes them, and a value that cannot be read is said.

**Rows trained to read questions do not help** (2026-12-29, one training). PLE rows of Qwen4 trained on 65 of 72 pairs
of the physics program (`practice`, seed 1; 5 epochs, lr 0.05, 27 minutes); the loss of the 7 pairs held out fell from
1.44 to 0.40. Then the same questions with the rows and without:

| questions | | without | with the rows |
|---|---|---|---|
| 59 of `practice`, asking and giving what no training question did: the answers of the reading | the same as of the right reading | 39, 40 (two runs) | 43 |
| | the right one among several | 7, 6 | 5 |
| | none | 12, 12 | 8 |
| | other | 1, 1 | 3 |
| set 3, by hand (12 the books answer) | right / several / none | 9 / 3 / 0 | 6 / 4 / 2 |
| in Russian, by hand (9) | right / several / none | 9 / 0 / 0 | 8 / 1 / 0 |

On questions like those it was trained on, a little better, within what one training can show; on a person's, worse:
`10 m/s` was read as a distance, a mass was left out, `kg·m²` written as `m²`. No question neither book answers was
answered. So the physics addition is its program alone, and the reading stays the model's own. What the count showed is
elsewhere: `40 kg·s⁻²` and `12 секунд` had been lost by our code (mended), and the misreadings left are mostly of names
the book's reading made badly (`distribution`, in m²) or made twice (`work`, `change_in_work`), which are the program's
to mend, not the model's to learn.

**A reading loses laws, and the names of two books miss one another** (2026-12-30). Several readings of the same two
chapters, each joined and examined; the 27 questions of sets 1, 2, 3 and the Russian one that need both chapters:

| program | right | several, the right one among them | none |
|---|---|---|---|
| the reading before, with the solver before | 17 | 9 | 1 |
| new readings, each with something lost: a law, or the names of the other chapter | 1, 7, 8 | 0, 5, 5 | 26, 15, 14 |
| kinds joined by their names, equalities asked about one by one: three readings | 15, 15, 16 | 11, 12, 9 | 1, 0, 2 |
| the same three, a law's condition asked with the law | 23, 21, 23 | 3, 6, 2 | 1, 0, 2 |
| the same, a change being the quantity only where that is zero at the beginning | 24, 20, 22 | 2, 7, 3 | 1, 0, 2 |

No answer was wrong, and no question neither chapter answers was answered. These sets were looked at while the program
was changed, so they flatter it. Set 4 (12 questions, 8 needing both) was written before the last change: the reading
installed before 7 right and 1 several, the three new ones 7, 5, 6 right, 1, 3, 1 several and 0, 0, 1 none, all with the
new solver. So the new readings are no better than the old one there; what is better is how it is solved and asked.

What did it:
- "The force is conservative" alone was granted to a motor; beside its law (the kinetic energy gained is the potential
  energy lost) it was judged rightly in 7 of 7 cases tried.
- `kinetic_energy_translational` is a kinetic energy by its name: code joins them, on a condition a question can answer.
- What a formula does must be said in the words quoted (`mass * distribution` came of "describes mass and its
  distribution"). The first form of this check took `-1 *` for a product and threw a true law away: the exams then
  showed 26 of 27, for the law was also where the second values came from. A better number may be a loss.
- Two quantities of one law are never one, nor by a chain of names.

Left: a body thrown up or stopped (the energy is zero at the end, the sign is the other), and second values such as a
negative height.

Next: a law's quote must speak of its values, not only of its left side; a law keeps its condition as the book says it;
verdicts by several askings, with the split shown; exams run several times, reasons judged and not numbers only.

### The border of classical physics

2026-12-30, the same model. To the two chapters three more were joined: Newton's laws, motion, and the dynamics of
special relativity (`examples/physics/README.md`). A question near the speed of light has the relativistic answer; what
the older chapters alone would say there is wrong. Four readings were made; two of them lost F = ma and are not used.
Of the other two, r4 and r5, the questions the books answer, each set written before any program saw it:

| set, first time asked | answerable | r4 right / none / wrong | r5 right / none / wrong | mended after it |
|---|---|---|---|---|
| questions-7 | 19 | 17 / 1 / 1 | 17 / 1 / 1 | a first velocity was read as the last one: −16 m |
| questions-8 | 20 | 18 / 1 / 1 | 18 / 1 / 1 | the change −750 J where the loss, 750 J, was the key |
| questions-9 | 19 | 18 / 0 / 1 | 19 / 0 / 0 | a loss of 400 J given as a gain, by "the work is the energy" |
| questions-10 | 20 | 20 / 0 / 0 | 20 / 0 / 0 | the speed of light worked out from a law, seen in the gateway and by no exam |
| questions-11 | 17 | 17 / 0 / 0 | not asked | |

The 14 questions of these sets that no book answers were left unanswered every time. So the last two sets show no error
in 37 questions of the kinds seen before, in new words; they do not show how often new kinds fail, and each set before
them did find a fault.

With the program of questions-11 the older sets were asked again (they were all looked at while mending, so they
flatter it). Reading r4: sets 5, 6, 7 and 9 right in 64 of 67, 3 none; set 8 in 19 of 20; sets 1–4 and the Russian one
right in 46 of 53, 4 several with the right one among them, 2 none, 1 marked wrong. With the program before, r4 had 1
none in sets 5–7 and r5 left 6 without an answer in sets
5–7, most of them the relativistic kinetic energy, so r4 is the one installed.

- **Marked wrong and not a wrong number**: "how much does it lose" −750 J (set 8), "how strong is the force" that stops a
  ball −12 N (set 1). The size is right and the minus is true, but it is not what was asked. The program now says
  "−750 J, that is 750 J less than at the beginning", and of a force that it is against the direction counted as positive.
  The momentum 6 kg m/s, marked wrong in sets 2 and the Russian one, is right since the new chapters.
- **The exam itself hid an error.** Once a gain of +750 J was counted as right, because the key of set 8 had no minus. It
  was found only by reading the reasons of a similar question.
- **On the first two chapters it is no better than before**: of the 27 questions of sets 1–3 and the Russian one that need
  both, 22 right, 3 several, 1 none, 1 marked wrong (the reading before: 24, 2, 1, 0).
- **What only a person's look showed**: asked through the gateway, a way of 55 m was told as a fraction of hundreds of
  digits. The exam compares values, and this one was right. Behind it was a chain that found the speed of light from the
  Lorentz factor and the velocity again from both: a constant is not worked out now, nor a quantity from what was found
  by it.
- Left: lifting gives a second value (the acceleration taken for that of gravity); a body thrown up has no answer.

### Quanta

2026-12-30, the same model. Two chapters more (`quantum.txt`, `hydrogen.txt`), joined to the physics above. Sets 12 and
13 were written before the program was asked. The last time each set was asked:

| sets | answerable | right | several, the right one among them | none | wrong |
|---|---|---|---|---|---|
| questions-12, 13: quanta, some with mechanics | 31 | 31 | 0 | 0 | 0 |
| questions-5 to 11: mechanics and relativity | 124 | 123 | 0 | 0 | 1 |
| questions, 2, 3, 4 and the Russian one | 53 | 46 | 4 | 2 | 1 |

At first asking set 12 had 11 right and 3 several of 14, set 13 had 16 right and 1 several of 17. The second values were
mended after that, so 31 of 31 flatters it. Both marked wrong are a minus that is true and was not asked for (−750 J,
−12 N). The oldest sets stand as they did before the quanta.

- **Joining spoiled what was right before.** Of the 17 of questions-11 one got a second value, and after the first mends
  six answers of the older sets went wrong. New books must be examined on the old questions, not on their own.
- **A longer list of names is read worse.** With the names of quanta in it, the model left out "compressed by 0.1 m", and
  wrote "loses 90 J" without the minus. So code looks whether each number of a question was put somewhere, and asks
  for it; and whether one number was taken for both the beginning and the end.
- **What can be computed is not to be asked.** The model granted that a proton at 0.6c "has the speed of light".
- The chapter itself is loose: it derives the wave of matter from `E = mc²` and says that this is no true derivation.
- Wrongly answered: the wave of a *sound* of 440 Hz gets a second value, that of light ("it is a photon" was granted).
  The wavelength of light, for which the key of set 3 says "none", is told rightly since the quanta.
- Not there: spin, atoms with more than one electron. Such questions stay unanswered.

### Waves

2026-12-31. The solver of the wave equation, and `examples/physics/waves.pl`, which gives it names a question can use:
boxes, wells of finite depth, an oscillator, a barrier, where a particle is found, the photon between two levels. **That
program is written by hand**, not read from a book; the reader does not write clauses over a solver yet. It is put after
the program of quanta as it is, so `find` goes from the solver on by the book's laws: the wavelength of the photon.

- **A default opens ways everywhere.** The mass of the electron, given always, let the photoeffect be answered by a second
  way, 0 J. So it is given only where wells, springs or barriers are asked of.
- **An equation has an end too.** For a box of 1 pm it gave a sure and wrong number. Each law that tells or takes an
  energy holds only below 1/100 of `m c²`, which is computed.
- **The judge said no to a true law**, for holding in more cases than its book tells ("restricted to one dimension");
  told that wider is a yes, it granted laws of other cases. Asked of the book's case alone, whether it is or cannot be
  the question's, it was right on 15 of 15 such conditions (10 with the old words, 11 with the first new ones). The words
  were chosen on those 15; the sets of questions below were not used for it.
- **Names are to be those the reader takes.** `upper_level_number` was read as `level_number`; the beginning and the end,
  `initial_level_number` and `level_number`, are what it writes for any quantity.
- The electronvolt was not among the units; it is now (okay-calc).
- **Two names of one number.** That a question tells both numbers was taken for a yes: a crate a crane lifts got the
  acceleration of a falling one, and a second power. Asked to think what acts there and whether the two would then be one
  and the same, the judge was right on 13 of 13 such conditions (11 with the old words; chosen on those 13).

Examined with the program of quanta, 2026-12-31 (r10):

| sets | answerable | right | several, the right one among them | none | wrong |
|---|---|---|---|---|---|
| questions-14: waves, written before the last mends and seen after an earlier run | 13 | 12 | 0 | 1 | 0 |
| questions-12, 13: quanta | 31 | 31 | 0 | 0 | 0 |
| questions-5 to 11 | 124 | 123 | 0 | 0 | 1 (the loss written without its minus) |
| questions, 2, 3, 4 and the Russian one | 53 | 46 | 4 | 2 | 1 (the sign of a force) |

The older sets are as they were before the waves. Four questions of cranes and lifts still get a second value: the
number for the acceleration is sometimes still granted.

### A shelf

Five more small books (electricity, gases, heat, sound, decay: Wikibooks chapters, `examples/books`) beside physics, each
a program of its own, belonging to no model. The model names the books a question is of (at most three, or none), their
laws are joined for that question. Asked through the gateway's door, `+books`, 2026-12-31:

| questions | right | not told | wrong |
|---|---|---|---|
| first set, 24 (the books were mended by it) | 20 | 4 | 0 |
| second set, 26 (19 told right at the first asking, before mends) | 24 | 2 | 0 |
| third set, 17, written after the mends, before asking | 14 | 3 | 0 |

Each set was asked once after the mends, and the model's judgements vary from asking to asking. What is not told is
said, and the model's own words are marked. Most of it is of heat.

Later the same day two causes were mended. Joining the names had struck out a true link, the heat is the energy added:
the model had granted it and also "the heat is the work spent", and each put the other out. Now both stay with their
conditions, and no chain takes both. And where a question tells watts and the chosen book measures none, the book that
does is put beside it, by code. Asked again, and a fourth set, committed before it was asked:

| questions | right | not told | wrong |
|---|---|---|---|
| first, 24 | 21 | 3 | 0 |
| second, 26 | 25 | 1 | 0 |
| third, 17 | 16 | 1 | 0 |
| fourth, 17, new | 16 | 1 | 0 |

One wording of the condition "two names are one quantity" was tried for the water that is only warmed, where the model
says no because water widens: 22 of 25 cases with it and 22 without, so the old one stays.

THE ORCHESTRATOR with the shelf and without it, five tasks, once each: 5 of 5 right both ways, 21.8 and 11.9 thousand
tokens. It turned to the books once, was given two values and went on by itself. So the shelf did no harm to the answers
there, and no good has been shown yet: these tasks the model does alone.

Ten harder tasks of the same physics (`examples/orchestrator/tasks-2.jsonl`), made before the run, once each way, the
answers counted apart from the book: 8 of 10 right with the shelf and 8 of 10 without, 64 and 121 thousand tokens. So
the books make the work shorter, and not more often right as far as ten tasks can show.

- With the shelf, wrong: the light of a finite well (the book gave the photon of a box without end and a second value)
  and "all but how many are thrown back" (wrong without the shelf too: the number thrown back was answered).
- Without it, wrong: the third level of a finite well (2.86 eV for 1.11 eV), and the same "all but how many".

The light of the finite well was mended after this run and is not counted as right above. The mend is a rule of the
language: A QUESTION TELLS WHAT MATTERS. Of two ways, one of which uses all that the other uses and more of what is
told, the first is the answer and the value of the other is said aside; what is told and no way used is said too.

The four sets of the shelf with this rule, once: 21 of 24, 26 of 26, 16 of 17, 16 of 17, nothing wrong (before it: 21,
25, 16, 16). So it takes no right answer away there; one more right is within what one run differs from another.

WHAT A QUESTION SAYS AND A BOOK DOES NOT, four small rules of the language (2027-01-01):

- **A row that goes on.** `1 / r = 1 / r_1 + 1 / r_2 + 1 / r_n` is the law of two as well, and the nth is the third.
- **The measure of another quantity.** "After 3 half lives" is three of it. If it is not told, two values are put for
  it: what comes out the same of both does not depend on it and is the answer; what does not is not known.
- **A zero wants words.** "At a steady speed" was read as a speed of 0, and the power was 0 W. A zero with no number in
  the question is asked about, unless the quantity had another value before or after.
- **A book's own condition** of two names being one quantity stands instead of the ones the language makes.

`examples/books/more` holds what a book's text says and its reading left out, by hand, with the book's words. A fresh
set of 15 (`questions-5.tsv`) before the last two rules: 13 right, 1 wrong (the 0 W), 1 unanswered. The 250 questions
of physics: none wrong in substance, 3 with a second value, 2 unanswered; the last two rules are made by these.

## 11. Code, asked as a book is (*built*, `code`)

A checkout is a program whose facts nobody wrote down here: the compiler did. They are not copied into the program.
`calls(A, B)` is an operation, and whoever has the compiler's index answers it, one goal at a time (§2, *facts on
demand*).

| predicates | who answers | trust |
|---|---|---|
| `defined(S)`, `kind(S, K)`, `named(S, N)`, `defined_in(S, File)`, `in_module(S, M)`, `test(S)` | the index | exact |
| `calls(A, B)`, `calls_at(A, B, File, Line)`, `ref_at(S, File, Line)`, `extends`, `overrides`, `given_for` | the index, with file and line | exact |
| `callers`, `implementers`, `affects`, `tests_for`, `reaches(Module, M)`: closures | the index, by Datalog (okay-datalog in symdex); the first argument must be known | exact |
| `changed(File)` | git: what differs from the last commit | exact |
| `about(S, "what it does")` | a model that is shown the source of `S` | `said` |
| `uncalled(S, File)`: methods nobody calls | the index, one goal with rules of its own; not known with a gap in it | exact |
| `touched`, `tested`, `untested`, `rerun`, `unused`, `unread` | clauses, in `Code.prelude` | by what they ask |

- **A name in a symbol's place**: `tests_for("Solve.ask", T)`. Several definitions so called are all meant. A name, file,
  kind or module that is not there is refused (`Unknown`), not denied: "no" would be a false answer to a slip of a
  pen.
- **What the index has not seen is not a no.** A source file it does not cover, or one edited since it was compiled,
  leaves each of its answers open, so `not calls(_, S)` is not believed. Then the same is asked once more with that taken
  on trust, and what only so comes out carries the assumption `index: …`, which names the files. A fact found in an
  index that is behind the files carries `stale: …`.
- **Closures are the index's**, not clauses over `calls`: a call graph has cycles, and the engine has no tabling.
- **A goal has 40 s of the index** (`Checkout`): what it asks after that is not known, and it says so. A clause that
  asks several questions of every definition is for a file, not for a checkout: what is of a whole checkout is one goal
  of Datalog (`uncalled`, 0.06 s where the clause took over two minutes on okay-mlx, 2027-01-02).
- **Against symdex's own `query`**: that is Datalog over the index alone. Here the index, git, a model and a memory meet
  in one rule, a model's word stays marked as its word, and what was not looked at is told from what is not there.
  For a question of the index alone `query` is enough.
- **A question in words** (`Question`): the model chooses one of the goals offered and copies the name; the index finds
  the name, the program answers. What is said to the person is the program's.

Measured (2027-01-02, this repository, by its author's own questions): of 20 questions in English and Russian, goals
written down before the runs, Qwen4 named 19; the other was refused, not misread. 3 to 6 s a question with the start of
the index.

`unused(S, File)` is of methods nobody calls; fields of a class of which the same is true are `unread`, apart: a pattern
reads a field, and to the index that is no call.

Not here: running tests. A program that starts others needs its owner's word (okay-mlx's `code_check` has it).

Laws (tests): a name that is not there is never a `No`; with a gap in the index nothing that rests on a negation is
`Proved`, and nothing is `No`; what a model says of code is never `Proved`.
