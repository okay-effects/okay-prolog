# SPRINT

- [x] P1 The concept, the engine with effects and assumptions, bits, the compiler with its judge, the Qwen package.
- [ ] P1a The reading is slow: 3 to 6 minutes a page on a busy gateway, half of it mending missing quotes. Hold the form
      by a grammar, so that a sentence cannot end without its quote.
- [ ] P2 Real vectors: `Meanings.of` over a ready model's vectors for a book's names; how many bits can be trusted,
      measured on pairs apart from those the threshold is chosen on.
- [ ] P3 okay-teach's reading by code (`Learn`) as a second handler of `Read`; the page's books read as programs.
- [ ] P4 The block on the GPU beside the host in okay-mlx (`OnMlx`), its answers without a turn of the model.
- [ ] P5 `table`: a kind of solver over okay-datalog, for recursion that must end.
- [ ] P6 A book of 10+ pages nobody here wrote: how much of it compiles, how much is wrong, by a person's look.
- [ ] P7 Qwen3 (0.6B, 4B) running the calls: how often the right goal. Needs the gateway free: it switches models.
- [x] P8 Two books joined by formulas: names proposed by the model, conditions put to the question (concept §9, §10).
- [x] P8c The joining in the language: `when`, `same`, `default`, `find`; one program, packed whole (concept §2, §9).
- [x] P8d The reader writes a law's own condition as `when holds("…")`, from the book's words. An answer the program
      did not give is marked so also after a call that did not help. (Done 2026-12-29, concept §10.)
- [x] P9 A book as an addition to the model there is, `<model>+<book>` (concept §6.4): in okay-mlx master and
      installed (2026-12-29); its trial door beside a running gateway: `okay-mlx books 8099`.
- [x] P9a PLE rows trained on `practice` pairs of the physics program: no help on questions not trained on, some harm
      (concept §10), so not attached. The rows are kept in `runs/ple/rows`, outside git.
- [x] P9c Names and laws of a reading checked by code: what the formula does is in the words, letters are no names, a
      unit fits its name, equalities left out are asked about, kinds join by their names (concept §10). Installed.
- [x] P10 Relativity: conditions that are computed (`velocity` far less than `speed_of_light`) in place of asked ones;
      Newton's laws and relativity read, joined, examined at the border with the classical laws: 37 of 37 on the last two unseen sets (concept §10).
- [x] P10a A solver is an effect that gives facts on demand (`Solvers`): `formula` and `find` through `World.Perform`,
      no way of their own in the engine.
- [x] P10b `find` joins any predicate that answers with facts (`facts([…])`), not formulas alone.
- [x] P10c A law has several conditions: F = ma of constant mass and of low speeds; the reader keeps both.
- [x] P10d A law of one moment holds at the beginning too (`at_first_…`): a change is computed, not taken on trust;
  where a place is counted from is a choice (`initial_position` is 0 unless told).
- [x] P11 Quanta, as far as formulas go: photon energy, de Broglie, photoeffect, hydrogen levels: read (r5), joined to
      the physics there was, examined (concept.md §10, "Quanta").
- [x] P11b A numeric Schrödinger solver behind `facts` (`Waves`, `examples/physics/waves.pl`): levels, places, passages.
      Examined (r10, concept.md, "Waves") and released.
- [ ] P11c The reader writes such clauses itself: a book's sentence about a well becomes a potential for the solver.
- [ ] P8f A change where the quantity is zero at the end: `change = -1 * quantity`. A value that cannot be negative.
- [x] P9b A shelf of books apart from the model: five small ones (`examples/books`), `+a+b`, `+books` chosen by the
      question (okay-mlx, okay-weft: `ORCH_BOOKS`). Measured: `specs/concept.md`, "A shelf".
- [ ] P9d What the shelf leaves unanswered (done: heat is the energy added; a heater's power and time): heat that only
      warms, taken for the change of internal energy; `3 half lives`; resistors in parallel; "h/λ = mc" said yes to
      of an electron (said aside now where a fuller way is found); tasks on which the orchestrator is right only with
      a book (ten harder ones: 8 and 8 right, half the tokens with the books).
- [x] P9f Release 0.1.0 anew (2027-01-02, tag v0.1.0, with okay-prolog-code), after all questions once more: physics 240 of
      250 (238 before), the 7 that differ from the sheet are right physics; the shelf's eight sets 118 of 125, no wrong one.
      Found by it: two masses of one question were read into one, the last; neither is taken for it now (`several`).
- [x] P9f2 Installed 2027-01-02 (live: 28 of 30 right, 2 left to the model): the gateway's next build with this
      version, and the two books with `examples/books/more`
      (electricity, physics; ready in `runs/shelf/ready`), copied before it is promoted.
- [x] P9j The first look at the shelf took 15 s: a book's text was copied for each word read (physics 17 s in Scala
      Native, 6 ms now), and the gateway read each book twice (okay-mlx 715b6b4). Released anew; on :8090 with its next build.
- [x] P9i Read unsteadily, mended 2027-01-02: what is thrown up is asked by itself whether its highest place is meant
      (velocity 0 there), and where two names may be one a zero is told to be a number as any other. 24 of 24 on 8
      questions, 7 unseen; the whole set: physics 240 of 250 as before, the shelf's eight sets 122 of 125 (118 before).
- [ ] P9g Left: a change with both signs (a ball that falls: 490 J and -490 J; a lift's power); conditions granted in one
      run and not in another (a horn's 443 Hz, heat of 21000 J; light over 3000 km, 0.01 s or not told, as the
      model grants or refuses that it "falls freely"; 960 counts after five half lives had no answer once on
      the gateway and 30 Hz in 12 runs of 12 after it, its law called "not needed" in every reason).
- [ ] P9p The check of P9o goes by the words of the question and the English names, so it does not see a question in
      Russian or Ukrainian.
- [ ] P9q The sheet of the 250 is older than the book: 7 answers of exam22 that do not agree with it are right physics
      (a size for a signed change, "none" for what the book now has). Mend the sheet, not the program.
- [x] P9o A book asked alone of what is not in it: `+physics` took a gas's internal energy for its
      `change_in_total_energy` and said 60 J (truth: -60 J) in 5 runs of 6 (2027-01-02). Where the question has another
      word before the kind than the name has, it is asked whether the two are one quantity: 24 of 24. The whole set:
      physics 243 of 250, the shelf 123 of 125, waves 9 of 9.
- [x] P9n The energy of a level (an electron in a box, one held as by a spring): the number was told as an orbit's
      (2027-01-02). If nothing is found, a told quantity too is chosen again among those near it. The whole set: physics
      242 of 250, the shelf 123 of 125, waves 9 of 9.
- [x] P9m A law is not refused for the question's being answered without it, and a condition of one question is asked
      once (2027-01-02). The whole set: physics 241 of 250, the shelf 123 of 125, waves 9 of 9; no right answer lost.
- [x] P9l "After five half lives" put under `half_life` itself is the time, if that is the one other thing so measured
      (2027-01-02): with the reading spoiled on purpose 10 of 12 right, the two left refused by a condition (P9g), and
      "how many seconds is that" still has no answer.
- [x] P9k The asked name taken for one near it, `probability_of_finding` for `probability_of_passing` (2027-01-02): if
      nothing is found, it is chosen again among those near, each told with what it goes with. 8 of 8 on readings spoiled
      on purpose. And less than nothing is no height under another name (7.2 m and -7.2 m). The whole set: physics 240 of
      250, the shelf 122 of 125, waves 9 of 9.
- [ ] P9h The book chosen without a model, by the terms of its index and the units of the question (book-matrix): the
      books needed are among the first 3 of 6 in 101 questions of 102, the first one in 77. For a long shelf.
      The quantities so chosen: all needed in 169 of 234, in 27 names of 64, which is too few to go by.
- [x] P9e The rule "the way that uses more of what is told is the answer": the four question sets of the shelf again,
      then release 0.1.0 anew and put the new physics on the gateway.
- [x] P8e Several values: a way whose condition fails in truth is still said yes to ("conservative" of a motor).
- [ ] P8a What the exams showed: a law's quote must name its values; verdicts by several
      askings; each exam run 3+ times and its reasons judged, on a new set of questions.
- [ ] P8b Facts and rules of two books joined, the holes of one filled by the other; bits propose the names.
- [x] P12 Code asked as a book is: module `code`, the compiler's index, git and a model as handlers (concept §11).
- [x] P12a Its door for agents: a tool of okay-mlx's gateway beside `code_check`, for the folders its owner allowed.
- [x] P12b `about` measured (2027-01-02, Qwen4 on :8090, one run, 15 definitions of 2 to 35 lines, 60 claims whose truth
      was written down first by reading the code): 56 right. Of 30 false claims one `yes`, of 30 true ones one `no`, two
      `unclear`. Both wrong ones misread the code in the reason they give. Long definitions and Java are not measured.
- [x] P12c One client of symdex, `Symdex`: public, `Checkout` and okay-mlx's `code_check` ask by it (okay-mlx had a copy).
