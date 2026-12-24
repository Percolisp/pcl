# The one huge SBCL function: a design study (s553p, task #6760)

How should PCL stop handing SBCL one function that holds a whole file, a whole
sub body or a whole loop body?  A STUDY: it reads SBCL's source, surveys how
other compilers meet the same cliff in their host, prototypes every option on
PCL's REAL emitted text, measures, and names every hazard with the program
that shows it.  No line under `Pl/`, `cl/`, `lib/` or `vendor/` changed; the
owner decides (section 9), so `docs/DECIDED.md` has no entry from this study.
The brief: `briefs-and-rules-for-claude-subagents/s553/s553p-prompt.md`.  The
question comes from `docs/scaling-review-s552.md` 5.2 F1 and 5.3 (the code
generator's scaling review, s552q) and from two measurements of the night
before this study (task #6760's last notes).  Where this document disagrees
with either, it says so and gives the measurement (section 3.14).

Everything cited is on disk under `scratch/s553p/` of the study's worktree,
copied to `~/pcl-agent-scratch/s553/s553p/`: the prototype (`v3/chunkmac.lisp`
= the two macros, their checker and the SBCL expansion; `v3/cut.lisp` = a
stand-in for the emitter, which reads the text `pl2cl` printed and writes the
cut text), the scripts, the hazard programs (`hz/`), the logs (`logs/`).
`v4/` is the same tree with the shared name resolver that the corpus compare
asked for (section 4, H20) and one experiment switch in the cut; a log named
`v3-...` was made with `v3/`, one named `v4-...` with `v4/`.  Section 5
gives the reproducing command of every table.

**The numbers' weather.**  The box was shared all night (load 5 to 28 on 16
cores).  Every comparison is an A/B inside one run; `cpu` is the CPU time of
the phase inside SBCL, `live` the largest heap in use after a garbage
collection during the phase (what must fit in SBCL's 1 GB dynamic space),
`rss` the peak resident size of the process.  A difference under 25 % between
two cells is weather and is not claimed, except where a table carries its
own repetitions (the run costs of 5.4).  Section 10 lists what needs a quiet
box.

## 0. The recommendation in ten lines

1. Add ONE form to the IR, `p-chain`, with its site form `p-chain-next`
   (section 6).  Its MEANING is a splice: part k+1's forms stand where part k
   says `(p-chain-next ...)`.  A backend may print it as exactly that.
2. For SBCL the macro compiles each part as its OWN function, one after the
   other, in place: no lifted top-level forms, no generated names, no change
   to the order of a file's forms.
3. The emitter cuts EVERY statement list the same way (file level, sub body,
   loop body, bare block, generated code) where the function around it is
   heavy; a `my` does NOT end a part -- the declared variable is passed on.
4. The promise the emitter makes (which lexicals a part names, which it
   assigns) is CHECKED at compile time against SBCL's own lexical environment:
   a broken promise is a compile-time error naming the variable, where
   unchecked it is a silent wrong (both shown, section 4).  The corpus found
   one hazard that no program written in advance had (H20); it is closed in
   the prototype, and it is why batch B's first bar is the sweep at K = 2.
5. A part never returns a variable: one that is assigned across a cut
   "backwards" is a box.  Unlabelled `next` / `last` / `redo` out of a part
   are forwarded by the macro; the emission's other exits are throws.
6. It measured: every cliff cell compiles in 0.1 to 1.6 s and 27 to 69 MB
   where today it takes 0.4 to 12 s and 139 to 654 MB or dies; time linear
   and memory near flat (34 to 141 MB) to 10,000 file-level declarations;
   at run time nothing on loops over boxes, containers, strings and calls,
   1.14x to 1.46x on a raw counting loop whose counter crosses a cut; the
   recursion limit unmoved (section 5).
7. FIRST, and separate from the cut: one lowering writes every operand of a
   comma expression TWICE per level of nesting (section 3.12).  It is why
   the sample's generated constructors exhaust the heap; one copy alone
   lets them compile (1.1 to 3.0 s), and the cut alone does not.
8. The lifted chunks of the review (C'), last night's nested in-place chunk,
   `flet`, the cheap policy, SBCL's knobs and the interpreter are each ruled
   out or kept as a later lever, with the number (section 3).
9. Staging: the comma; the form with its checker and no emission change; the
   emitter's cut behind `PCL_OPT` `split-forms`; then today's five devices,
   one measured member each (section 7).  Less is retired than the review
   expected: the promotion of file-level `my` stays (it bounds the one thing
   the chain is superlinear in, the variables alive across the cuts) and the
   cheap policy stays for string evals (sections 5.2, 5.8, 8).
10. The owner decides eight things (section 9); each has a default.

## 1. The problem in one page

**What PCL emits.**  A file-level `my` becomes `(p-let ((NAME CLASS INIT))
REST...)` and the REST of the file nests inside it; so does a `local`, a
licensed `open`, the parameter binding of a sub.  A file that declares one
lexical at its top is therefore ONE top-level form for SBCL, and SBCL compiles
one top-level form as one unit (a *component*, section 2): the whole file
level is one SBCL function.  The same holds one level down: a sub body is one
function, and a loop body, a bare block or an `if` arm is part of the function
around it.

```lisp
(p-let ((@list :array (make-array 0 :adjustable t :fill-pointer 0)))
  (p-array-= @list (vector 3 4 5))
  (p-line 2)
  (p-let (($total :scalar 0))
    (p-line 3)
    (p-foreach ($_ @list) (p-line 3) (p-incf-raw $total $_))
    (p-line 4)
    (p-let (($name :scalar (p-. "sum of " @list)))
      (p-line 5)
      (p-print (p-string-concat $name ": " $total (p-esc "\\n")))
      (p-line 6)
      (p-let (($avg :scalar (p-/ $total @list)))
        (p-line 7)
        (p-print (p-string-concat "average: " $avg (p-esc "\\n")))))))
```

(the emission of a seven-line script; `scratch/s553p/v3/ex/ex1.pl`).

**What it costs.**  SBCL's time and memory for one function grow faster than
the function (the exponents are the review's: 1.6 to 3.0 by shape).  The
stock cells of this study, each the first run of a script the way
`%p-run-script-cached-1` does it -- the text through the loader, then the
exit build (`compile-file`) in the same image; SBCL 2.6.0:

| the script | the text | the exit build |
|---|---|---|
| 300 lines with a regex literal each | 4.64 s / 326 MB | 4.83 s / 319 MB |
| 600 such lines | heap exhausted | heap exhausted |
| 600 statement-modifier `for` lines | heap exhausted | heap exhausted |
| 100 labelled loops | 2.93 s / 490 MB | fails, rss 1,013 MB |
| one sub of 2,000 statements | 5.99 s / 356 MB | 7.11 s / 654 MB, rss 908 MB |
| a loop body of 400 statements | 2.99 s / 157 MB | 3.31 s / 169 MB |
| a raw counter assigned 478 times (#6593) | no output in 150 s | -- |
| 600 lines of `$t += $_ for @a;` | no output in 150 s | -- |
| 300 declarations, each used once | 1.73 s / 150 MB | 2.24 s / 228 MB |

(cpu seconds / largest live heap; section 5.1 has the same cells cut.)

**The user-visible face.**  Not a slow run: NO run.  A script of 600
ordinary lines (`$s += $_ for @a;` 600 times after one `my`) prints nothing
for five minutes and then dies of heap exhaustion with exit status 1 (the
review: 316 s, 1,064 MB); nothing in the message names the cause or a way
out.  The second face is quieter: a script that does compile its text may
still fail its exit build (`labels` at 100 above), so no fasl is stored and
EVERY later run pays the first run again.  The third is generated code: the
constructor Moo writes at run time for a class of eight typed attributes is
ONE sub of 133,000 characters (786,000 as printed), and `String-Sections`'
first test of the CPAN-D sample dies of heap exhaustion compiling it (#6642;
found by s552h during this study; section 3.12).

**What stands against it today.**  Five separate devices, each added for one
shape, each with a threshold in characters of source or of emitted text:

| device | where | threshold | what it does | what it leaves |
|---|---|---|---|---|
| promotion of file-level `my` | `Pl/Parser2.pm` `_oversized_top_decls` | the tail after a declaration over `$RUN_NEST_MAX` = 20,000 source characters, or over `$NLX_MAX` = 40 non-local exits | the declaration becomes a global cell, so the nest ends there and the file level is several forms | a promoted lexical is a global cell: a raw counting loop over it ran 12x slower in the review; nothing inside a sub or a loop body |
| the bare-block split retry (#6154) | `_parse_split_retry`, `$SPLIT_MIN` = 2,000 | a refused unit that holds a splittable bare block | re-parses with the block's body as separate forms | one shape |
| the inlining cap | `Pl/Parser.pm` `_cap_inlining_if_huge`, `$HUGE_FORM_CHARS` = 20,000 | a form over 20,000 characters | `(locally (declare (notinline p-+ ...)) FORM)`: the arithmetic is called, not open-coded | compile time down, the cliff still there (every cell above over 20,000 characters has it) |
| the cheap policy | `_gate_oversized_sub`, `$RUN_FORM_MAX` = 64,000 | a named sub's body over 64,000 characters (white space collapsed) | `(declare (optimize (speed 0) (debug 0) (safety 1) (compilation-speed 3)))` in the sub | 3.3x run cost on everything in the sub (the review); the sample's constructor dies under it all the same |
| the refusal | `_gate_oversized_run_form` (a run form over 64,000), `_gate_oversized_sub` (a sub body over `$SUB_BODY_MAX` = 600,000) | -- | a tidy `PCL: unsupported` (`ns-form-above-64k`) | the program does not run |

None of them bounds the size of the function SBCL is given; each moves one
shape under the cliff's edge.  Section 5.2 shows what the first one does to
the declare-as-you-go script: at 1,000 declarations it promotes the first 650
and leaves a nest of 350, which is over the edge by itself.

## 2. The mechanism, from SBCL's source

Read in SBCL 2.6.0 (`src/compiler/`); every function named below is also in
2.5.2, the floor (the line numbers of 2.5.2 in brackets), and section 5.7 ran
the candidate on 2.5.2.

**2.1 One top-level form is one component.**  `load` of a source text
evaluates each top-level form with `eval`; `eval` of a form that is not
trivially simple wraps it in `(lambda () FORM)` and compiles that
(`sb-impl::%simple-eval`).  `compile-file` does the same per top-level form
(`convert-and-maybe-compile`).  Either way the form is converted to IR1
whole, and every `lambda`, `flet` and `let` inside it lands in the same
COMPONENT unless nothing connects them: `dfo.lisp` `join-components` 80 [86]
merges the components of a caller and a local callee, and a closure is
connected to the function that makes it.  The optimizer then runs over the
component as a whole (`main.lisp` `ir1-optimize-phase-1`: up to
`*reoptimize-limit*` = 10 passes, `*max-optimize-iterations*` = 3 rounds of
constraint propagation), and so do lifetime analysis and register allocation.
This is why a chunk written as a local function (`flet`) buys nothing: it is
the same component (the review measured it; section 3.4 repeats it).

**2.2 It is not one quadratic.**  `sb-sprof` on the stock cells (CPU mode, a
watchdog stops a cell after 45 s; `logs/prof/*.cpu.txt`, `prof.sh`):

| cell | the top of the profile | what grows |
|---|---|---|
| `$s += $_ for @a;` x 600 (fm600) | `find-vars` in `join-type-constraints` 42 %, `nconc-new` 23 %, `copy-conset` 8 % | constraint propagation: `constraint.lisp` 1487 [1456] collects the variables of two constraint sets with `pushnew` on a LIST; `find-and-propagate-constraints` keeps its work list with `nconc-new` 1619 [1588], list membership again |
| 300 regex literals | `%adjoin-eq` 17 %, `join-components` 17 % (`join-type-constraints` 42 % in all) | the same lists, and `join-components` walking every block of the absorbed component at each join |
| 300 statement modifiers | `%adjoin-eq` 24 %, `type-from-constraints` 37 % in all | constraint propagation |
| `$s += I;` x 478 on a raw counter | `find-equality-constraint` 32 %, `add-set-constraints` 50 % in all | one variable assigned 478 times: every assignment adds constraints that every later one searches (#6593) |
| a loop body of 400 statements | `join-components` 47 % in all, `%member-eq` 17 % | component merging |
| a sub of 2,000 statements | `delq1` 23 %, `find-vars` 9 %, `merge-lets`, `unlink-blocks` | deleting from lists while let-converting and deleting blocks |
| 50 / 100 labelled loops, 200 gotos | `conflicts-in-sc`, `grow-sc`, `compute-live-vars`, `setup-environment-tn-conflicts` 10 to 17 % each | register allocation and lifetime analysis: a `catch` per label keeps every variable live across every non-local exit |

Five different places in three phases of the compiler.  So there is no one
SBCL patch and no one knob: `*reoptimize-limit*` and
`*max-optimize-iterations*` touch only the constraint loop (section 3.11),
and turning constraint propagation off breaks SBCL 2.6 itself (the same
section).  The only thing all five have in common is their input: the SIZE OF
THE COMPONENT.

**2.3 What makes a separate component in place.**  `load-time-value`.  Its
IR1 translator (`ltv.lisp` 16) does not convert the form into the function
being compiled: under `compile-file` it calls `compile-load-time-value`
(`main.lisp` 1259), which runs `compile-load-time-stuff` 1276 [1283] -- a NULL
lexical environment, its own top-level lambda, `compile-toplevel` at once --
and leaves a handle in the function; when compiling to memory (the text door,
a string eval) it evaluates the form then and there and uses the value as a
constant.  Either way the form inside is compiled to the end, and its IR
thrown away, BEFORE the enclosing function's conversion goes on.  A `lambda`
in a `load-time-value` is therefore a function compiled by itself whose VALUE
(a function object) is a constant of the enclosing code -- at the place it is
written, with no name and no top-level form of its own.  What it cannot have
is a free lexical variable: the environment is null, so everything it uses
arrives as a parameter.  That one restriction is the whole design problem of
section 6.

**2.4 Why in-place pieces must not nest.**  Two prototypes of this study
(sections 3.6 and 3.7) put the rest of a list INSIDE the piece before it: a
chunk as the last form of a chunk.  SBCL then converts the outer piece up to
the inner `load-time-value`, stops, compiles the inner one to the end, and
only then finishes the outer: the IR1 of every outer level is alive while
the inner levels compile.  Measured at depth 79 of a 1,000-declaration
script: 100,669 `ref` nodes and 60,958 blocks alive, 192 MB after a full
collection.  A second attempt wrote the nest as a `let` whose VALUE form held
the rest; it changed nothing, because SBCL converts a `let`'s body before its
value forms (`ir1-translators.lisp` 851 `ir1-convert-lambda-body`, then 859
`ir1-convert-combination-args`).  And the compiler recurses one level per
piece: SBCL's binding stack is 1 MB, compiled into the runtime
(`validate.h` 15 `BINDING_STACK_SIZE`), and ended at 369 nested pieces.  The
pieces must be SIBLINGS: section 3.8.

**2.5 What does not change between 2.5.2 and 2.6.0.**  All of the above.
2.6.0 added one regression of its own kind (a `let*` of N float variables,
Launchpad 2192182, fixed after 2.6.0); the cells above have no such `let*`.

## 3. The option space

Twelve options, each with the text it would emit for the seven-line script
of section 1, what it measured, and what it cannot do; then the survey of
other compilers (3.13) and the disagreements (3.14).  The cells and their
tables are in section 5; a number quoted here is from there.

### 3.1 Nothing; a bigger heap; wait for SBCL

`--dynamic-space-size` moves the death, not the curve: the exponents of
section 2 are 1.6 to 3, so twice the heap buys 25 to 55 % more statements,
and the TIME is untouched (the 600-line script would take its five minutes
and then finish).  Upstream has taken reports of this family one by one for
fifteen years (Launchpad 394206 / 792363 constraint sets, 1379661 local
calls, 1886817 `handler-case` groups, closed "not exponential"; 2192182 and
2192181 open or just fixed), and each fix is in a NEWER SBCL than the floor.
The two list-membership spots of section 2.2 are worth a report with a plain
repro (decision 8), and it would not help 2.5.2.

### 3.2 Promote the file-level `my` to a global cell (today's device)

```lisp
(p-defcell $total (make-p-box nil) :lexical t)   ; one top-level form each
(p-scalar-= $total 0)
(p-foreach ($_ @list) (p-incf $total $_))
```

Every statement is its own form, so nothing is superlinear.  It is what
keeps the declare-as-you-go script alive today: at 1,000 declarations the
trigger promotes the first 650.  What it costs: the lexical is a box in a
global cell, so every use is generic (the review's raw counting loop: 12x);
and it exists only at file level -- a sub body, a loop body and a generated
sub have no such device.  JRuby's answer to the same cliff was this one (all
locals of a chained script body move to a heap scope, section 3.13), and
JRuby's authors called its cost by name.

### 3.3 A cheap compiler policy on a big form; the inlining cap

```lisp
(locally (declare (optimize (speed 0) (debug 0) (safety 1) (compilation-speed 3)))
  (p-let ((@list ...)) ...))                       ; the whole form, unchanged
```

Proclaimed for the whole text (table 5.9), it cures some shapes and not
others: 300 regex literals 5.0 s / 326 MB -> 0.72 s / 44 MB, a 400-statement
loop body 2.8 s -> 0.57 s, the raw counter from no output in 120 s to
0.26 s; nothing on the statement-modifier `for` (6.6 s -> 6.7 s; `fm600`
still no output in 120 s), little on 2,000 statements in a sub (5.9 s ->
4.1 s, 210 MB) and on 100 labelled loops (490 -> 338 MB live, rss 688).
It makes the constant smaller where the cost is in the optimizer and leaves
the exponent; the review priced its run cost at 3.3x on everything in the
form.  Section 5.8 has its one clear use: a generated sub that is compiled
at every run.  .NET's JIT, V8 and JavaScriptCore do exactly this by
themselves over a size limit (3.13) -- as a last resort, in hosts whose
users do not expect the big function to be fast.  The inlining cap
(`notinline` on the arithmetic) is the mild form of the same and is priced
in section 5.6.

### 3.4 Chunks as local functions (`flet`)

```lisp
(p-let ((@list ...))
  (flet ((chunk-1 () (p-array-= @list (vector 3 4 5)) ...)
         (chunk-2 () ...))
    (declare (notinline chunk-1 chunk-2))
    (chunk-1) (chunk-2)))
```

The obvious cut, and it does not cut: a local function is in its caller's
component (section 2.1).  The cut text with its parts as local functions
against the uncut text (table 5.9): 300 regex literals 4.5 s / 223 MB
against 5.0 / 326; 300 `for` modifiers 6.6 / 182 against 6.6 / 183; 2,000
statements in a sub 6.4 / 427 against 5.9 / 356 and 100 labelled loops
4.8 s against 2.8 s -- both WORSE.  All hazard programs pass in this form:
it is correct and it buys nothing.

### 3.5 Chunks lifted to top-level functions (the review's C')

```lisp
(defun %chunk-17 (@list $total) ...)               ; a top-level form of its own
(p-let ((@list ...)) ... (%chunk-17 @list $total) ...)
```

A real cut: the review measured 3 to 8 times less compile time and 3 to 14
times less live memory at K = 25, and recommended it.  What this study adds:

- **It does not need the lift.**  The same function written in place inside
  a `load-time-value` is the same separate component (2.3), and measures the
  same (3.6, 3.8).  What the lift adds is only work: a generated name per
  chunk and per unit, a second place in the file for part of a statement
  list, and the order of top-level forms -- a chunk's `defun` must be
  evaluated before the form that calls it, in a text where `BEGIN` blocks,
  `use` lines and package switches are top-level forms too, and where
  `in-package` is a READ-time event per top-level form.
- **Its boundary rule leaves the ordinary script uncut.**  "A `my` ends a
  chunk" (5.3 choice 2) means a script that declares as it goes has no run
  of statements to lift: last night's second finding, confirmed here (the
  `flat` column of section 5.1: 1.82 s / 149 MB cut, 1.73 s / 150 MB
  uncut).  The cure is to give the REST of the list to the chunk, and then
  the chunks form a chain whether they are lifted or not.

So C' with its boundary rule fixed IS the recommended design, written in
place instead of at top level.  Nothing in the recommended form prevents a
backend from lifting.

### 3.6 The chunk in place (`p-chunk`; last night's first finding)

```lisp
(p-let ((@list ...))
  (p-array-= @list (vector 3 4 5))
  (p-chunk (@list)                                 ; = (progn ...) + a promise
    (p-let (($total :scalar 0))
      (p-foreach ($_ @list) (p-incf-raw $total $_))
      (p-chunk (($total :val) @list) ...))))       ; the rest of the list: NESTED
;; SBCL: (funcall (load-time-value (lambda (@list) ...) t) @list)
```

Confirmed as a mechanism: `fm600` cut into 23 such functions compiles in
1.18 s / 39 MB through the text door and 1.19 s / 40 MB as a fasl, where
uncut it gives no output in 150 s.  As a closed chunk (a run of statements
between two declarations, the review's boundary) it has 3.5's hole.  As a
TAIL chunk (the rest of the list, shown above) it cures the declaring script
at 300 declarations and then fails with depth, because the rest of the rest
is inside it (section 2.4, table 5.2): at 1,000 declarations the text loads
in 5.0 s / 204 MB, at 3,000 the build fails at 1,051 MB, at 10,000 the
compiler's binding stack ends after 369 nested chunks (784 MB live).

### 3.7 The nested chain (a failed repair of 3.6)

The same nest written so that the REST would be compiled FIRST (a `let`
whose value form holds the function of the rest).  It measured like 3.6
(1,000 declarations: 5.5 s / 226 MB; 3,000: heap exhausted), because SBCL
converts a `let`'s body before its values (2.4).  Recorded so that nobody
tries it again.

### 3.8 The flat chain (`p-chain`: RECOMMENDED)

The text of 6.2.  The parts are siblings; each is compiled alone and
dropped.  It measured (sections 5.1 to 5.7): every cliff cell in 0.1 to
1.6 s and 27 to 69 MB where the stock text takes 0.4 to 12 s and 139 to 654
MB or dies; 10,000 declarations in 18 s / 141 MB for the text and 39 s / 215 MB
for the build, where the nested forms died at 3,000; no run cost on loops
over boxes, containers, strings and calls, 1.14x to 1.46x on a raw counting
loop whose counter crosses a cut (5.4); the recursion limit unmoved; every
hazard program as before the cut, also at a cut every 2 statements, also
under `PCL_OPT=none`, also on SBCL 2.5.2.  What it cannot do: cut inside ONE
statement (a single expression of 100,000 characters is still one function:
3.12 is the lever there); pass a thousand variables through every cut
cheaply (5.2: today's promotion stays in front of it); and it is only as
good as the emitter's promise, which is why the promise is checked (6.2).

### 3.9 Lazy parts (compile a part at its first call)

The same text; the vector holds each part's SOURCE and a site compiles it on
first use (text door only -- a fasl holds compiled parts).  On a
straight-line script every part runs, so nothing is saved: lazy equals eager
within the weather on all 15 cells of 5.1 and at 10,000 declarations.  It
changes one thing a user can see: the time to the FIRST output, because part
0 runs before part 1 exists.  It also moves compile-time errors of a part to
the middle of the run, needs a lock per part once threads matter, and makes
the text door and the build door differ in kind.  Not recommended now;
decision 7 keeps it as a named later lever for first-run latency.

### 3.10 The interpreter for run-once code

```lisp
(let ((sb-ext:*evaluator-mode* :interpret)) (load text))   ; no emission change
```

SBCL's own interpreter runs every cliff cell in 0.03 to 0.11 s -- there is
no compile at all (fm600 0.11 s / 42 MB; 300 regex literals 0.04 s; 100
labelled loops 0.05 s), and all hazard programs passed under it.  This is
Racket CS's design ("interpreter mode is used only for the outer contour of
an especially large linklet", limit 10,000 nodes), Julia's (a top-level
thunk is interpreted unless it holds a loop), Chez's and ABCL's fallback
(3.13).  Three things rule it out as THE cure here:

- a file-level loop is ordinary in a script, and interpreted it ran 35x
  slower (200,000 x `$s += $_`: 1.38 s against 0.04 s compiled);
- the exit build compiles the same text with `compile-file`, so the cliff is
  still there for the fasl -- the first face of section 1 goes, the second
  stays;
- `sb-eval` evaluates a `load-time-value` form at EVERY evaluation
  (`full-eval.lisp` 1004), and `cl/pcl-runtime.lisp` uses the form 20 times
  for once-only state; that reading was not audited.

It could come back later as Racket's hybrid (interpret the outer contour,
compile each sub and each loop) on top of the chain; nothing in the chain
blocks it.

### 3.11 SBCL's knobs

- `sb-c::*reoptimize-limit*` 1 with `sb-c::*max-optimize-iterations*` 1 (the
  review's 5.3 choice 5 named the first).  It cures exactly ONE shape -- the
  raw counter assigned 478 times (#6593): from no output in 120 s to 0.79 s /
  86 MB -- and moves no other cell (300 regex literals 5.0 -> 4.7 s; 400
  statements in a loop 2.8 -> 3.3 s; `fm600` still no output).  As far as
  measured it is free and harmless, but it is not the cure, and behind the
  cut it is not needed: the same counter cut takes 0.17 s / 27 MB.
- `sb-c::*constraint-propagate*` nil.  Not usable: SBCL 2.6.0 fails with an
  internal compiler error ("full call to sb-c::%instance-typep") on eight of
  the nine cells.
- A larger heap: 3.1.  The interpreter: 3.10.  A global policy: 3.3.

The profile of section 2.2 says why no knob can do it: the cost is in five
places in three phases, and each knob reaches one.

### 3.12 Emit less: the lowering that writes every operand twice

Found on the case the reviewing session sent during this study (s552h, the
CPAN-D sample: `String-Sections` `t/01_parse_lines.t` dies of heap
exhaustion while SBCL compiles the constructor Moo generates for a class of
eight typed attributes -- 9,376 characters of Perl, one `p-sub` of 756,414
characters of Lisp, each attribute's check four times).

**Which lowering.**  A comma expression in the VALUE position of a block
whose context is known only at run time -- the last statement of a `do { }`
or `eval { }` body, which is how Moo's generator writes its checks:
`(A, B, C)` there is emitted by `Pl/ExprToCL.pm` (two sites, lines 5982 and
6566 on main) as

```lisp
(if (eq *wantarray* t)
    (p-flatten-args (list A B C))      ; list context: every value
    (progn A B C))                     ; else: the last
```

with every operand in BOTH arms.  One such block inside another gives four
copies of the inner one's operands, three give eight: 2^depth.  Moo's check
is two deep in the real constructor (four copies) and three deep in this
study's generator (eight).  The cure is one form that evaluates each operand
once and keeps the values only in list context -- `v3/commamac.lisp` is six
lines, `v3/dedup.lisp` rewrites emitted text to it for the measurement:

| the generated constructor | Lisp characters, as emitted -> one copy | as emitted (today: under the cheap policy) | one copy | the chain alone, K = 25 | one copy + chain |
|---|---|---|---|---|---|
| the sample's: `String::Sections`, 8 attributes (81 such commas) | 132,999 -> 41,882 | 6.24 s / 488 MB, then the build FAILS at rss 1,038 MB | 1.18 / 122 | HEAP | 1.08 / 122 (not cut: under T) |
| this study's generator, 14 attributes (98) | 114,342 -> 39,435 | HEAP | 1.47 / 211 | 2.84 / 73 (build 3.64 / 277) | 0.60 / 57 |
| 20 attributes (140) | 161,958 -> 54,909 | HEAP | 3.25 / 314 (build 2.74 / 588, rss 958) | 3.32 / 119 (build 4.51 / 362) | 0.75 / 61 |
| 40 attributes (280) | 320,678 -> 106,489 | HEAP | HEAP | 6.85 / 128 (build 9.52 / 611, rss 808) | 1.47 / 77 (build 1.68 / 165) |

(text door, cpu s / live MB; every running cell prints perl's line; the last
three columns at the DEFAULT policy -- a sub over 64,000 characters is
emitted today under the cheap policy, and with one copy these bodies are
under that size; `logs/v3-policy2.log`, at load 10 to 16.)  On the six
largest generated subs of the CPAN-D sample, through the eval door, one
copy alone takes the two that exhaust the heap today to 1.6 and 3.0 s, and
`String::Sections::new` from 4.5 s / 520 MB to 1.1 s / 139 MB (section 5.8).

**What it means for the staging.**  It is a separate lever and it comes
FIRST.  It is an ordinary emission fix (one runtime form, two sites); it
alone makes the sample's constructors compile; and the cut alone does NOT
serve them -- the weight is in a few heavy statements, so at K = 25
statements a part still holds 15,000 to 35,000 characters of repeated
operands (the sample's own constructor: heap exhaustion with the chain
alone at the default policy).  But one copy is not the end either: one
function still grows with the class (20 attributes: 588 MB in the build,
rss 958 MB; 40: dead), and there the cut is what holds.  Both together are
the best cell of every row.  Section 7 puts the one-copy form in front of
batch A as a member of its own.

### 3.13 What other compilers do (the survey; `web-research.md` has the sources)

| system | trigger | how the pieces share state | exits out of a piece | cost named |
|---|---|---|---|---|
| Nashorn (JS on the JVM, 64 KB method limit) | weight over 32 KB | each chunk a nested function called in place; a variable used across the cut becomes a heap "scope symbol" | the chunk returns an integer state, the caller switches on it | -- |
| JRuby 1.x | every 500 top-level statements | ALL locals of a split body move to a heap scope | cuts only between root statements; piece i ends by CALLING piece i+1 | "we can only split methods that are long but flat" |
| Spark SQL codegen | 1,024 characters per method; later "generate, compile, split only if over 8,000 bytecodes" | inputs as parameters, mutable state as fields | pieces return a value | a method too long to JIT: 10x slower |
| Emscripten outlining (asm.js) | size in AST nodes | only the needed locals are spilled to the stack | a control variable set in the piece, tested after the call | SQLite: compile over 4x faster at +7 % run time when cut in two; +35 % at a finer cut; over 4x slower at the finest |
| LLVM CodeExtractor | (a pass) | inputs as arguments, outputs through pointers | the outlined function returns a selector | refuses when an exception region crosses |
| Racket CS | 10,000 nodes | the outer contour is interpreted; inner lambdas are compiled, their captures passed in | -- | "most Racket modules have no interpreted component" |
| ABCL, Jython | the JVM's 64 KB | the oversized unit is interpreted | -- | "more inefficient" |
| .NET RyuJIT, V8, JavaScriptCore | 60,000 bytes of IL, 2,000 blocks or locals; 60 KB of bytecode | no cut: the function is compiled without optimization | -- | -- |
| javac, Scala, Kotlin, Clojure (function bodies) | -- | no cut: "code too large" | -- | -- |

What carries over.  (1) Every splitter that works cuts BETWEEN statements of
a flat list and passes or heap-allocates what crosses -- none cuts inside an
expression.  (2) JRuby's shape -- piece i calls piece i+1 -- is the chain;
JRuby paid for it by moving every local to the heap, which the entry lists
avoid.  (3) Exits are forwarded by a state value everywhere (Nashorn, LLVM,
Emscripten): the forwarded `next` / `last` / `redo` is that device.  (4) The
measured trade-off (Emscripten) says FEW LARGE pieces, and a trigger that
leaves small programs alone: K and T of 6.4.  (5) Spark's later rule --
compile first, split only what is over -- does not fit a host whose cost is
the compile itself.

### 3.14 Where this study disagrees with the review and with last night

| claim | this study | the measurement |
|---|---|---|
| review 5.3-1: lift the chunks to top-level functions (C') | the same functions in place | 3.5; equal compile numbers, no names, no form order |
| review 5.3-2: "a `my` ... ends a chunk" | a `my` is passed on | the declaring script stays one function under that rule: 1.82 s / 149 MB cut against 1.73 s / 150 MB uncut at 300 declarations |
| review 5.3-4: the cut retires the promotion triggers and the cheap policy | the promotion stays (it bounds the variables alive across cuts); the cheap policy stays for string evals | 1,000 variables alive as one nest: 29 s / 347 MB in a chain, 2.4 s / 84 MB with the promotion in front (5.2); `_sha1`: 0.40 s cheap against 4.8 to 8.2 s at the default policy, per run (5.8) |
| review 5.3-3: the MIXED rule for a raw lexical that a chunk writes (pass it in and return it) | forward only; a variable assigned across a cut the other way is a box | returning it is a silent lost write when the part is left by a throw: `hz/h43-dynexit.pl` prints 334 where perl prints 344 (section 4, H5) |
| review 5.3-2: K = 25 statements | K = 25 holds for light statements (the knee of 5.5); a size bound beside it for heavy ones | `String::Sections::new` as emitted: 8 parts and 1.71 s / 236 MB at K = 25 statements, 112 parts and 0.78 s / 42 MB at K = 5 (5.5) |
| last night 1: a chunk can stay in place as `(funcall (load-time-value (lambda ...)))` | CONFIRMED | `fm600` in 23 in-place functions: 1.18 s / 39 MB text, 1.19 s / 40 MB build; and by SBCL's source each is a component of its own (2.3).  NESTED in place it fails with depth (3.6) |
| last night 2: "a `my` ends a run" leaves the declaring script one function; a DECLARING chunk was proposed, not measured | CONFIRMED, and the declaring chunk measured: nested it fails with depth (3.6), as a flat chain it holds to 10,000 declarations | 5.2 |
| last night 2: the s2 shape "costs SBCL nothing extra" | CORRECTED for size: at 300 declarations it is cheap (0.68 s / 97 MB), at 1,000 without promotion it exhausts the heap | 5.2 |
| last night 2: the transpiler's peak (643 / 529 MB) is #213 | CONFIRMED: 6.2 s and 643 MB for 300 declarations, 16.7 s and 1.13 GB for 1,000; 96 % of the text is indentation | section 8 |
| last night 3: a `my` of a BOX is `(p-let (($m :box (make-p-box nil))) (p-my-= $m INIT) ...)`, only a raw `my` has its initialiser in the binding | CONFIRMED in the emitted text | `my $m = 5; my $r = \$m; my $n = 6;` is emitted as `(p-let (($m :box (make-p-box nil))) (p-my-= $m 5) ... (p-let (($n :scalar 6)) ...`; a cut between the binding and the `p-my-=` is therefore legal and the box is an object entry |

## 4. The hazards

Each with the program that shows it.  "Shown" means the program gave a WRONG
or a refused result with the rule off and perl's answer with it on; the
command is under the table.  `hz/` holds the 27 programs (`h01` .. `h44`);
all of them behave cut as they do uncut, through both doors, at a cut every
2 and 5 statements (section 5.3; `h44` with the resolver of H20; uncut, two
differ from perl by listed limits, H19, and one meets a bug of today's
emission, #7050).

| # | hazard | the program | with the rule OFF | the rule | who enforces it |
|---|---|---|---|---|---|
| H1 | a part names a lexical that is not among its entries -- it would read the name's GLOBAL cell (every lexical name has one), which is undef | `h42-promise.pl` with one entry removed (`demo-p1.sh h42-promise 3 '$NAME'`) | exit 0, `sum=6 avg=2 name= len=`; perl `name=ada lovelace len=12`.  SILENT | promise 2 | the macro: compile-time error "the lexical variable $name is named in a later part but is not in the IN list of part 3" |
| H2 | a part assigns a by-value variable of the function around the chain; the assignment goes to the part's copy | `h10-raw.pl` cut at 3 with the return list removed (`demo-p2.sh h10-raw 3`) | exit 0, `1067 43 ...`; perl `1074 43 ...`.  SILENT | promise 3a | the macro: compile-time error "$total is assigned in a chunk but is not in its :out list" (the prototype's wording) |
| H3 | a by-value variable that a closure captured and that is assigned later: the closure and the part hold two copies | `h12-closures.pl` at 2 (`demo-var.sh h12-closures 2 PINNED=off`) | exit 0, one field 6 where perl has 8.  SILENT | promise 3c | the EMITTER (the macro cannot see a closure made elsewhere); a gate row with this program at K = 2 |
| H4 | an unlabelled `next` / `last` / `redo` in a part: its loop is not in the part's function | `h41-exits.pl` at 2 (`demo-var.sh h41-exits 2 CHUNKEXITS=never`) | REFUSED by SBCL, 11 compile errors ("attempt to GO to nonexistent tag: :next", "return for unknown block: nil").  Loud | forwarded exits (6.2).  The alternative -- do not cut where an exit follows -- keeps 21 of this program's 42 cuts | the macro |
| H5 | a part returns an assigned outer variable (`:out`), and is left by a THROW: the value never comes back | `h43-dynexit.pl` at 2 (`demo-var.sh h43-dynexit 2 DYNPAD=off`): a counter is added to, then a called sub does `next` | exit 0, `dyn: 334`; perl `dyn: 344`.  SILENT.  The same with `die` inside an `eval` (`h28-lostwrite.pl`) and a labelled `next` | no `:out` in the form: promise 3a + a box | the form's definition.  (The prototype's `:out` passed every hazard program until this one was written: its rule knew labelled loops and `eval` blocks as landing pads and had missed the loop that a called sub may leave) |
| H6 | pieces nested in pieces: memory per level, and the compiler's own recursion | the declaring script at 3,000 and 10,000 (`deep.sh`, the first prototype) | 3,000: the fasl build fails at 1,051 MB; 10,000: "binding stack exhausted" at 369 nested chunks | the parts are siblings | the form's shape |
| H7 | a loop's `:continue` form taken for a statement of its body, and cut away from it | `perl-tests/loopctl.t` cut at 5 | 13 of 67 rows not ok ("no label on while() successful next": got 0) | `:continue` is an option of the loop | the emitter; `loopctl.t` in the K = 2 sweep |
| H8 | an entry that is no lexical: a file's dynamic variables (`$a`, `$b`, a `local`'d package variable) are bound by `let` too | `perl-tests/local.t` cut at 5 | REFUSED: "p-chain-next: $b is in the IN list of part 2 but is not a lexical variable here"; 189 of 319 rows ran.  Loud | entries are lexicals only | the macro (it caught the study's own emitter) |
| H9 | a cut inside a goto region | `h01-goto.pl` | not shown wrong: the region's `tagbody` is one statement to the cut, by construction | never cut between a label and its goto's reach | the emitter; SBCL refuses a `go` out of a part loudly |
| H10 | the declarations in force at the chain (the inlining cap, a policy) do not reach a part, whose environment is null | the declaring script, 350 declarations in parts | not wrong, a cost: 3.6 to 4.3 s where the capped parts take 2.2 to 2.5 s | the macro repeats the policy and the `notinline` list in each part | the macro |
| H11 | PCL's generic macros hold a dead `setf` branch for a variable that is a box (`(p-post++ $c)`) | `h41-exits.pl` through the file door, when the assignment check was a compile-time error for every entry | REFUSED correct text (`.fasl.failed`) | promise 3d is a run-time trap, 3a a compile-time error | the macro |
| H12 | a part's value used as several values | all of `hz/` under `CHUNKMV=1` | 0 counted: the emission's statement lists are single-valued (a sub's list value is one object) | promise 5 | a counter in the prototype; a `Pl/t` row |
| H13 | per-site state: a flip-flop, `state`, `m//g` position, `each`, `/o` | `h40-sitestate.pl` at 2 (30 parts) | not shown: the state lives in cells and objects, never in the function that holds the site | -- | -- |
| H14 | `local`, a licensed filehandle's close, `caller`, the line register | `h16-local.pl`, `h21-fh.pl`, `h23-caller.pl`, `h04-die.pl` | not shown: the next part is CALLED inside the binding and inside the `p-scope-close`; a part is not a perl frame; `p-line` forms travel with their statements | -- | -- |
| H15 | a string eval reads the lexicals at its site | `h22-streval.pl` (159 entries over 25 parts) | not shown: the capture list names them, so they are entries | promise 2 covers it | the macro |
| H16 | the recursion limit (a part is one more Lisp frame) | `recdepth.sh`: a recursive sub of 60 statements, the call in the last part or in the middle; uncut, K = 25, K = 5 | no change: about 14,991 calls in all six cells.  The limit is SBCL's binding stack; a part binds no special | -- | -- |
| H17 | entry lists that grow with the program (every variable alive to the end) | the `s3` shapes (5.2), `synth3.pl` | a cost, not a wrong, and the chain's own superlinear term: 1,000 variables all alive as one nest 29 s / 347 MB, 3,000 dead; with today's promotion in front 2.4 s / 84 MB and 6.7 s / 36 MB | at file level the promotion stays in front of the chain (section 8) | the emitter |
| H18 | a variable's type or constant value known to SBCL in the one function and unknown in a part (it arrives as a parameter) | `runcost.sh` (5.4): a hot loop after 60 statements, its counter declared before them | a cost: nothing on loops over boxes, containers, strings, calls; 1.14x to 1.46x on a raw counting loop; 2.2x to 2.4x where the bound was a literal the one function folded | later levers: an entry type for a `:num` variable; a never-assigned literal bound again in the part | the emitter |
| H20 | a runtime macro asks the lexical environment WHAT A NAME IS, and inside a part the answer changed.  The foreach macros bind a lexical loop variable and localize a package variable's cell, and decide by "is the name a symbol macro here" (`%p-cell-loop-var-p`; the one such question in the runtime, four macros).  The prototype's device for the checks 3a / 3d makes an entry that belongs to the function around the chain a symbol macro | `h44-foreach-outer.pl` at 2 (`NAMEKIND=off`): `for $v (10, 20, 30) { ... }` over an outer `my $v`, in a body that is cut.  FOUND BY THE CORPUS (`perl-tests/closure.t`), not by a program written in advance | exit 0, `sum=116 seen=5 5 5` where perl prints `sum=161 seen=10 20 30`: the loop set the lexical's dead global cell and its body read the entry.  SILENT (closure.t: 56 rows of 279, and only because the test dies on the empty value) | ONE resolver of "a lexical or a cell", shared by the loop macros and the chain's checker: an entry's alias answers "a lexical" (6.2) | the runtime, in the batch that adds the form; `h44` as a gate row |
| H19 | the two stock differences among the hazard programs | `h24-phases.pl` (DESTROY at exit), `h32-format.pl` (`ns-format-write`) | the cut text differs from perl exactly as the uncut text does; both are listed in `docs/not-supported.md` | -- | -- |

```
cd scratch/s553p/v3
./demo-p1.sh h42-promise 3 '$NAME'          # H1
./demo-p2.sh h10-raw 3                      # H2
./demo-var.sh h12-closures 2 PINNED=off     # H3
./demo-var.sh h41-exits 2 CHUNKEXITS=never  # H4
./demo-var.sh h43-dynexit 2 DYNPAD=off      # H5
./recdepth.sh                               # H16
( cd ../v4 && NAMEKIND=off PLACE=only RAWOUT=never CHUNK=chain ./hz.sh 2 hz/h44-foreach-outer.pl )   # H20
```

Four of the twenty are silent when their rule is off (H1, H2, H3, H20) and
one is silent by design of a rejected option (H5).  H1 and H2 are closed by
the macro at compile time.  H3 is the one silent hazard that only the
emitter can close: it is one test (`:captured` and assigned) on a fact the
emitter already prints into the `p-let`, and its program is a gate row.

H20 deserves its own sentence, because it is the one this study did NOT
think of: twenty-six programs written to break the cut passed, and a file
of the corpus did not.  The checker's own device had changed the
answer to a question that one macro of the runtime asks the compiler.  The
repair is small and is measured (`v4/chunkmac.lisp`: the predicate shares
the checker's reading; `h44` and `closure.t` then equal the uncut run), and
the lesson is in the staging: the first bar of batch B is the whole sweep at
K = 2, not the hazard list.

## 5. Measurements

Every cell is one fresh SBCL process from the cached core under
`ulimit -v 3500000` and a timeout, with the dynamic space of the product
(1,024 MB).  "text" = the first run from text (`load` of the emitted file);
"build" = `compile-file` of the same text, the exit build.  Each cell gives
cpu seconds / the largest live heap after a collection during the compile
(MB); "rss" is the process's peak.  HEAP = "Heap exhausted"; "none" = no
output within the timeout.  The cut is made by the stand-in emitter
`v3/cut.lisp` on the text `pl2cl` emits (section 10 says what that leaves
open), K = 25 statements, T = 50 unless a table says otherwise; "parts" is
the number of parts it made.  Every cut cell's output was compared with
perl's: all the same.

The scripts are in `scratch/s553p/v3/` (a copy with every log:
`~/pcl-agent-scratch/s553/s553p/`); the command is under each table and
writes the log named beside it.

### 5.1 The cliffs: the review's cells, uncut and cut

| cell | uncut: text | uncut: build | chain: text | chain: build | parts | rss uncut -> chain |
|---|---|---|---|---|---|---|
| 300 regex literals | 4.64 / 326 | 4.83 / 319 | 0.62 / 49 | 0.59 / 48 | 11 | 632 -> 123 |
| 600 regex literals | HEAP | HEAP | 1.26 / 47 | 1.29 / 64 | 23 | 930 -> 143 |
| 300 statement-modifier `for` | 6.46 / 183 | 6.99 / 317 | 0.80 / 46 | 0.85 / 54 | 11 | 490 -> 131 |
| 600 statement-modifier `for` | HEAP | HEAP | 1.56 / 52 | 1.64 / 69 | 23 | 983 -> 142 |
| 50 labelled loops | 0.44 / 139 | 0.39 / 264 | 0.11 / 28 | 0.11 / 42 | 3 | 339 -> 108 |
| 100 labelled loops | 2.93 / 490 | HEAP | 0.19 / 38 | 0.21 / 57 | 7 | 1,013 -> 124 |
| 400 statements in a loop body | 2.99 / 157 | 3.31 / 169 | 0.40 / 34 | 0.47 / 41 | 15 | 302 -> 120 |
| 2,000 statements in a sub body | 5.99 / 356 | 7.11 / 654 | 0.99 / 39 | 0.98 / 41 | 79 | 908 -> 112 |
| a raw counter assigned 478 times (#6593) | none in 150 s | none | 0.15 / 27 | 0.15 / 31 | 18 | -- -> 97 |
| 200 gotos | 0.90 / 181 | 1.02 / 232 | 0.16 / 30 | 0.16 / 39 | 7 | 485 -> 108 |
| `fm600`: 600 lines of `$t += $_ for @a;` (the first face of section 1) | none in 150 s | none | 1.18 / 39 | 1.19 / 40 | 23 | -- -> 111 |
| the same with a `return` path (`fm600r`) | none | none | 1.33 / 39 | 1.35 / 39 | 23 | -- -> 110 |
| 300 declarations, one use each (`s1`) | 1.73 / 150 | 2.24 / 228 | 0.38 / 34 | 0.53 / 34 | 23 | 347 -> 103 |
| 300 declarations with a regex each (`s2`) | 0.68 / 97 | 0.80 / 83 | 0.26 / 27 | 0.34 / 31 | 23 | 208 -> 98 |
| two ordinary small programs (`r1M`, `r1O`: under T, not cut) | 0.06, 0.16 | 0.04, 0.12 | 0.05, 0.13 | 0.04, 0.11 | 0 | 88 -> 88, 107 -> 107 |

Three more columns of the same run, in the log: **closed chunks**
(`flat25`: the review's boundary rule, each chunk a `load-time-value`
function) equal the chain within the weather on every row but the two
declaring ones, where they cannot cut -- 1.82 s / 149 MB, the uncut
numbers; **lazy** parts equal the chain within the weather (every part of a
straight-line script runs); the chain **without forwarded exits** (no cut
where an exit follows) equals it too, on cells that hold no such exit.

```
./matrix.sh > ../logs/v3-matrix.log ; perl ../mread.pl ../logs/v3-matrix.log
```

### 5.2 Depth: the declaring script, and every variable alive to the end

The declaring script as ONE nest (the transpiler's own statement forms
without today's promotion, `synth.pl`: the emission as it would be if the
chain were the only device), chain K = 25:

| declarations | parts | text | build | rss | second run, from the fasl |
|---|---|---|---|---|---|
| s1, 300 | 23 | 0.50 / 34 | 0.82 / 36 | 105 | |
| s1, 1,000 | 79 | 1.60 / 46 | 2.42 / 65 | 137 | |
| s1, 3,000 | 239 | 5.63 / 64 | 7.96 / 68 | 141 | 0.04 s |
| s1, 10,000 | 799 | 17.92 / 141 | 38.87 / 215 | 301 | 0.3 to 0.5 s |
| s2, 300 | | 0.31 / 27 | 0.38 / 30 | | |
| s2, 1,000 | | 1.08 / 35 | 1.50 / 40 | | |
| s2, 3,000 | | 3.22 / 53 | 5.87 / 85 | | |
| s2, 10,000 | | 13.07 / 142 | 31.52 / 225 | 305 | |

Time per declaration is flat (1.6 to 1.9 ms through the text door from 300
to 10,000); the live heap grows slowly (34 to 141 MB) -- the functions
themselves.  The same nest in the two NESTED layouts of 3.6 and 3.7 (leg 2,
`logs/deep.log`): 1,000 declarations 5.0 s / 204 MB and 5.5 s / 226 MB;
3,000 heap exhaustion or a failed build at 1,051 MB; 10,000 "binding stack
exhausted" after 369 chunks.  Uncut, the nest of 1,000 exhausts the heap.

What the transpiler does TODAY with the same script, measured on its real
output (it promotes the first 650 declarations to global cells and leaves a
nest of 350):

| | `pl2cl` itself | emitted text | SBCL, uncut | SBCL, the nest of 350 cut |
|---|---|---|---|---|
| s1, 300 declarations | 6.2 s, 643 MB peak | 1.9 MB, 96 % of it indentation | 1.73 / 150 | 0.38 / 34 |
| s1, 1,000 declarations | 16.7 s, 1.13 GB peak | 2.68 MB, 92 % indentation | text 3.65 / 214, build 6.74 / 297, rss 477 | text 1.82 / 37, build 4.34 / 54, rss 126 |

The transpiler's own cost is the larger half of this script's first run, and
it is the PRINTED NEST (#213, #6720): section 8.

**Every variable alive to the end** (`s3`: N raw declarations, then N
statements that each read one of them; the worst case for what a part must
be passed -- every part is passed everything still to be read):

| N | as `pl2cl` emits it (promotion on): uncut | the same, chain | ONE nest (no promotion), chain |
|---|---|---|---|
| 100 | 0.30 / 50 | 0.17 / 29 (7 parts) | 0.23 / 36 (7 parts, 408 entries in all) |
| 300 | 1.02 / 109 | 0.61 / 56 (23) | 1.57 / 66 (23 parts, 3,632 entries) |
| 1,000 | (not run) | 2.36 / 84 (48) | 29.15 / 347 (79 parts, 40,116 entries) |
| 3,000 | (not run) | 6.68 / 36 (0: every declaration promoted) | DIES, rss 1,038 MB (239 parts, 360,356 entries) |

This is the chain's own superlinear term, and the table is the reason
section 8 does NOT retire today's promotion: a part costs SBCL about 0.3 ms
per entry at 150 entries and 0.7 ms at 500, so N variables alive across N/K
cuts cost N^2 / K entries.  Three repairs were tried.  The checker is not
the cost (off: 31.4 s).  A cut rule that weighs the entries (no cut until
the part's own weight is half, or a quarter, of the entries it would pass)
makes fewer and larger parts and DIES at 1,000 (rss 992 and 1,033 MB).
Closed parts for the second half (passed only what they name) take 7.0 s /
399 MB at 1,000 with the 1,000 declarations left in one function.  What
works is what exists: at file level the promotion bounds the live set, and
the chain cuts what it leaves (the middle column).  The same shape with
every variable a box (`s3box`) behaves the same: 0.22 / 30 at 100, 0.97 /
57 at 300, 2.12 / 63 at 1,000 with promotion.

One more thing this shape met: at 3,000 declarations of the `s3box` kind
(6,005 lines) `pl2cl` itself ran out of memory after 96 s at the 3.5 GB
limit and ended with a segmentation fault -- #213 / #6720 again, at a size
no program of the samples has.

```
./deep.sh > ../logs/v3-deep.log
SHAPES="s3 s3box" NS="100 300 1000 3000" STOCKMAX=300 ./cross.sh > ../logs/v3-s3.log
perl ../synth3.pl 1000 > s3.lisp ; PLACE=only RAWOUT=never ./cut.sh s3.lisp s3.cut.lisp ; CHUNK=chain ./run1.sh s3.cut.lisp both
```

### 5.3 Correctness: the hazard programs and the corpus

The hazard programs of section 4, each through both doors, output compared
with perl (25 programs in leg 3's first rows; `h43` was written after them
and is in the last three rows, `h44` after those: the paragraph under the
corpus table):

| the cut | same as perl | note |
|---|---|---|
| uncut | 23 of 25 | `h24-phases` and `h32-format` differ uncut: listed in `docs/not-supported.md` |
| K = 2, chain | 23 of 25 | the same two, the same way |
| K = 2, lazy parts | 23 of 25 | |
| K = 5, chain | 23 of 25 | |
| K = 3, closed chunks | 23 of 25 | |
| K = 2, the meaning itself (parts spliced: `progn`) | 23 of 25 | the splice IS the uncut program |
| K = 4, every exit forwarded, several-values check on | 23 of 25 | 0 bodies with several values |
| K = 2, emitted under `PCL_OPT=none` | 23 of 25 | |
| THE RECOMMENDED FORM ALONE (no `:out`, no closed chunk), all 26 programs, K = 2 | 24 of 26 through the text door, 23 of 26 through the fasl | 617 parts, 71 cut points refused by the rules of 6.3.  The third fasl difference is `h43-dynexit`, whose UNCUT fasl fails the same way: a bug of today's emission that the program met by accident (#7050, below) |
| the same, K = 5 | 24 of 26 and 23 of 26 | 219 parts, 22 refusals |
| SBCL 2.5.2 (5.7), all 26, K = 2 | 24 of 26 | the same two |

**A bug of today's emission, met on the way** (#7050, filed): a script that
defines its own `sub skip` (or `ok`, or `diag`) runs right the first time
and dies with a Lisp backtrace from its cached fasl on every later run
(`use-package (pl-skip) causes name-conflicts in #<package "MAIN">`).
`h43-dynexit.pl` has such a sub; the cut has no part in it.  A second one
(#7051, filed, rare): `for $v (...)` over a file-level `my $v` that a named
sub reads is localized like a package variable, so the sub sees the loop's
element where perl's sees the outer value (`found/foreach-promoted.pl`); met
while reducing H20.

The corpus: the 111 files of `perl-tests/` that the corpus-diff population
names, each run uncut and cut, the TAP rows compared row by row.

| the cut | files whose TAP rows equal the uncut run's | files that got parts | parts | cut points refused (6.3) |
|---|---|---|---|---|
| leg 3 (the prototype as the hazard programs had left it): the recommended form, K = 25 | 110 of 111 | 57 | 270 | 6 |
| the recommended form, K = 5 | 110 of 111 | 95 | 2,043 | 71 |
| the chain with `:out` and closed chunks, K = 5 | 110 of 111 | 95 | 2,056 | 20 |
| leg 4 (with the shared name resolver of 6.2): the recommended form, K = 25 | **111 of 111** | 57 | 270 | 6 |
| the recommended form, K = 5 | **111 of 111** | 95 | 2,043 | 71 |

(31,620 TAP rows a run, 531 of them `not ok` uncut and the same 531 cut;
each file through the sweep's own loader with recovery, `cl/pcl-test.lisp`
and the skip registry.)  The compare reported three files; each was read:

- **`closure.t`: a real difference, and silent.**  56 rows of 279 in all
  three variants of leg 3, exit status 0.  The cut text run as a SPLICE
  (`CHUNK=progn`) gives all 279, so the text was right and the SBCL
  expansion was not: hazard H20 of section 4 -- `for $inner_sub_test
  (@inners)` over a `my` of the enclosing block, inside a loop body that was
  cut.  With the shared resolver (leg 4) the file equals the uncut run at
  K = 25 and K = 5.  It is the only file of the 111 that holds such a loop
  (the resolver prints a line when it is asked about an entry: two loops,
  one file; `logs/v4-namekind-r5.txt`).
- **`magic.t`: no row differs.**  Four `#` diagnostic lines print the
  process's own command line, which names the text file (`magic.lisp`,
  `magic.r25.lisp`).
- **`sprintf2.t`: no result differs.**  Four row NAMES hold a memory address
  (`%p`), which changes from run to run.

`perl tapdiff.pl` classifies them; `logs/v3-tap-diffs/` and
`logs/v4-tap-diffs/` hold the TAP files.  The refused cut points are 6.3's
refusals at work: 57 of the 71 are in `scalar.t`, where ONE by-value
variable that a closure captured and that is assigned afterwards would be an
entry at 57 cut points (promise 3c; the second verdict of 6.3 makes it a
box and allows them).  Run time is not a
result here (each cell is transpile + compile + run on a shared box), but
no file ran longer cut: the 57 files that got parts at K = 25 took 568 s
uncut and 523 s cut in leg 4.

The hazard programs again with the resolver (`logs/v4-hz-k2-only-fix.log`,
`-k5-`): all 27 at K = 2 (631 parts, 71 refusals) and at K = 5 (225 parts,
22 refusals) behave as uncut through both doors -- 24 equal perl, `h24` and
`h32` are the listed stock differences, `h43`'s fasl is #7050 uncut and
cut.  `h44` with the resolver off (`NAMEKIND=off`) differs through both
doors.

```
for spec in "2 chain" "2 lazy" "5 chain" "3 flat" "2 progn"; do ./hz.sh $spec; done
PLACE=only RAWOUT=never CHUNK=chain ./hz.sh 2        # the recommended form alone
./hz-none.sh 2 ; ./sbcl252.sh > ../logs/v3-sbcl252.log
( cd ../../../perl-tests && ls *.t ) | xargs -P 4 -n 1 ./tapcmp1.sh > ../logs/v3-tap.log
perl ../tapread.pl ../logs/v3-tap.log ; perl ../tapdiff.pl TAPDIR ../logs/v3-tap.log
../v4/leg4.sh                       # the same with the resolver: logs/v4-tap.log, v4-hz-*-fix.log
```

### 5.4 The run cost of a cut

A cut puts a call (a `funcall` through a vector, the entries as arguments)
where there was none, and takes the types SBCL had inferred across it.
Eight hot loops and three variants of them, each program uncut and cut in
the same image, in turn:

| bench | uncut | chain | chain, entries declared `number` | chain, every call with the exit protocol | closed chunks with `:out` | chain / uncut |
|---|---|---|---|---|---|---|
| `for (1..$n) { $s += $_ }` | 0.041, 0.040 | 0.047, 0.047 | 0.048, 0.047 | 0.049, 0.048 | 0.047, 0.046 | 1.18x |
| C-style `for`, `$s = $s + $i` | 0.021, 0.022 | 0.047, 0.051 | 0.044, 0.045 | 0.049, 0.051 | 0.051, 0.054 | 2.24x |
| `while ($i < $n) { $i++; $s += $i }` | 0.022, 0.025 | 0.053, 0.054 | 0.042, 0.046 | 0.050, 0.053 | 0.025, 0.027 | 2.41x |
| `$s = ($s * 3 + int($i / 7)) % 1000003` | 0.035, 0.035 | 0.045, 0.046 | 0.043, 0.042 | 0.042, 0.042 | 0.043, 0.042 | 1.29x |
| a hash and an array element per pass | 0.143, 0.144 | 0.145, 0.144 | 0.140, 0.145 | 0.143, 0.145 | 0.140, 0.139 | 1.01x |
| `$t .= "x"` and `length` | 0.069, 0.069 | 0.068, 0.071 | 0.069, 0.066 | 0.072, 0.073 | 0.065, 0.065 | 0.99x |
| a sub call per pass | 0.058, 0.060 | 0.059, 0.058 | 0.056, 0.055 | 0.056, 0.057 | 0.058, 0.057 | 1.00x |
| a loop in a loop | 0.013, 0.014 | 0.019, 0.020 | 0.017, 0.017 | 0.019, 0.020 | 0.018, 0.019 | 1.46x |
| C-style `for`, the bound not a literal | 0.040, 0.039 | 0.052, 0.051 | 0.046, 0.045 | 0.053, 0.053 | 0.053, 0.049 | 1.31x |
| `while`, the bound not a literal | 0.044, 0.044 | 0.054, 0.050 | 0.044, 0.042 | 0.053, 0.053 | 0.038, 0.039 | 1.14x |
| `for (1..$n)`, the bound not a literal | 0.036, 0.039 | 0.050, 0.050 | 0.049, 0.051 | 0.050, 0.052 | 0.050, 0.050 | 1.39x |

(seconds, the best of 9 repetitions in each of two rounds; the box at load
10.)  Each program declares `$n`, `$s` and a filler counter, runs 60 filler
statements and then the loop, so the cut falls between the declarations and
the loop: the worst case by construction.  Reading:

- **Nothing** on loops whose work is on boxes, containers, strings or calls
  (0.99x to 1.01x), and nothing from the exit protocol.
- **1.14x to 1.46x** on a raw counting loop whose counter or bound was
  declared before the cut: the variable arrives as a parameter, and SBCL no
  longer knows what it derived about it in the one function.
- **2.2x to 2.4x** in the two rows where the bound is a LITERAL (`my $n =
  5000000;`) that the loop's own test reads: uncut, SBCL sees the constant
  there; the same two loops with a computed bound lose 1.31x and 1.14x.
- Declared entry types win part of it back (the fourth column; `while` with
  a computed bound returns to the uncut time).  The emitter can declare a
  type only for a variable whose class is numeric (`:num`), not for a plain
  `:scalar`, so this column is the upper bound of that lever.

Two levers follow, neither built: an entry type for `:num` variables; and a
never-assigned variable with a literal initialiser bound again inside the
part instead of passed (the emitter has both facts).  And one comparison:
the device that keeps such a script alive today, promotion, makes the same
counter a global box -- 12x on the review's raw counting loop.  A variable
declared in the same part as its loop -- a loop's own `my`, an accumulator
set up just before it -- pays nothing.

The box rule (decision 2) on a loop body of 60 statements that writes
counters declared outside it:

| the loop body (60 statements, each `$z += $i & N`), `$z` declared outside the loop | uncut | cut |
|---|---|---|
| `$z` a raw slot (today's emission) | 0.047 to 0.052 | with `:out` (not recommended): 0.058 to 0.059; with the recommended form: NOT CUT (the refusal of 6.3), so the uncut time |
| `$z` a box (the verdict of 6.3) | 0.101 to 0.116 | 0.116 to 0.124 |

So the box rule costs **2.2x to 2.4x on its worst case** -- a hot body in
which every statement assigns the outer counter -- against 1.2x for `:out`,
and nothing where the body's work is not on that variable.  It applies only
to a body heavy enough to be cut (T = 50 statements); a smaller body keeps
its raw slot and today's speed.  This is decision 2 of section 9.

```
./runcost.sh > ../logs/v3-runcost.log ; BENCH="bodyout bodybox" ./runcost.sh
```

### 5.5 K, T and the unit of weight

K (statements per part), cpu s / live MB through the text door:

| cell | K = 5 | K = 10 | K = 25 | K = 50 | K = 100 |
|---|---|---|---|---|---|
| fm600 | 0.76 / 30 | 0.76 / 31 | 1.26 / 39 | 2.80 / 60 | 8.85 / 88 |
| 600 regex literals | 0.99 / 33 | 1.03 / 35 | 1.32 / 49 | 1.86 / 70 | 3.12 / 141 |
| 600 statement-modifier `for` | 0.89 / 34 | 0.94 / 43 | 1.25 / 51 | 2.48 / 79 | 4.06 / 121 |
| 2,000 statements in a sub | 1.99 / 35 | 1.68 / 35 | 1.63 / 39 | 1.87 / 43 | 2.50 / 60 |
| 400 statements in a loop | 0.75 / 29 | 0.61 / 30 | 0.69 / 34 | 0.95 / 52 | 1.30 / 71 |
| 100 labelled loops | 0.29 / 26 | 0.24 / 27 | 0.32 / 38 | 0.66 / 75 | 1.26 / 259 |
| 300 declarations (s1) | 0.90 / 30 | 0.71 / 31 | 0.70 / 34 | 0.90 / 38 | 1.16 / 51 |

The compile cost is flat from 5 to 25 and doubles by 50 on the heavy
shapes: K = 25 is at the knee, and K = 10 would be as good for the compiler
(it makes 2.5 times the calls at run time).

T (the size from which a list is cut at all): the same program at 25 to 400
statements, uncut -> chain, text door (`logs/v3-cross.log` has the build
door: the same picture):

| shape | N=25 | N=50 | N=75 | N=100 | N=150 | N=200 | N=300 | N=400 |
|---|---|---|---|---|---|---|---|---|
| regex literals | 0.12/31 -> 0.12/31 | 0.29/50 -> 0.23/51 | 0.83/76 -> 0.36/49 | 1.06/132 -> 0.50/55 | 2.28/168 -> 0.69/58 | 1.75/165 -> 0.38/39 | 3.95/326 -> 0.63/49 | 9.05/618 -> 0.74/46 |
| statement-modifier `for` | 0.08/28 -> 0.08/28 | 0.23/36 -> 0.18/42 | 0.55/51 -> 0.26/41 | 0.92/74 -> 0.37/45 | 2.17/97 -> 0.51/50 | 3.38/177 -> 0.66/50 | 5.98/183 -> 0.72/52 | 11.67/383 -> 0.92/52 |
| `$t += $_ for @a;` | 0.11/27 -> 0.11/27 | 0.48/35 -> 0.17/29 | 1.55/46 -> 0.24/33 | 3.38/58 -> 0.32/36 | 10.99/108 -> 0.41/40 | 24.40/189 -> 0.60/42 | 90.70/446 -> 0.84/42 | 93.28/351 -> 0.60/38 |
| statements in a sub | 0.02/0 -> 0.02/0 | 0.03/0 -> 0.03/0 | 0.06/34 -> 0.04/0 | 0.08/34 -> 0.05/0 | 0.09/31 -> 0.06/27 | 0.11/31 -> 0.07/27 | 0.26/60 -> 0.12/27 | 0.48/98 -> 0.15/29 |
| statements in a loop | 0.03/0 -> 0.02/0 | 0.07/32 -> 0.05/29 | 0.10/31 -> 0.07/30 | 0.14/32 -> 0.08/30 | 0.30/51 -> 0.11/30 | 0.52/74 -> 0.16/34 | 1.29/119 -> 0.23/34 | 2.19/157 -> 0.30/34 |
| labelled loops | 0.09/41 -> 0.05/28 | 0.38/140 -> 0.08/28 | 0.86/239 -> 0.11/33 | 2.29/490 -> 0.14/38 | HEAP -> 0.23/40 | HEAP -> 0.22/37 | HEAP -> 0.38/40 | HEAP -> 0.49/39 |
| declarations (s1) | 0.14/30 -> 0.12/31 | 0.34/44 -> 0.21/35 | 0.69/77 -> 0.30/36 | 1.23/93 -> 0.36/36 | 0.52/63 -> 0.20/28 | 0.79/83 -> 0.25/30 | 1.73/150 -> 0.35/34 | 2.19/170 -> 0.53/35 |
| a mix of the kinds | 0.09/28 -> 0.08/28 | 0.29/34 -> 0.14/30 | 0.85/47 -> 0.22/36 | 1.63/67 -> 0.32/41 | 5.23/115 -> 0.43/43 | 1.03/51 -> 0.17/32 | 2.77/64 -> 0.25/30 | 5.83/98 -> 0.32/29 |

There is no row where the cut costs: at 25 statements nothing is cut and the
cells are equal; from 50 the chain is ahead on every shape, by 1.2x to 3x at
50 and by 10x to 150x at 400.  (The uncut columns step DOWN between 150 and
200 where today's inlining cap comes on at 20,000 characters; the chain is
ahead on both sides of the step.)  So T = 2K: a list is cut when it is worth
at least two parts.

The unit.  A statement count serves lists of light statements, which is all
of the table above.  It does not serve a list of FEW HEAVY statements: the
generated constructor of 3.12 as emitted holds its weight in a few
statements that nest many small lists, and (under today's cheap policy)

| `String::Sections::new` as emitted (105,818 characters) | parts | text |
|---|---|---|
| uncut | 0 | 3.01 / 520 |
| K = 25 statements (the cut descends into the nested lists) | 8 | 1.71 / 236 |
| K = 10 | 11 | 1.20 / 260 |
| K = 5 | 112 | 0.78 / 42 |

A weight in list elements of the emitted form was tried in the stand-in
(`WEIGHT=conses`) and is NOT recommended on its numbers: it under-weighs
light statements badly (600 `for` lines became 6 parts at "500", 8.9 s
where K = 25 statements takes 1.3 s), so its K values do not transfer.  The
recommendation of 6.4 is the unit the emitter already uses for its
promotion trigger -- source characters, measured before lowering -- with a
statement count as the floor; it was derived from these tables, not run
(section 10).

```
./ksweep.sh > ../logs/v3-ksweep.log ; ./cross.sh > ../logs/v3-cross.log ; perl ../crossread.pl ../logs/v3-cross.log
```

### 5.6 The inlining cap inside a part

Today a form over 20,000 characters is compiled with the arithmetic
`notinline` (`_cap_inlining_if_huge`).  A part's function has a null environment, so
the cap reaches it only if the macro repeats it (H10).  The nest of 350
declarations, chain K = 25, same image: parts WITH the cap 2.2 to 2.5 s,
parts WITHOUT 3.6 to 4.3 s.  So the cap is still worth 1.7x compile time
when the parts are small, and it is orthogonal to the cut; its run cost is
a quiet-box question (C4 of section 7).

```
XLOAD=capwrap.lisp ./run1.sh CUT-TEXT text    # v3/capwrap.lisp; CUT-TEXT = pl2cl's output for 1,000 declarations, cut
```

### 5.7 SBCL 2.5.2, the floor

The texts cut on the host, compiled and run by SBCL 2.5.2 in the install
matrix's container (Ubuntu 22.04, a PCL core built there from the worktree;
two CPUs -- the times prove nothing beyond "the same picture"):

| cell | uncut: text, build | chain: text, build |
|---|---|---|
| 300 regex literals | 5.44 / 356, 5.01 / 399 | 0.69 / 47, 0.85 / 62 |
| 300 statement-modifier `for` | 7.19 / 162, 8.21 / 322 | 0.94 / 44, 0.95 / 51 |
| 50 labelled loops | 0.45 / 138, 0.50 / 262 | 0.14 / 27, 0.15 / 47 |
| 2,000 statements in a sub | 6.27 / 360, 6.46 / 494 | 1.03 / 42, 1.05 / 40 |
| 400 statements in a loop | 3.43 / 157, 3.06 / 173 | 0.37 / 33, 0.39 / 52 |
| 300 declarations (s1) | 2.11 / 147, 2.36 / 226 | 0.53 / 32, 0.77 / 35 |
| 300 declarations with a regex (s2) | 0.99 / 87, 1.24 / 88 | 0.29 / 28, 0.38 / 30 |
| `fm600` | not run | 1.35 / 39, 1.53 / 44 |
| the raw counter, 478 assignments | not run | 0.16 / 28, 0.14 / 33 |
| 1,000 declarations as one nest (s1) | not run | 1.85 / 45, 2.30 / 60 |
| 1,000 declarations as one nest (s2) | not run | 1.28 / 33, 1.38 / 44 |

and the 26 hazard programs cut at K = 2: 24 identical to perl, the other two
the listed differences of the uncut emission.  The checker's four accessors
(`sb-c::lexenv-vars`, `-funs`, `-blocks`, `-tags`) and the `load-time-value`
path are the same in both versions.

```
./sbcl252.sh > ../logs/v3-sbcl252.log        # DRY=1 runs the inner script on the host SBCL
```

### 5.8 Who meets it: the populations

**From source** (`scan-weights.pl`: every statement list of a program --
file level, each sub body, each loop and block body -- with its statement
count):

| population | files | with a function of 50+ statements | the file-level function: 50+ / 100+ / 300+ / 1,000+ | the largest named sub: 50+ / 100+ / 300+ / 1,000+ | the largest anonymous sub: 50+ / 100+ / 300+ | one list with 40+ / 100+ declarations | the largest: file level, sub |
|---|---|---|---|---|---|---|---|
| `perl-tests/` (the sweep) | 111 | 58 (52.3 %) | 56 / 37 / 18 / 1 | 3 / 2 / 1 / 0 | 0 / 0 / 0 | 0 / 0 | 1236, 679 |
| PCL's `lib/` | 58 | 5 (8.6 %) | 1 / 0 / 0 / 0 | 4 / 2 / 0 / 0 | 0 / 0 / 0 | 0 / 0 | 88, 122 |
| perl's own `t/` | 591 | 177 (29.9 %) | 164 / 108 / 40 / 2 | 18 / 8 / 4 / 2 | 1 / 0 / 0 | 2 / 0 | 2082, 1482 |
| perl's library | 1393 | 131 (9.4 %) | 19 / 4 / 2 / 0 | 119 / 38 / 1 / 0 | 3 / 0 / 0 | 0 / 0 | 621, 502 |
| the everyday battery | 122 | 2 (1.6 %) | 2 / 0 / 0 / 0 | 0 / 0 / 0 / 0 | 0 / 0 / 0 | 0 / 0 | 88, 12 |
| Rosetta (held out) | 642 | 2 (0.3 %) | 1 / 1 / 0 / 0 | 1 / 0 / 0 / 0 | 0 / 0 / 0 | 0 / 0 | 184, 85 |
| PWC-A | 472 | 0 (0.0 %) | 0 / 0 / 0 / 0 | 0 / 0 / 0 / 0 | 0 / 0 / 0 | 0 / 0 | 49, 40 |
| PWC-IN | 241 | 2 (0.8 %) | 1 / 0 / 0 / 0 | 1 / 0 / 0 / 0 | 0 / 0 / 0 | 0 / 0 | 56, 66 |
| CPAN-R (distributions with their tests) | 1425 | 152 (10.7 %) | 107 / 33 / 5 / 2 | 51 / 11 / 1 / 0 | 4 / 0 / 0 | 2 / 0 | 1248, 842 |
| CPAN-R2 (the fresh draw) | 1289 | 187 (14.5 %) | 131 / 37 / 8 / 2 | 61 / 17 / 3 / 0 | 1 / 0 / 0 | 1 / 0 | 1403, 842 |
| CPAN-D, the distributions | 1321 | 83 (6.3 %) | 55 / 7 / 0 / 0 | 27 / 6 / 2 / 0 | 1 / 0 / 0 | 1 / 0 | 164, 473 |
| CPAN-D, their pure-Perl closure | 6097 | 682 (11.2 %) | 521 / 205 / 30 / 1 | 145 / 27 / 3 / 0 | 46 / 8 / 0 | 2 / 0 | 1077, 704 |

("Statements" are counted at any depth inside the function, named subs
apart; the file-level function is what follows the first file-level `my`.
T of 6.4 is 50 such statements.  The CPAN-X closures -- 83,618 files with
the XS distributions' own -- were not scanned from source; their emitted
text is in the next table.)  Reading:

- **Ordinary programs do not meet it.**  4 of the 1,355 programs of
  Rosetta, PWC-A and PWC-IN and 2 of the 122 of the everyday battery hold a
  function of 50 statements (the largest 184): the text of all the others
  does not change with batch B.
- **Test files are the population at file level.**  Half of the sweep's own
  files (56 of 111; 18 over 300 statements, `pack.t` 1,236), 30 % of perl's
  `t/`, 6 to 15 % of the CPAN samples' files.  These are the files that pay
  the review's "1 to 1.4 s and 100 to 230 MB, twice per first run", and the
  ones the size gates refuse (`Template-Alloy`'s `t/05_tt_base.t`, 1,403
  statements, is the largest of the fresh draw).
- **Sub bodies are the population in libraries**: 119 files of perl's
  library hold a named sub of 50 statements or more (38 of 100 or more),
  27 of the CPAN-D closure a sub over 100 (`Perl::Tidy::Formatter` 704).
  No device of today reaches into a sub body below 64,000 characters.
- **Many variables alive in one list are rare**: a statement list with 40
  declarations of its own occurs in 8 files of 13,762, one with 100 in
  none.  The chain's own superlinear term (5.2) has no population in the
  samples; the promotion in front of it is a floor, not a daily device.
- **Anonymous subs**: 46 files of the CPAN-D closure hold one of 50
  statements or more (a test file's `subtest` body): the same list, the
  same cut.

```
./scan.sh        # ../scan-weights.pl; then: perl scanread.pl logs/weights.tsv
```

**From emitted text** (`scan-emitted.pl`: every top-level form of the texts
in the confined samples' caches, by its size in characters with white space
collapsed; "unique" counts a form once however many programs emitted it):

| population | texts | forms | forms over 10,000 / 30,000 / 100,000 | what they are (unique forms) |
|---|---|---|---|---|
| CPAN-D, string evals | 5,561 | 96,794 | 48 / 16 / 8 (unique 22 / 8 / 4) | EVERY one is a generated constructor (`p-sub ...::new`) and EVERY one holds the duplicating comma of 3.12; the largest is 241,704 characters (2.14 MB as printed) |
| CPAN-D, modules | 6,742 | 567,829 | 1,348 / 151 / 20 | subs 174 / 2 / 0; file-level nests 25 / 0 / 0 (bounded at 20,000 source characters by the promotion); data assignments 22 / 17 / 8; tables and other single forms 309 / 33 / 4 |
| CPAN-D, scripts (test files) | 1,434 | | | subs 4 / 4 / 0; file-level nests 29 / 0 / 0; data 9 / 3 / 0 |
| CPAN-X, string evals | 912 | | 5 / 1 / 0 | one generated constructor (36,353, duplicating comma), four anonymous subs |
| CPAN-X, modules | 1,118 | | | subs 52 / 8 / 0; nests 10 / 0 / 0; data 12 / 8 / 0; other 193 / 35 / 5 |
| CPAN-X, scripts | 225 | | | nests 9 / 0 / 0 |

Reading: (1) the generated-code population over 10,000 characters is ONE
kind -- the constructor a Moo-style generator writes -- and all of it
carries the duplicated operands; 280 eval texts of the sample hold the
duplicating comma at all.  (2) Sub bodies over 10,000 characters are
ordinary in modules (174 unique in CPAN-D) and reach 30,000 rarely: the cut
inside a sub body has a population, mostly below the cliff today.  (3) The
largest single forms of all are DATA (a hash or list literal of 100,000 to
300,000 characters): one statement, which no cut between statements
divides; they compile today because a literal is cheap per element, and
they are outside this study.

**The generated constructors through the eval door** (the six largest of
the CPAN-D sample -- nine with the second copies other programs left --
each form `eval`ed as the eval door does; text cpu s / live MB;
`logs/v3-policy2.log`; "0 of N forms failed at run time" in every running
cell):

| the generated sub | characters -> one copy | as emitted (the first three under today's cheap policy) | as emitted, default policy | one copy, default policy | chain K = 25 alone, default policy | one copy + chain |
|---|---|---|---|---|---|---|
| `Test::Auto::Parser::new` | 241,704 -> 49,687 | HEAP | HEAP | 2.95 / 289 | HEAP | 2.72 / 267 (2 parts) |
| `Software::Policy::CodeOfConduct::new` | 129,398 -> 31,434 | HEAP | HEAP | 1.56 / 161 | 10.31 / 749 (7) | 1.27 / 149 (1) |
| `String::Sections::new` | 105,818 -> 25,626 | 4.46 / 520 | HEAP | 1.11 / 139 | 7.06 / 580 (8) | 1.05 / 106 (1) |
| `String::Sections::Result::new` | 60,382 -> 15,530 | 4.50 / 388 (no policy: under 64,000) | 4.75 / 387 | 0.41 / 40 | 3.27 / 199 (2) | 0.39 / 32 (0) |
| `Crypt::XkcdPassword::new` | 31,933 -> 11,807 | 1.23 / 151 | 1.32 / 152 | 0.29 / 30 | 0.97 / 75 (1) | 0.27 / 30 (0) |
| `Test::Auto::new` | 28,586 -> 9,668 | 1.20 / 135 | 1.15 / 133 | 0.23 / 29 | 0.88 / 79 (1) | 0.20 / 29 (0) |

(`logs/v3-evalcells.log` has the same subs with every variant under the
cheap policy: one copy 0.13 to 0.77 s / 29 to 162 MB.)  And a generator of
this study's own (`moo-file-gen.pl`: the constructor Moo writes for a
class of N typed attributes, as a file; text door, then the build):

| attributes | Lisp characters -> one copy | as emitted (cheap policy) | one copy, default policy | chain K = 25 alone, default policy | one copy + chain, default policy |
|---|---|---|---|---|---|
| the sample's own (`String::Sections`, 8) | 132,999 -> 41,882 | 6.24 / 488, then the build FAILS at rss 1,038 | 1.18 / 122, 1.25 / 128 | HEAP | 1.08 / 122, 1.28 / 128 (not cut) |
| 14 | 114,342 -> 39,435 | HEAP | 1.47 / 211, 1.40 / 221 | 2.84 / 73, 3.64 / 277 | 0.60 / 57, 0.55 / 90 |
| 20 | 161,958 -> 54,909 | HEAP | 3.25 / 314, 2.74 / 588 (rss 958) | 3.32 / 119, 4.51 / 362 | 0.75 / 61, 0.89 / 96 |
| 40 | 320,678 -> 106,489 | HEAP | HEAP | 6.85 / 128, 9.52 / 611 (rss 808) | 1.47 / 77, 1.68 / 165 |

**The cheap policy's own case** (`sha.sh`; `logs/v3-sha.log`): the sub the
policy was built for, `Digest::SHA::PurePerl`'s generated and fully unrolled
`_sha1` (a string eval; 115,663 characters, no duplicated comma), through
the eval door:

| `_sha1` | uncut | chain K = 25 (8 parts) | chain K = 10 (21 parts) |
|---|---|---|---|
| the cheap policy (today) | 0.78 / 59 | 0.40 / 37 | 0.44 / 34 |
| the default policy | HEAP | 8.17 / 147 | 4.83 / 94 |

The chain makes the default policy POSSIBLE for it, at ten times the compile
time of the cheap one -- and a string eval is compiled at every run.  The
policy is therefore a choice between compile time and run time that the
chain opens, not a device the chain replaces (section 8, C3).

So, to the two questions the reviewing session asked.  **Does the cut apply
inside a sub body as at file level?**  Yes, mechanically the same -- a
sub's body is a statement list, a generated sub's too (2,000 statements in
a sub: 5.99 s / 356 MB -> 0.99 s / 39 MB; the constructors above: up to 8
parts, every form correct through the eval door).  But on the generated
population of the sample it is the WEAKER lever, and by itself it fails
there: the weight is in a few heavy statements.  **Is the fourfold check a
duplicating lowering?**  Yes: 3.12 names it.  It is the stronger lever on
every real constructor of the sample and the one that lets them compile; it
is not enough alone as a class grows (20 attributes at the edge, 40 dead),
so both are in the staging, the one-copy form first.

```
./dup.sh > ../logs/v3-dup.log ; ./evalcells.sh 9 > ../logs/v3-evalcells.log     # the texts
./policy2.sh > ../logs/v3-policy2.log ; ./sha.sh > ../logs/v3-sha.log
perl ../scan-emitted.pl ../logs/emitted.tsv cpand-evals=~/.pcl-cache/confined-cpand/evals cpand-modules=... cpanx-evals=...   # LABEL=DIR per cache directory
```

### 5.9 SBCL's knobs, local functions, the interpreter

The options of 3.3, 3.4, 3.10 and 3.11 on the same texts, text door, cpu s /
live MB:

| cell | uncut | reoptimize limits 1 | the cheap policy, proclaimed | cut, parts as local functions | chain | interpreted |
|---|---|---|---|---|---|---|
| 300 regex literals | 5.01 / 326 | 4.65 / 326 | 0.72 / 44 | 4.51 / 223 | 0.70 / 49 | under 0.1 s |
| 300 statement-modifier `for` | 6.60 / 183 | 6.81 / 184 | 6.72 / 190 | 6.60 / 182 | 0.78 / 52 | under 0.1 s |
| 400 statements in a loop | 2.82 / 157 | 3.34 / 157 | 0.57 / 71 | 2.58 / 161 | 0.39 / 34 | under 0.1 s |
| 2,000 statements in a sub | 5.89 / 356 | 6.03 / 354 | 4.07 / 210 | 6.42 / 427 | 0.96 / 39 | under 0.1 s |
| 100 labelled loops | 2.82 / 490 | 2.86 / 542 | 1.57 / 338 | 4.80 / 388 | 0.28 / 38 | under 0.1 s |
| 200 gotos | 1.01 / 181 | 0.91 / 181 | 0.91 / 182 | 0.31 / 78 | 0.15 / 30 | under 0.1 s |
| 300 declarations (s1) | 2.31 / 150 | 2.29 / 150 | 1.28 / 97 | 2.08 / 143 | 0.81 / 34 | under 0.1 s |
| the raw counter, 478 assignments | none in 120 s | 0.79 / 86 | 0.26 / 29 | 1.40 / 39 | 0.17 / 27 | under 0.1 s |
| `fm600` | none in 120 s | none in 120 s | none in 120 s | none in 120 s | 1.33 / 39 | under 0.1 s |

"reoptimize limits 1" = `sb-c::*reoptimize-limit*` and
`sb-c::*max-optimize-iterations*` both 1; "the cheap policy" = `(proclaim
'(optimize (speed 0) (debug 0) (safety 1) (compilation-speed 3)))`; "parts
as local functions" = the cut text with `p-chain` expanding to `flet`.  A
seventh variant, `sb-c::*constraint-propagate*` nil, fails with an internal
compiler error on every cell but the counter (1.49 / 38) and is left out of
the table.  The interpreter's column is the compile it does not do; its run
cost is in 3.10.

```
./knobs.sh > ../logs/v3-knobs.log
```

## 6. The recommendation

### 6.1 The form (draft text for `docs/ir-spec.md`; the owner's to accept)

> **`p-chain` -- a statement list in parts.**
>
> ```
> (p-chain (FORM...)             ; part 0
>   ((ENTRY...) FORM...)         ; part 1
>   ...
>   ((ENTRY...) FORM...))        ; part n
> (p-chain-next NAME...)         ; the SITE: the last form of part k < n
> ENTRY ::= NAME | (NAME :val)
> ```
>
> **Meaning.**  The forms of part 0, evaluated in order as by `progn`, where
> the site of part k stands for the forms of part k+1 evaluated in order as
> by `progn` at that place -- in the site's lexical and dynamic environment,
> its value the value of the last of them.  The entry lists and the names at
> a site add nothing to the meaning: `(p-chain (A (p-let ((x 1)) B
> (p-chain-next x))) (((x :val)) C D))` means `(progn A (p-let ((x 1)) B
> (progn C D)))`.  A backend may implement the form as exactly this splice.
>
> **The promise** (the emitter's, to a backend that compiles each part as a
> function of its entries):
>
> 1. *One site, last.*  Every part but the last holds exactly one
>    `p-chain-next` form: the last form of the part's statement list, inside
>    only the forms that nest the rest of a list (`p-let`, `p-raw-params`, a
>    `local`'s form, `p-scope-close`, `locally`).  The last part holds none.
>    The names at the site of part k are the entry names of part k+1, in
>    order.
> 2. *Names.*  Every lexical variable in scope at the site of part k that the
>    forms of parts k+1 .. n NAME is an entry of part k+1; every entry of
>    part k+1 is a lexical variable in scope at that site.
> 3. *Values and objects.*  An entry `NAME` is a variable that holds an
>    object (a box, an array, a hash, a code value): the part works on the
>    same object.  An entry `(NAME :val)` is a variable held by value (a raw
>    scalar slot, a raw loop variable): the part gets the value it has at the
>    site, and
>    a. a `:val` variable bound OUTSIDE the `p-chain` form is assigned by no
>       part after part 0;
>    b. a `:val` variable bound in part j may be assigned in part j and in
>       any later part (each passes its current value on; nothing reads the
>       earlier copy after the site, rule 1);
>    c. a `:val` entry is never a variable that a closure captured and that
>       is assigned after the capture;
>    d. no part assigns the slot of an object entry (its content, freely).
> 4. *Exits.*  A form of part k >= 1 leaves the part lexically only by an
>    unlabelled `(p-next)`, `(p-last)` or `(p-redo)` whose loop encloses the
>    whole `p-chain` form.  It names no label, no block and no local function
>    or local macro of the code around the chain.  (Every other exit of the
>    IR -- `p-return`, a labelled loop exit, `die` -- is a throw and is free.)
> 5. *One value.*  The value of a part is used as one value.

`p-chain-next` outside a part of a `p-chain` is an error.  Two names join the
kernel of ir-spec 11b (`tools/ir-host-leak.pl` `%KERNEL`, 100 names today).

**Why this shape and not `p-chunk`.**  The brief's proposed form, `(p-chunk
(VARS) STMT...)` = `(progn STMT...)` plus a promise, is the two-part case:
`(p-chunk (V) S...)` is `(p-chain ((p-chain-next V)) ((V) S...))`.  It is not
enough by itself for the ordinary script, because a script that declares as
it goes needs the REST of the list in the chunk, and then the chunks nest:
section 2.4 and section 5.2 show the nest costs memory per level and ends at
a few hundred levels.  `p-chain` writes the same parts as siblings.  One form
is recommended, not two: every cell that a closed `p-chunk` cured, the chain
cured at the same price (section 5.1, the `flat` column).

**Why no `:out`.**  The prototype also has the other direction: a part that
ASSIGNS a `:val` variable of the function around the chain and returns it
(`:out (W...)`, multiple values back through every site).  It works where
nothing can leave the part by a throw, and is a silent lost write where
something can: `hz/h43-dynexit.pl` and `hz/h28-lostwrite.pl` (section 4, H5).
The licence it needs -- no landing pad between the variable's declaration and
the chain -- must count every kind of pad, and this study's own emitter
missed one (a loop that a called sub may `next` out of) until a hazard
program showed it.  Rule 3a replaces it: such a variable is a BOX (the
emitter's verdict, 6.3), or the list is not cut there.  A box costs little
exactly here, because the variable is assigned inside a list heavy enough to
be cut (section 5.4, `bodyout` / `bodybox`).  `:out` stays possible as a later
optimization with H5 as its test; it is not in the recommended form.

### 6.2 What SBCL makes of it

The seven-line script of section 1, cut every two statements for the
picture (`K=2`; the real K is 6.4):

```lisp
(p-chain ((p-let ((@list :array (make-array 0 :adjustable t :fill-pointer 0)))
            (p-array-= @list (vector 3 4 5))
            (p-line 2)
            (p-chain-next @list)))
  ((@list)
   (p-let (($total :scalar 0))
     (p-line 3)
     (p-foreach ($_ @list) (p-line 3) (p-incf-raw $total $_))
     (p-line 4)
     (p-chain-next $total @list)))
  ((($total :val) @list)
   (p-let (($name :scalar (p-. "sum of " @list)))
     (p-line 5)
     (p-print (p-string-concat $name ": " $total (p-esc "\\n")))
     (p-line 6)
     (p-chain-next $total @list)))
  ((($total :val) @list)
   (p-let (($avg :scalar (p-/ $total @list)))
     (p-line 7)
     (p-print (p-string-concat "average: " $avg (p-esc "\\n"))))))
```

and its expansion (`v3/ex/expand.lisp` prints it; shortened):

```lisp
(let ((#:parts
       (load-time-value
        (vector
         (load-time-value
          (lambda (#:parts @list)
            (macrolet ((p-chain-next (&rest args &environment e) ...site of part 1...))
              (p-let (($total :scalar 0)) ... (p-chain-next $total @list))))
          t)
         (load-time-value (lambda (#:parts $total @list) ...) t)
         (load-time-value (lambda (#:parts $total @list) ...) t))
        t)))
  (macrolet ((p-chain-next (&rest args &environment e) ...site of part 0...))
    (p-let ((@list :array ...))
      (p-array-= @list (vector 3 4 5))
      (p-line 2)
      (p-chain-next @list))))
;; a site expands to
;;   (funcall (the function (svref #:parts K)) #:parts NAME...)
```

- **Each part is a `lambda` in its own `load-time-value`**: its own
  component, compiled to the end and its IR dropped before the next one
  starts (section 2.3).  The parts are SIBLINGS in one vector, so nothing of
  part k is alive while part k+1 compiles, and the compiler's depth does not
  grow with the number of parts.
- **A part reaches the next through the vector**, which every part receives
  as its first argument (a part's environment is null: it can close over
  nothing).  A call is one `svref` and a full call.
- **The policy and the `notinline` declarations in force at the chain** are
  read from SBCL's lexical environment and repeated in every part, so the
  emitter's inlining cap (`_cap_inlining_if_huge`) written around a chain
  reaches the parts as it reaches the whole form today (section 5.6 prices
  the cap: it is a separate decision).
- **Forwarded exits.**  A part whose text holds a free unlabelled `next` /
  `last` / `redo` is wrapped in a `block nil` and a `tagbody` with the tags
  `:next` and `:redo`; an exit taken inside the part lands there and the part
  returns WHICH as a second value; the site, which stands inside the real
  loop, then performs it (`(go :next)`, `(go :redo)`, `(return v)`).  A part
  with no such exit, and no later part with one, is a plain call.  This is
  the exit-state integer of Nashorn's splitter and of LLVM's CodeExtractor
  (section 3.13), three states wide.
- **The second run** loads a fasl in which each part is an ordinary compiled
  function: 0.04 s for 3,000 declarations, 0.3 to 0.5 s for 10,000 (section
  5.2).

**The checker** is part of the macro and runs at every compile, through
every door (the text loader, `compile-file`, a string eval): it costs nothing
measurable (the same cell 5.1 to 5.3 s with it and 5.2 s without; the
1,000-variable cell of 5.2 29.2 s with it, 31.4 s without).

| promise | how it is checked | when it fails |
|---|---|---|
| 1 one site, the names in order | the macro counts and compares | compile-time error |
| 2 names | every symbol of parts k+1 .. n is looked up in the lexical environment at the site of part k (`sb-c::lexenv-vars`); a lexical that is no entry, or an entry that is no lexical, is reported by name | compile-time error naming the variable and the part |
| 3a a `:val` variable of the outer function is not assigned | inside the part the name is a symbol macro whose `setf` expander is an error | compile-time error naming the variable |
| 3d an object entry's slot is not assigned | the same symbol macro, with a `setf` that traps: PCL's generic macros hold a dead `setf` branch for a box (`(p-post++ $c)` expands to `(if box-p (box-op) (setf $c ...))`), so a compile-time error would refuse correct text | a run-time die at the assignment |
| 4 exits | the part's environment is null: any other `go`, `return-from`, local function or macro does not resolve | SBCL's own compile-time error |
| 3c captured and assigned | NOT by the macro (it cannot see a closure made elsewhere): the emitter's rule, guarded by `hz/h12-closures.pl` as a gate row | a silent wrong if broken (section 4, H3) |
| 5 one value | NOT by default; the prototype counts violations under a switch (`CHUNKMV=1`): 0 over the hazard programs | -- |

**One resolver for what a name is.**  The checks of 3a and 3d work by making
an entry that belongs to the function around the chain a SYMBOL MACRO inside
the part (its reads are the parameter, its `setf` is the error or the trap).
PCL's package globals are symbol macros too, and one place of the runtime
asks the macroexpansion environment which of the two a name is: the foreach
macros, through `%p-cell-loop-var-p`, to choose between binding a lexical
loop variable and localizing a cell.  Unshared, that question gets the wrong
answer inside a part and the loop writes the lexical's dead global cell --
silently (section 4, H20; found by the corpus, `closure.t`).  So the form
comes with ONE function that answers "a lexical or a cell" for a name in an
environment, used by the loop macros and by the chain's checker alike (the
prototype's `%p-chunk-lexical-p` and the runtime's predicate were two
readers of one fact).  A census of the runtime found no second place
(`&environment` occurs in four macros, all foreach); a new macro that asks
the environment about a name must ask that function, and the hazard
program's gate row is what says so.  (The other way out -- entries as plain
parameters, no symbol macro -- removes the hazard by construction and the
checks of 3a and 3d with it: H2 would be a silent wrong again.  A third way,
plain parameters with the assignment check done by a code walk of the part
(`sb-walker`), was not tried: it expands every part twice.)  In the corpus
ONE file of 111 holds such a loop (5.3).  The same predicate gives a wrong
answer of its own in today's emission, for a file-level `my` that was
promoted to a cell (#7051, filed: a sub called from the loop body sees the
loop's element); the one resolver is the place to put that right too.

Promise 2 is the one that matters most and the one that is fully checked:
every lexical name of PCL also has a global cell, so an unlisted lexical
inside a part would otherwise silently read that cell, which is undef.  The
proof on disk (`v3/demo-p1.sh h42-promise 3 '$NAME'`): with the checker, a
compile-time error naming `$name`; without it, exit 0 and `sum=6 avg=2 name=
len=` where perl prints `name=ada lovelace len=12`.

### 6.3 Where the emitter cuts

**The unit is the statement list**, every one the same way (rule 11): the
file level, a sub body, an anonymous sub body, a loop body, a bare block, an
arm of an `if`.  The emitter already walks each list one statement at a time
with the rest nested behind it (`Pl/Parser2.pm` `_lower_block` ->
`_lower_block_1`; every path of it lowers the rest by calling `_lower_block`
again: that call is the one place all paths pass).

**The rule** (what `v3/cut.lisp` does on the emitted text):

1. A statement has a WEIGHT (6.4).  A FUNCTION -- a file's run forms, a named
   sub, an anonymous sub -- whose statements weigh less than T in all is
   emitted as today.  Nothing below changes a small program's text.
2. In a heavy function, walk each list adding up the weight of the
   statements passed since the list's start or its last cut.  A statement
   that holds a list of its own (a loop, a block) is cut inside FIRST by the
   same rule, and then counts with what is left in its part 0.
3. When the sum reaches K and the rest of the list is allowed to be a part
   (below), the rest becomes the next part: `(p-chain-next ENTRIES)` is
   written where it stood, and the rest is lowered the same way, its sum
   starting at zero.  A `my`, a `local`, a licensed `open` do not end
   anything: their form simply holds the site, and the variable is an entry.
4. The entries of a part: the lexicals in scope at the site that the rest
   names, by name; `(NAME :val)` for a raw slot or a raw loop variable.

**The rest is NOT allowed to be a part** -- the list goes on in the current
function until a later statement boundary allows it -- when:

- it assigns a `:val` variable bound outside this list (promise 3a) -- the
  variable should have been a box (below);
- a `:val` variable that a closure captured and that is assigned after the
  capture is among its entries (promise 3c) -- the same;
- the boundary is not one: inside a goto region (the `tagbody` of a list
  that holds labels is ONE statement, `hz/h01-goto.pl`), or between a loop's
  body and its `:continue` form (an option of the loop, not a statement:
  loopctl.t, section 4 H7).

**The variable verdicts.**  Two existing verdicts get one more input each,
so that the two refusals above are rare.  Both are needed only in a list
that is itself heavy enough to be cut, and that is known BEFORE lowering
from the source (the existing triggers already weigh statements by source
characters, `_oversized_top_decls`):

- a raw slot that is assigned inside a nested list heavier than K, other
  than the list that declares it, is a box;
- a raw slot that a closure captures and that is assigned after its
  declaration, declared in a list heavier than T, is a box.

Until those verdicts exist the refusals keep every program CORRECT; what
they cost is that the list in question stays in one function, as today.
The verdict and the cut must read the SAME weight function (the standing
rule: a detector and its rewriter share one resolver): where they disagree
a variable is left raw and the cut then refuses, or is boxed and no cut
follows -- both correct, one uncut, one slower.

**A closed run** -- statements that declare nothing a later statement
names -- can also be cut as a chain of its own with one part, `(p-chain
((p-chain-next A B)) ((A B) S...))`: the same form, passed only what it
names.  The recommended emitter does not make these (every by-value
variable is "outside" for such a part, so rule 3a bites on each one that
it assigns); section 5.2 has the one shape where they would help.

**Generated code** takes the same road: a string eval's text is lowered by
the same block lowering, so a generated sub's body is cut by the same rule
(5.8 ran the sample's nine largest through the eval door).

### 6.4 The weight, K and T

**The weight of a statement** is its size, taken from the SOURCE before
lowering (the emitter's promotion trigger already weighs statements this
way, `_oversized_top_decls`: `length` of the statement's text), with a
statement count beside it: a part is full when it holds **K = 25
statements or 600 source characters, whichever comes first**.  The count is
what section 5.5 measured (the knee is at 25; 10 would compile as fast and
call 2.5 times as often); the size bound is what makes a list of few heavy
statements -- a generated sub -- cut at all, and it is DERIVED from the
tables of 5.5, not run: the weight must be known before lowering because
the two verdicts of 6.3 are taken there.

**T = 2K**: a function is touched when its statements would fill two parts.
Section 5.5's crossover table has no cell where the cut loses from 50
statements up, and a function under T keeps today's text byte for byte --
which is 120 of the 122 programs of the everyday battery and 1,351 of the
1,355 of the three program samples (5.8).  (The stand-in's effective T was
1.5 K: it cuts where K statements lie behind and K/2 ahead.)

**What K and T are not.**  They are not a promise of the IR (a backend may
ask for other values) and not a correctness matter: the hazard programs pass
at K = 2 and the corpus at K = 5 (5.3).  Batch B's own K sweep on the real
emitter (bar 5 of section 7) sets the shipped values; the numbers here are
its starting point.

**What the cut leaves to the device in front of it.**  At file level
today's promotion stays (section 8): it bounds how many variables are alive
across the cuts, which is the one thing the chain is superlinear in (5.2:
N variables alive across N/K cuts are N^2/K entries).  Inside a sub body
there is no such device, and a sub with a thousand locals all alive to its
end would meet that term; no program of the samples is near it.

### 6.5 The switch

A named entry of `Pl/Passes.pm`: **`split-forms`**.  `PCL_OPT=-split-forms`
is the A/B switch (the emission of today).  It belongs in `%NOT_OFF_BY_NONE`
beside `line-track`: `PCL_OPT=none` must RUN every program identically, and
a program that only runs because its lists are cut must run under `none`
too.  The test knob that sets K and T (6.4; the proof of section 7 runs the
sweep at K = 2) is spelled inside `PCL_OPT` or added to the runtime's list
of emission switches that key the module cache (`cl/pcl-runtime.lisp`, the
list holding `"PCL_OPT"`): an emission knob outside that list would mix two
emissions in one warm cache.

## 7. Staging

Four batches, in this order; each can stop after itself and leave main
better than it found it.  Batch B waits for s553c (#6720 rewrites the same
recursion in `Pl/Parser2.pm` that B's cut lives in).

### Batch 0 -- the comma that is written twice (3.12)

One member, small, independent of everything below, and FIRST because it
alone makes the sample's generated constructors compile (5.8) and because
the cut's weights should be set on text that no longer holds 2^depth copies.

| member | what | its proof |
|---|---|---|
| 0.1 | a runtime form that evaluates the operands of a comma expression ONCE and builds the list only when `*wantarray*` asks for one (`v3/commamac.lisp` is the six-line prototype); `Pl/ExprToCL.pm` emits it at the two sites that today write `(if (eq *wantarray* t) LIST-OF-FORMS (progn FORMS))` -- for the all-scalar `vector` variant too; ir-spec section 4 gets the form.  The everyday two-operand tail may keep today's shape if a bench says the `let` costs (s552h's note on #6760 asks the same) | a mechanism row: three nested `do { A, B }` tails emit the innermost operand once, not eight times; the context rows of `Pl/t` that pin #3402 #5125 #5460 unchanged; `String-Sections` `t/01_parse_lines.t` one-file through the CPAN-D runner; a timed row on a generated constructor of 14 typed attributes, bound relative to perl |

Bars: the gate, the sweep, corpus-diff (a diff in every file with such a
tail: 229 module texts and 280 eval texts of the CPAN-D sample hold the
form), `emission-ab`, ir-conform, EVERYDAY; generation bump and the three
artifacts.  The CPAN-D rows keyed on #6642 close with it; #6642 itself
(15 to 20 attributes) compiles but stays near the edge at 20 (rss 958 MB in
the build) and closes with batch B.

### Batch A -- the form, with no emission change

| member | what | its proof |
|---|---|---|
| A1 | `p-chain` and `p-chain-next` in `cl/pcl-runtime.lisp` (exported): the splice meaning as the fallback expansion, the SBCL expansion of 6.2, the forwarded exits, the checker of 6.2, and the ONE resolver of "a lexical or a cell" that the foreach macros and the checker share (6.2, H20).  `v4/chunkmac.lisp` is the working text (430 lines with its prototype switches, the `p-chunk` twin and the `:out` path, none of which ship; no function over 80 lines once they are gone) | the hazard programs' cut texts of this study as fixtures (`v4` writes them; 27 programs cut every 2 statements): each prints perl's answer through the text door and through `compile-file` + load |
| A2 | the two broken-promise rows: a fixture with one entry removed (`v3/dropin.lisp` makes it) must FAIL TO COMPILE naming the variable; a fixture that assigns an outer `:val` variable must fail to compile.  And the resolver's row: `h44-foreach-outer`'s cut text prints perl's answer (it prints `seen=5 5 5` with the unshared predicate) | `Pl/t` rows through `run_cl`; they are the checker's inverse guards |
| A3 | the draft of 6.1 into `docs/ir-spec.md`; the two names into the kernel list (`tools/ir-host-leak.pl`, `tools/ir-inventory.pl`) | `tools/ir-host-leak.pl`, `tools/ir-inventory.pl` |
| A4 | three `ir-conform` cases written by hand in the data form (a chain with a forwarded exit; one with a `:val` variable flowing forward and assigned; one inside a sub body) -- `ir-conform` runs the stored IR, so a hand-written `.ir` is a case; the stale check needs one line that lets a case pin its own switch | `tools/ir-conform --jobs 2`: 0 fail / 0 stale |
| A5 | the floor: the fixtures of A1 on SBCL 2.5.2 | `tools/t/sbcl-floor.t` gains the fixture run (section 5.7 ran it by hand) |

Bars: the gate; the full sweep (a `cl/` change; expected: no row moves, the
form is used by nothing); `tools/ir-conform`.  No generation bump (no
emitted text changes).  Risk: none to a program; the batch can be reverted
by deleting two macros.

### Batch B -- the cut

| member | what | its proof |
|---|---|---|
| B1 | the weight and the cut in the block lowering, at the one call every path makes for the rest of a list (6.3); the pass name `split-forms`, the knob for K and T inside the cache key (6.5) | mechanism rows: a 150-statement script's text holds a `p-chain`; the same under `PCL_OPT=-split-forms` does not; a 20-statement script's text is byte-identical to the base |
| B2 | the refusals of 6.3 (the rest assigns an outer `:val` variable; a captured and assigned `:val` variable among the entries; a goto region; `:continue`) | the hazard programs as `Pl/t` rows AT K = 2, T = 0: `h10-raw`, `h12-closures`, `h28-lostwrite`, `h43-dynexit`, `h41-exits`, `h01-goto`, `h33-loops`, `h44-foreach-outer` -- each failed in this study when its rule was off (section 4) |
| B3 | the two verdicts of 6.3 (box instead of refuse) | a 60-statement loop body that adds to an outer counter is cut (mechanism row) and prints perl's answer; `bodyout`'s run time against perl's in a timed row |
| B4 | the instruments | below |
| B5 | (optional, after the bars) the two run-cost levers of 5.4: an entry type for a `:num` variable; a never-assigned variable with a literal initialiser bound again in the part instead of passed | the two literal-bound rows of 5.4 (2.2x, 2.4x) back to the uncut time |

Bars of batch B, in the order of their power:

1. **The whole sweep at K = 2, T = 0** (every list of every test file cut
   every two statements): `TOTAL passing` equal to the default run's, row for
   row.  A broken promise 2, 3a or 4 is a compile-time error there, so it
   shows as a lost file, never as a silent pass.  This study ran its
   stand-in emitter over the 111 corpus files at K = 5 (section 5.3), and
   that run -- not the hazard programs -- found H20.
2. The gate, the default sweep (`TOTAL passing` unchanged), `tools/ir-conform`.
3. `tools/corpus-diff.pl`: a diff ONLY in files that hold a function over T,
   each listed; `emission-ab` over `lib/**/*.pm` the same.
4. `EVERYDAY`, `ROSETTA`, `PWC-A`, `PWC-IN` before -> after: no program moves
   (section 5.8: 6 of their 1,477 programs hold a function over T; the
   emitted text of the others is byte-identical).
5. `tools/scaling-probe.pl` on the review's F1 axes (regex-literals,
   for-modifiers, labels, stmts-assign, stmts-loop, stmts-sub and their
   `-our` twins), phases Ct and Cf: every exponent under 1.3 and no cap hit
   at the review's sizes; the cells of section 5.1 are the expected numbers.
6. Run cost, on a quiet box: `tools/bench-exec.pl` unmoved (its programs
   are under T: their text does not change); and the loops of section 5.4
   as rows of their own (`rc/gen.pl`: a hot loop after 60 statements) --
   nothing over 10 % on the loops through boxes, containers, strings and
   calls, and the raw counting loops within the 1.14x to 1.46x measured
   here, each bound relative to perl.
7. The user-visible face as a timed gate row, bound relative to perl
   (rule 6): the 600-line script of section 1 prints its answer.

Generation bump; the three generated artifacts regenerated as after every
emission change (`cl/pcl-pack.lisp` holds long sub bodies and may change).

### Batch C -- the retirements, one measured member each

Section 8's table: C1 the promotion's trigger re-measured, C2 the split
retry retired and the run-form refusal narrowed, C3 the cheap policy by
door, C4 the inlining cap, C5 the sub-body refusal narrowed.  Each member
changes one device, greps `Pl/t` for the device's message text where it
removes a refusal (the standing rule), and carries its own before -> after
measurement; any member can be left out without touching the others.

## 8. What it retires, and what it leaves

**The five devices of section 1** (batch C; "measured" = in this study,
"owed" = the member's own bar).  The short answer is less than the brief
hoped: the chain retires the REFUSALS and one retry; the three devices
that trade run time for compile time stay as choices, no longer as what
keeps a program alive:

| device | with `p-chain` | measured | recommendation |
|---|---|---|---|
| promotion of file-level `my` (`$RUN_NEST_MAX`, `$NLX_MAX`) | NOT retired: it is the device that bounds how many variables are alive across the cuts | for: the declaring script of 1,000 as ONE nest is fine as a chain (1.60 s / 46 MB; today, with 650 promoted, the uncut nest of 350 costs 3.65 s / 214 MB).  Against: 1,000 variables all alive to the end as one nest cost the chain 29 s / 347 MB, and 3,000 kill it; with the promotion in front 2.4 s / 84 MB and 6.7 s / 36 MB (5.2).  A promoted counter is a global cell: 12x on a raw counting loop (the review's r1) | KEEP in batch B.  C1 re-measures its TRIGGER (20,000 source characters): with the chain behind it, the right trigger is the number of variables alive across a cut, and it can be far higher than today's; owed: `tools/bench-exec.pl` on scripts on both sides of the old trigger |
| the bare-block split retry (#6154) and the refusal of a RUN FORM over 64,000 characters (`ns-form-above-64k`) | a run form that is a statement list is a chain whose parts are small; the gate should then measure the largest PART, not the form | the cells that die uncut and run cut (5.1) are all such forms; the three CPAN-R distributions that needed the retry were not run | retire the retry, narrow the refusal to ONE statement over the limit: C2; owed: those three distributions' files, one-file runs, and a grep of `Pl/t` for both messages |
| the cheap policy on a sub over 64,000 characters | no longer what keeps the sub alive, but a choice between compile time and run time: the policy in force at a chain is carried into its parts | its own case, the generated `_sha1` of `Digest::SHA::PurePerl` (115,663 characters, a string eval): cheap 0.78 s / 59 MB uncut and 0.40 s / 37 MB as a chain; default policy dead uncut and 4.8 to 8.2 s / 94 to 147 MB as a chain (5.8).  A string eval is compiled at every run | KEEP in batch B.  C3 decides by door -- the default policy for a file's text (compiled once into a fasl), the cheap one for a string eval; owed: the run time of the hash under each on a quiet box (the review: 3.3x) |
| the inlining cap over 20,000 characters | orthogonal: it is carried into the parts | parts under the cap compile about 1.7x faster than parts without (2.2 to 2.5 s against 3.6 to 4.3 s, section 5.6) | KEEP in batch B; C4 decides on a quiet-box bench of what the open-coded arithmetic buys |
| the refusal of a sub body over 600,000 characters (`$SUB_BODY_MAX`) | a sub body is a list like any other | a generated constructor of 40 typed attributes (320,678 characters): dead today, dead with one copy of the comma alone, 1.47 s / 77 MB with one copy + chain (build 1.68 s / 165 MB) | C5: narrow it to ONE statement over the limit; owed: a sub over the limit -- the samples hold none (the largest sub form of CPAN-D and CPAN-X is 241,704 characters) |

What stays in every case: the refusal for ONE statement that alone is over
the limit (a single expression is not a statement list; nothing here cuts
it).

**The tasks.**

| task | what this design does to it |
|---|---|
| #6760 (the one function) | closed by batches A + B |
| #6593 (a raw counter assigned N times) | the shape is cured without touching SBCL's limits: 478 assignments 0.15 s / 27 MB (stock: no output in 150 s).  Inside one part at most K assignments meet.  `*reoptimize-limit*` 1 (the review's 5.3-5) is then a free extra, not a need: section 3.11 |
| #6642 (Moo's constructor) | cured at the sample's sizes by batch 0 alone (the one-copy comma, at the default policy: `String::Sections::new` 4.5 s / 520 MB -> 1.1 s / 139 MB; the two constructors that exhaust the heap today 1.6 s / 161 MB and 3.0 s / 289 MB), and where one function still grows (20 attributes: 588 MB in the build; 40: dead) by batch 0 + B together (0.75 s / 61 MB; 1.47 s / 77 MB).  The chain alone does not cure it (5.8) |
| #6720, #6630 (the TRANSPILE is quadratic in the statements of one block / one sub) | NOT touched, and for the declare-as-you-go script they are the larger half today: `pl2cl` on 1,000 declarations takes 16.7 s and 1.13 GB, more than SBCL takes for its text.  s553c holds #6720 |
| #213 (the printed nest is quadratic text) | the symptom goes for a cut list: a part starts at depth zero, so the indentation is bounded by K levels.  Today 96 % of the 1.9 MB emitted for 300 declarations is leading whitespace (92 % of 2.7 MB at 1,000).  The printer's own recursion (#213's other half) is untouched |
| #6725 (the inline storage-making arm) | untouched; a larger form per assignment only raises the weight of a statement |
| #6762 (the fasl build keeps IR until the file ends) | untouched, and visible in section 5.2: the build of 10,000 declarations holds 215 MB where its text load holds 141 MB.  The review's choice 6 (i) applies unchanged |

**The instruments.**

- **The eval cache** needs no new key: where a list is cut depends on the
  text and on the classes of its variables, and both key the cache already.
- **The cache generation** is bumped by batch B (the emission changes for
  every function over T), not by batch A.
- **`tools/ir-conform`**: three cases by hand in batch A; the existing 337
  change only if one holds a function over T.
- **`tools/ir-host-leak.pl` / `tools/ir-inventory.pl`**: two kernel names.
  The SBCL expansion (`load-time-value`, `macrolet`, the lexical-environment
  reads) lives inside the runtime macro, where host vocabulary belongs; the
  emitted IR holds only the two names.
- **`tools/corpus-diff.pl`**: a diff in every file with a function over T,
  and only there; section 5.8 counts them.
- **`PCL_OPT=none`**: 23 of 25 hazard programs emitted under `none` and cut
  every two statements print perl's answer (the other two are the stock
  emission's own listed differences), `v3/hz-none.sh`.
- **The JS target** (`docs/js-target-plan.md`): the meaning is a splice, so
  a first backend prints the parts inline and is done.  V8 never optimizes a
  function whose bytecode is over 60 KB, so a JS backend meets the same
  cliff in its own host; the entry lists are then exactly the parameter
  lists it needs, already checked.
- **The detector (#2610) and the drop census**: a dropped statement is a
  form in a list like any other and travels with its part; the detector's
  end mark is a top-level form outside every list.  Not run separately.

## 9. What the owner decides

Each with this study's recommendation and what the recommendation costs.

| # | decision | recommendation | what it costs |
|---|---|---|---|
| 1 | Is the cut made at all, and by which form: `p-chain` in place, the review's lifted chunks, or the devices of today | `p-chain` (6.1) | two kernel names; one shared resolver of "a lexical or a cell" in the runtime (H20); a runtime macro with its checker (the prototype is 430 lines with its switches and the rejected variants); a checker that reads four unexported SBCL accessors (`sb-c::lexenv-vars`, `-funs`, `-tags`, `-blocks`: the same in 2.5.2 and 2.6.0; a canary row, and without them the form still works -- it only loses the check) |
| 2 | A variable assigned across a cut "backwards" (in a part, declared outside the chain): returned (`:out`), or a box | a box; no `:out` in the form | a box where a raw slot was, for a variable assigned inside a list heavy enough to be cut: 2.2x to 2.4x on the worst case (a hot loop body of 60 statements that each assign the outer counter: 0.05 s -> 0.12 s), nothing elsewhere; `:out` would cost 1.2x there and carries H5.  And two verdict inputs in the emitter (6.3), without which such a list stays uncut |
| 3 | K, T and the weight (6.4) | a part is full at 25 statements or 600 source characters, whichever first; T = 2K; both are start values for batch B's own sweep | a finer K costs compile time back (section 5.5); a lower T changes the text of more programs |
| 4 | `split-forms` stays on under `PCL_OPT=none` | yes (6.5) | `none` is then not "every named transform off"; `PCL_OPT=-split-forms` is the A/B |
| 5 | The one-copy comma lowering (3.12) goes first, as its own member | yes | one runtime macro and two sites in `Pl/ExprToCL.pm`; a generation bump of its own; it changes the text of every program with a comma expression at a block's valued tail |
| 6 | What becomes of the five devices of section 1 (section 8, batch C) | the promotion STAYS (it bounds the variables alive across cuts) and its trigger is re-measured; the split retry goes and the two refusals narrow to one statement; the cheap policy stays for string evals; the inlining cap stays until a quiet-box bench decides | each is one measured member; nothing changes in batch B |
| 7 | Lazy parts on the text door (3.9), the interpreter for run-once code (3.10) | neither now; both stay possible on top of the chain | the time to FIRST output stays "after the whole file is compiled" (seconds, where it was minutes or never) |
| 8 | Report the two list-membership spots of section 2.2 to SBCL with a plain repro | yes, by the reviewing session | an hour; it helps no SBCL at or near the floor |

**Added s554 (2026-12-24), after the pre-send check of an SBCL report** (`~/pcl-agent-scratch/s554/sbcl/COVER-NOTE.md`):
(a) the `compile-file` RETENTION s553c found (an LVAR keyed in the fasl output`s EQ table; PCL`s workaround
`%p-drop-dx-constant-keys`, #6762) is upstream Launchpad 2190994, reported by someone else on 2026-12-07 and fixed
on master the same day (`f4c541c3f`, "Don`t attempt to make load-forms for compiler structures"); no release
through 2.6.11 has the fix, so the workaround stays; nothing is sent.  (b) **Decision 8`s premise is stale**: of the
two list-membership spots of section 2.2, `nconc-new` is gone since SBCL 2.6.9 and `find-vars` reads one
predecessor since 2.6.4.  Decision 8 becomes "measure the cells on the newest SBCL first": batch s554c re-runs the
section 1 table on 2.6.0, 2.6.11 and master; its table is read before decisions 1 and 8.

**s554c`s table (2026-12-24; `~/pcl-agent-scratch/s554/sbclcells/REPORT.md`): A NEWER SBCL ALONE DOES NOT CURE THE CLIFFS.**  Main`s code
(MAIN-READY-162), cpu s / largest live heap MB, text door then exit build; the control reproduces this study (its own tree re-run:
HEAP on 600 `for` modifiers, 651 MB against 654 on the sub`s build):

| cell | 2.6.0 | 2.6.11 | master `604c63799` |
|---|---|---|---|
| 600 regex literals | HEAP | HEAP | HEAP |
| 100 labelled loops | 3.0 / 492, build HEAP | 5.0 / 493, build HEAP | 4.3 / 496, build HEAP |
| 600 statement-modifier `for` | 36.9 / 553, build HEAP | 37.0 / 303, 36.9 / 302 | 34.9 / 226, 34.3 / 278 |
| 600 x `$t += $_ for @a;` | none in 150 s | 37.7 / 176, 37.9 / 223 | 26.4 / 208, 22.1 / 156 |
| a sub of 2,000 statements | 5.0 / 357, 5.9 / 491 | 13.5 / 306, 14.2 / 514 | 8.2 / 248, 8.4 / 481 |
| a raw counter assigned 478 times | 11.3 / 127, 9.7 / 148 | 38.8 / 94, 36.8 / 132 | 37.4 / 87, 32.9 / 112 |
| 300 regex literals | 4.0 / 319, 4.0 / 320 | 5.4 / 295, 6.0 / 398 | 3.8 / 218, 3.1 / 343 |
| a loop body of 400 statements | 2.1 / 158, 2.3 / 169 | 2.2 / 171, 2.3 / 173 | 1.9 / 154, 1.8 / 154 |
| 300 declarations, one use each | 1.9 / 150, 2.0 / 228 | 1.9 / 117, 2.1 / 123 | 1.5 / 142, 1.6 / 153 |

Two cells stop dying and stay slow (35 s for 600 lines), two still die, two get SLOWER to compile (the sub 1.6x to 2.7x, the counter
3.3x; which release did it was not traced).  The counter finishes on 2.6.0 only because main sets `*reoptimize-limit*` to 1 since
#6593.  **So decision 1 is not answered by waiting for SBCL: the cut in PCL`s own emission stays the question.**  Decision 8: of its two
spots `nconc-new` is gone; the `pushnew` on a list in `join-type-constraints` is still about half of the `$t += $_ for @a;` compile on
master, and the same kind of list membership in the optimistic-type code (`ir1opt.lisp`) weighs as much in the regex and counter cells
-- a report has a subject; nothing is written or sent without the owner.  **And a finding outside the table: PCL did not load on 2.6.11
at all (#7305, `sb-ext:make-weak-vector` unexported; the cells were measured with the name re-exported in a scratch core).**

Decision 2 is the one where this study reverses a recommendation of the
review (MIXED / return) and of its own first prototype; H5 of section 4 is
the reason.  Decision 5 is new: it was not in the brief and comes from the
case sent during the study.

## 10. What was not measured

- **A quiet box.**  The run-cost table of 5.4 was taken at load 10: its
  ratios are clear of the weather (the repetitions agree within 10 %), its
  absolute times are no bench.  Batch B's bar 6 needs the box alone; so do
  the cap decision (C4) and the cheap policy's run cost on `_sha1` (C3).
- **The two run-cost levers of 5.4** (an entry type for a `:num` variable,
  a literal bound again in the part): named, not built.
- **The one-copy comma in the emitter.**  `dedup.lisp` rewrites emitted
  text; the lowering itself was not changed (the study changes nothing under
  `Pl/`), so its effect on a small everyday tail -- one `let` more -- and a
  Moo program end to end with it were not run.
- **The checker without symbol macros** (a code walk instead: 6.2).  The
  shared resolver is what was built and run; whether a walk would be cheap
  enough to make H20 impossible by construction was not measured.
- **The real emitter.**  The cut was made by a stand-in that reads emitted
  text (`v3/cut.lisp`).  It weighs emitted statements and list elements; a
  weight in SOURCE characters (6.4) was derived, not run.  The two variable
  verdicts of 6.3 were not built: the stand-in refuses the cut where they
  would apply, which is the fallback, so every correctness result holds and
  the cost results are for programs that did not need them.
- **The transpiler's own time with the cut** (the nest it no longer prints;
  #213).  Argued from the text sizes, not run.
- **The whole sweep.**  The corpus compare (5.3) ran the 111 `perl-tests`
  files; perl's own `t/` and the CPAN board did not go through the cut.
- **The string-eval door on a live program.**  The generated subs of 3.12
  went through the eval door's own entry (`eval` of each form, read in
  `:pcl`) from the eval cache's text, not inside the program that generated
  them; a cut text cannot be made at run time by a stand-in.
- **The samples' programs through the cut** (Rosetta, PWC, CPAN-R / -D / -X):
  section 5.8 counts who is over the trigger and stops there.
- **macOS and ARM.**  SBCL's lexical-environment accessors and the
  `load-time-value` path are not platform code, but nothing here ran off
  x86-64 Linux.
- **`sb-fasteval`**, the other SBCL interpreter (a build option): 3.10 read
  and ran `sb-eval` only.
- **#7050 and #7051 on a later main.**  The two bugs of today's emission
  met on the way were probed on this study's tree only (the code of
  MAIN-READY-155).
- **The shared resolver on SBCL 2.5.2.**  The container run (5.7) used the
  prototype before H20 was found; the resolver is one `macroexpand-1` with
  an environment, standard Common Lisp, and was run on 2.6.0 only.
- **Fasl size and fasl load time against the uncut text** at sizes where
  both exist: the second run was timed for the chain (5.2), not compared.
- **A part with very many entries on SBCL 2.5.2**, and SBCL 2.5.2 timings
  at all: the container run (5.7) has two CPUs and proves the answers, not
  the speed.
