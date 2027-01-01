# Which scalar is raw, and how anything stores back into it (design study, s557b)

2027-01-01, Opus 5.6 agent, on main `ca7e3c6dd` (generation v2-25950).  Task #8980.  A study: nothing under
`Pl/`, `cl/` or `lib/` was changed.  The sibling study, #7072's, owns "an lvalue node becomes a place".  This
one owns "which scalar is raw, and how anything stores back into a raw slot".

## 0. The answer

- **Not one hole.**  The 37 tasks of the cluster ask seven questions.  Six are old questions with a second
  answerer.  One question **nobody asks**: may this raw slot hold undef at a place where perl would vivify it?
- That one question holds two of the three ordinary bugs with an open task (#8690, whose fix is on main, and
  #8871), and #8872, rare, behind them.  The third, #8772, is a second answerer.
- **Recommendation: answer it at the BIND.**  A raw parameter that is dereferenced somewhere in the sub, and
  whose argument is undef, is bound to a fresh box.  The accessors then need to know nothing about raw slots.
- A scratch build of that rule took the vivification table (216 cells) from 99 wrong to 10.  The same 10 are
  wrong with every scalar boxed.  No sub lost its raw parameters.
- #8871 and #8772 do not wait for the place function.  They go first.

## 1. What a raw slot is

A `my` scalar is a box (`p-box`) or, when `Pl/VarAnnotator.pm` says `unboxable`, a plain host variable.  A raw
slot holds a number, a string, undef, or the CONTAINER box of a reference (ir-spec 5.1).  A raw parameter
list is `p-raw-params`: it is used only when EVERY parameter is unboxable and the body does not look at `@_`.
One boxed parameter moves the whole sub to `p-args-body`.

The verdict is taken once per region, in `_analyze_tree`.  It starts from "raw" and collects reasons to box:
a list of events from a tree walk (`_tw_walk`), and a token reader (`TokenUtils::written_by`) where there is no
tree (closure bodies, text that did not parse, `@_`, `$_`).

**Storing back has no single owner.**  Five mechanisms do it today, each with its own list of users:

| mechanism | who uses it |
|---|---|
| `setf` and the `-raw` twins (`p-incf-raw` ...) | Parser2, a write that is a whole statement |
| `%p-incdec-store-form` | `++` / `--` whose value is used (#1105) |
| `%p-viv-root` | the root of a chain, `$r->{a}{b}` (#1241) |
| `%p-viv-slot` | six one-level vivifying accessors (#8690) |
| `p-copy-back` | `$_[N]` written by a callee the compiler cannot see (#2636, #7420) |

Everything else (`box-set`, `p-my-=`, `p-cast-@`, `p-cast-%`, a plain read, a handle installer) needs a box.
Since #7070 a store into a slot that is no box dies.  Before that it was lost in silence.

## 2. The questions, and who answers each

| | question | the verdict's answer | the other answerers | can they disagree? |
|---|---|---|---|---|
| Q1 | is the name's binding raw HERE, and is this write a statement of its own? | `_tw_stmt_expr`, `_is_loop_head_expr` | Parser2's `_lower_*` read `$vi->{NAME}{unboxable}`; eight places that box a name anyway pin the verdict (`unboxable => 0`), **while / until does not** (nor does `if`, where one pass shows no fault) | YES: #8772 |
| Q2 | does this occurrence write, alias or hand on the variable? | `_tw_walk`, `_tw_mark_lvalue`, `_tw_alias_list_operands` | `written_by` (token reader), `arg_writing_builtin` | YES: #5120, #8981, #8982 |
| Q3 | does the callee write `$_[N]`, and who stores it back? | `arg-to-writer` from `writes_args` | `_sub_writes_args` (per file), `_copy_back_args` at run time | YES: #8981 |
| Q4 | **may the slot hold undef where perl vivifies?** | **not asked** of a written name or a parameter; `deref-of-unwritten` asks it of `my $x;` only (#2341) | `%p-viv-root`, `%p-viv-slot`, and the marker `_deref_is_rvalue` | YES: #8871, #8872 |
| Q5 | can hidden code see `@_` or `$_`? | `_body_observes_args`, `_topic_raw_ok` | `nodes_call_code`, `written_by` | only #7879 found |
| Q6 | which family of value does it hold (number, string)? | `_tw_shape_ok`, use classes | `_wrap_freeze`, the `-raw` twins | none found today |
| Q7 | what does a raw slot HAND ON or start from? | nothing to answer | `%p-param-copy`, `p-copy-scalar-arg`, the tail value | YES: #8208 |

### Three-line programs, perl / main

Probe files: `~/pcl-agent-scratch/s557/raw-slot/`.  Each was run under perl, main, and main with
`PCL_OPT=-raw-slot` (everything boxed).  A row that is right only when boxed belongs to this study.

    sub e { my $d = 0; while (my $left = 10 - $d) { if ($left > 4) { $left = 4 } $d += $left } $d }
        # Q1   perl 10      main: dies "Modification of a read-only value attempted"      (#8772)
    sub p { my $r; my $w; pipe $r, $w; print $w "x\n"; close $w; <$r> }
        # Q2   perl x       main: dies "Can't use an undefined value as filehandle reference"   (#5120)
    sub s { pipe(my $R, my $W); my $n = chr(1 << fileno $R) . ""; select($n, undef, undef, 0); unpack 'b*', $n }
        # Q2   perl 00000000    main 00000100                                        (new: #8982, rare)
    sub wr { $_[0] = 7 }  sub c { my $n = 3; my $f = \&wr; $f->($n || 1); $n }
        # Q3   perl 7       main 3; `do { $n }` and `$n // 1` too                     (new: #8981, rare)
    sub v { my ($l, $x) = @_; push @$l, $x; $l }   v(undef, 1)
        # Q4   perl [1]     main undef                                                (#8871)
    sub u { my $u; $u++ }
        # Q7   perl 0       main ""                                                   (#8208)

`#8772`'s ruling quotes `$left = $max if $left > $max`.  That spelling is RIGHT on main: a write behind a
modifier goes through `p-my-=`.  A literal or an arithmetic value, assigned in a block of its own, dies.  So
does `$left -= 1;` and `$q += 1;`.  The ruling (`ordinary`) stands on those.

### The tasks, placed

| question | open | closed | |
|---|---|---|---|
| Q1 raw here? | 1: #8772 | 2: #6149 #7855 | second answerer |
| Q2 occurrence writes? | 1: #5120 (and the new #8982) | 3: #7111 #7621 #7811 | second answerer |
| Q3 callee writes? | 2: #2573 #3060 (and the new #8981) | 5: #7420 #7620 #7640 #7812 #7876 | second answerer |
| **Q4 undef slot** | **3: #8690 #8871 #8872** | 1: #1352 | **no answerer** |
| Q5 hidden `@_` / `$_` | 1: #7879 | 4: #6641 #6660 #7820 #7856 | second answerer |
| Q6 family | 2: #921 #1056 | 2: #691 #7421 | labels, speed |
| Q7 handed on | 2: #8208 #8260 | 5: #72 #2575 #6155 #7265 #7741 | copy rules |
| fits no row | 3: #352 #3943 #8873 | 0 | |
| sum | 15 | 22 | |

- Q2, Q3 and Q5 are one family, "who writes this variable".  They hold 12 of the 22 closed tasks.  s555k and
  s555y gave them one token reader; what is left open there is rare or loud.
- **#8873 is not a raw-slot bug.**  `{ local $o->{k} = 1; }` dies with a boxed parameter as well.  The `local`
  macro takes `(unbox HASH)` of an undef.  It belongs to the lowering of `local`.
- **Three open tasks no longer reproduce** on `ca7e3c6dd`: #2573 (default and `none` both answer perl's
  "changed"), #3060 (`WA::app($s)` of another file writes back, by #2636), #3943 (`sub : method {...}` now
  carries `:captured t`).  The reviewing session checks and closes them.
- #921's probe (`my $x = -$s; $x++`) equals perl.  It is a label, as its text says.

## 3. What raw slots buy

**The share.**  Counted on 2027-01-01 from the emission of `pl2cl`: the class of every scalar entry of `p-let`,
and every entry of `p-raw-params`.  A parameter of a `p-args-body` sub is a boxed `p-let` entry.

| population | scalars | raw | raw `my` | raw parameters | subs with raw parameters |
|---|---|---|---|---|---|
| `lib/**/*.pm` (78 files) | 2,192 | 466 (21 %) | 196 | 270 | 164 of 2,149 |
| `cpan-tests/modules` (79 files) | 2,249 | 450 (20 %) | 180 | 270 | 174 of 946 |
| `everyday/*.pl` (122 files) | 377 | 98 (26 %) | 76 | 22 | 15 of 76 |

The first reason to box is the same in the two module populations: `write-shape`, the value assigned is not
provably plain (755 and 452 names), then `write-list`, `my ($a, $b) = ...` outside the parameter form.

**The time.**  Recorded numbers, none of which is raw against boxed for one parameter:

- 2026-09-07, s473b (ir-spec 2.2, VarAnnotator's read-vivify note): boxing the parameter of an accessor `$self->{opt}{$k}`: **+97 %**.
- s501q (DECIDED 3124): copying a reference box for a raw parameter: +15 to +18 % on a method call.
- `faster-codegen-suggestions.md` 3: an accumulator in a loop, boxed 0.2237 s, raw 0.0160 s.
- s555ad, 2026-12-25 (REFERENCE "The cost flags"): accessor `my $self = shift` 146 ns, perl 164 ns.

A fresh RATIO, 2027-01-01, **on a loaded box (load 14): a ratio, not a time**.  Raw and boxed twins stand in one
program and run interleaved, 9 rounds of 400,000 calls, CPU time, median of boxed / raw (`bench2.pl`), three runs.  The
boxed twin has `if (0) { my @r = (\$x) }` in it, which also moves the sub to `p-args-body`; that is what a boxed
parameter costs in practice.  Under perl the twins are equal.  The two columns beside perl cross processes and are rough:

| sub | boxed / raw, PCL | raw PCL / perl | boxed PCL / perl |
|---|---|---|---|
| `$x + $y * $z`, three parameters | **4.1 - 4.2** | 0.3 - 0.5 | 1.4 - 2.0 |
| clamp, three parameters | **4.6 - 4.7** | 0.3 - 0.5 | 1.5 - 2.1 |
| `$o->{$k}` | 2.1 - 2.3 | 0.6 - 1.0 | 1.4 - 1.7 |
| distance of two points by array reference | 1.7 | 0.5 - 0.9 | 1.0 - 1.2 |
| five reads through one reference | 1.2 - 1.35 | 1.1 - 1.5 | 1.7 - 1.8 |

So a raw parameter list is the difference between faster than perl and slower than perl for a small sub.  The
exact times are owed to the quiet window:
`heavy.sh LABEL bench LOG ~/pcl-agent-scratch/s557/raw-slot/leg3.sh`.

## 4. The designs

Every design was judged on the same tables.  `casts2.pl` is the vivification table: 108 statements, each in
strict and non-strict form, each in a NAMED sub called with no argument and with undef.  Three variants were
built as scratch patches in a copy of the tree (`patch.pl`, `patch2.pl`); the gate was NOT run on any of them.

**The table of #8871 does not test a raw slot.**  `probes-8871-casts.pl` puts each statement in an ANONYMOUS
sub, and the parameter of an anonymous sub is always boxed.  Its 4 differing lines are the boxed answer.
`casts2.pl` holds its 68 statements in named subs, and 40 more.

| build | 68 casts x 2 | 40 more x 2 | differ, of 216 |
|---|---|---|---|
| main | 65 | 34 | **99** |
| main, everything boxed (`-raw-slot`) | 4 | 6 | 10 |
| (b) a dereferenced name is boxed | 4 | 6 | 10 |
| (c) every accessor stores back through `%p-viv-slot` | 10 | 8 | 18 |
| **(e) undef is bound to a box** | 4 | 6 | **10** |

### (a) One predicate module that the verdict and every lowering ask

It is right for Q1, Q2 and Q3, which are second answerers.  It does not touch Q4: there is no answer to share.
Closed by construction: #8772, #5120, #8981, #8982.  Left: #8871, #8872.  Run time: none.  Compile time: not
measured; the measurement is `tools/emission-ab.pl` and the wall time of `perl-tests/pack.t`, interleaved.
Cut: Q1 (one pin), then Q2 by operand index, then Q3.  A wrong build boxes too much (slow, visible as subs that
leave `p-raw-params`) or too little (a lost write).

### (b) Raw only where a closed list of uses is proven

The verdict already is a whitelist for writes.  The missing use is the dereference.  Boxing every dereferenced
parameter is right on every table.  It takes `p-raw-params` from **48 of 164 subs in `lib`, 94 of 174 in the
CPAN modules** and 2 of 15 in everyday, at 1.2 to 2.3 times the call (section 3).  Refused: the speed was
bought on exactly these subs (#1241), and nothing is gained over (e).

### (c) Every vivifying or aliasing accessor stores back

This is #8690 taken to the end: casts and plain reads too.  It is the only design that left rows wrong which a
boxed slot gets right (`$#$o`, `defined $o->{a}`, `$o->{k} ? 1 : 0`): each accessor is one more place to
remember, and those were not remembered.  It puts an inline test and a store at every access.  #8690 measured
320 vivifying accesses in one sub at 17 s before and 37 s after.

Measured again 2027-01-01, CPU seconds of `runpcl` under load, the builds alternating:

| one sub with | main (#8690) | (c) | (b) | (e) |
|---|---|---|---|---|
| 320 vivifying accesses | 29 - 38 | 29 - 35 | 13 - 14 | 12 - 15 |
| 107 plain reads | 2.0 - 3.1 | 2.4 - 2.6 | 2.1 - 2.3 | 2.2 - 2.8 |

So (c)'s cost is #8690's: about twice the compile time of a sub of vivifying accesses, already paid on main.
The reads it adds showed no difference.  A made-up sub of 1,600 such
accesses exhausts the heap while it compiles, on main and in (e) alike: no design here helps it.

### (d) The raw slot as a kind of place, for #7072's function

What that function needs to know of a raw slot.  The sibling study decides the function itself.

1. **class**: `:scalar`, `:num`, `:str` or `:str-buffer`, from the one verdict entry, already pinned where a lowering boxed it (Q1);
2. **read**: the variable itself;
3. **store**: `(setf $x V)` with V copied out of its box and through the class's freeze; never `box-set`;
4. **vivify KIND**: under (e) the same call as for a box, because a dereferenced slot never holds a bare undef;
5. **cell**: there is NONE.  A consumer that must have a cell (`\`, an alias, a handle) has to be an event of the verdict, so that the slot is a box; a callee nobody can see gets `p-copy-back`.

Line 5 is the contract between the two studies.  The sibling states the same from its side (its 3d): a raw
variable asked for an alias or a reference dies in `place_form`, the copy-back is the exception.  A new consumer that asks for a cell adds its event to the
verdict in the same commit.  Closed by the place function alone: no open task of this cluster.  **Nothing here
waits for it.**  (e) makes its job smaller, since vivifying a raw slot stops being a case.

### (e) Undef never stands bare in a slot that is dereferenced

The verdict records the base of every dereference already (`deref_base`, #2341), from the tree and from the
text of closures.  The parameter entry carries it as a fact, `($o :scalar :deref t)`.  `%p-param-init` then
binds: argument undef, a fresh box holding undef; anything else, as today.  A raw slot may hold a box by its
own definition, so every reader copes already.

- **Why only parameters.**  A local raw slot is written with a proven arithmetic value or a literal, which is
  never undef; `my $x;` never written is boxed (#2341).  Undef reaches a raw slot by the call, or by
  `p-copy-back` after a callee wrote undef (`$o->clear($r); push @$r, 1`: rows t01, t05 of `w2.pl`, still wrong
  in the scratch build).  The copy-back gets the same rule.
- **Is the box seen?**  `w3.pl` does 54 things to an undefined, dereferenced parameter: pass it on, store it,
  copy and then push, `defined`, `//`, interpolate, close over it, alias it, return it.  54 x 3 calls: no row
  differs that does not differ with everything boxed.
- **What it costs.**  One test per dereferenced parameter per call.  The five ratios of section 3 on that build
  lie in the same ranges within the noise (4.1 - 4.5, 4.5 - 4.7, 1.5 - 1.7, 1.2 - 1.3, 2.2 - 2.3).  No sub changes its convention.
- **What it removes.**  `%p-viv-slot` and the six compiler macros of #8690, with their compile cost.
- Closed by construction: #8690's shapes, #8871 (its raw half), #8872 but for one line (`sort { } $o->{k}`,
  which a boxed slot gets wrong too).  Left: the marker (section 5).
- **What a wrong build breaks.**  A dereference the detector does not see (a new postfix spelling) leaves a bare
  undef: today's fault, in one place.  A binding form that skips `%p-param-init` does the same.  A runtime
  function that asks "is this argument perl's own undef" by `eq` must `unbox` first (`open`, `utime`): none
  failed in the tables, and the full gate has not been run.

## 5. The marker question of #8871

The marker says whether perl reads the dereference (`:strict` / `:rvalue`, dies or vivifies nothing) or may
vivify it (`:strict-lv` / none).  It is decided in `Pl/ExprToCL.pm`, `_deref_is_rvalue`.  Of the 68 positions,
**66 are marked right and 2 wrong**, in both strictness modes, the same for a raw and a boxed `$o`; the 40
further positions add one:

| position | perl, non-strict / strict | PCL, boxed | why |
|---|---|---|---|
| `push @x, @$o` (also `unshift`, `splice @x, 0, 0, @$o`, `push @x, 1, (@$o)`, `push @x, %$o`) | undef / dies | vivifies | a call is judged by its NAME; `push` is absent from `%RVALUE_DEREF_FN` because its FIRST operand vivifies.  The operand's position is not asked |
| `local $_ = @$o` | undef / dies | vivifies | the whole expression is the operand; the root case asks `_deref_rvalue_root`, and the lowering of `local` does not set it |
| `$o->@*;` as a statement | undef / dies | vivifies | the same root case, in void context |

On main a raw `$o` hides this fault: the vivified array is thrown away, so the non-strict answer is right by
accident and the strict one misses the death.  After (e) a raw slot answers as a box, wrongly in these three.
So **the marker lands in the same batch as the bind rule**.  The fix: for `push` and `unshift` an operand after
the first is an rvalue, for `splice` every operand after the array; `local` and the void statement set the flag.

Two rows stay wrong in every build and are no marker: `sort { 0 } $o->{k}` (perl creates the element) and
`local $o->{k}` (#8873).

## 6. Recommendation

**(e) for the undef question, (a) for the second answerers, no boxing and no more accessors that store back.**
The reason: Q4 has one cause, an undef that enters a slot without a place, and it enters by one door.  (c)
guards every room behind the door.

**Batch 1, stand-alone, first.**  It does not wait for #7072.  **STATUS: DONE (s557e, v2-26225).**  Undef has four doors, not
one (section 4's "why only parameters" is wrong): also a lexical undefined on the path taken, and a read-only
`foreach` element; all get the same box (ir-spec 3.2c).  Left of the 216 casts: `sort { 0 } $o->{k}`, #8873.

1. the `:deref` fact, the bind rule, `%p-viv-slot` taken out; the rule in `p-copy-back` (#8871, #8872);
2. the marker of section 5, in the same commit series;
3. #8772: pin the verdict for the condition's `my` in `_lower_while_stmt`.  A scratch patch of one line made 10
   of 10 shapes right (`c6.pl`);
4. #5120 and #8982: `_tw_walk` asks `arg_writing_builtin(NAME, NARGS, IDX)` for every operand.

Bar: the tables equal to perl but for the two rows above, #8208 and #8981; no sub of `lib`, everyday or
`perl-tests` leaves `p-raw-params`; the sweep, since the calling convention is touched.  A guard row states
the rule on the IR: a dereferenced entry of `p-raw-params` carries `:deref t`.

**Batch 2, after the first steps of #7072.**  "Which variables does this operand hand on" (parentheses, ternary,
`||`, `//`, `do`) is `Pl::Place::roots` of `docs/place-lowering-design-s557.md` 3d.  The verdict and
`_copy_back_args` ask it, and no second function is written here (#8981).  And the tables as a
closed set in `tools/closed-set`, with #8260: way of using a variable x raw or boxed x perl.  That is the
instrument this cluster lacked; the difference between default and `PCL_OPT=-raw-slot` must be empty.

## 7. Not measured

- Times on a quiet box (section 3): only ratios under load.
- The gate, the sweep and the corpus-diff on any of the scratch builds.
- Design (a)'s compile cost.
- How often a real program passes undef to a dereferenced parameter; the count of subs that could meet it is
  48 + 94 + 2.
