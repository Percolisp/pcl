# s558d -- STEP 3 of `docs/place-lowering-design-s557.md` (#7072; steps 1 and 2 BUILT: s557d = MAIN-READY-208, s557s = MAIN-READY-218): **`\` in every spelling, the prototype slots, refaliasing** ask ONE place record.  The design counts 74 cells of `place-cross` for this step, askers C20 C26 C27 and R8 gone (about +140 -220 lines), and these tasks closed by construction: **#4742 #6664** (SILENT, rare), with **#7813 #1683** "and" (the design names them beside the step: say for each whether the step closes it or what is left).  #4783 is already completed: its rows stay green.  **#4823 is NOT yours** (refaliasing a SLICE: its triage is `decision`; leave its gap row and say what the step would have cost).

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler), batch **s558d**, in a NEW worktree of
your own.  Status word `TRAIN-READY: <sha>`.  Task ids **9530-9549**.  Generation **v2-27150**.

**THIS BRIEF IS `briefs-and-rules-for-claude-subagents/s557/s557s-prompt.md` (step 2's) WITH THE CHANGES BELOW: read
that file WHOLE first** -- its frame paragraph, its reading list, "The order" 0 to 4, its bullets and its final
message are yours, with `s558d` for `s557s`, step 3 for step 2, and:

1. **The design's rows for you**: section 4's table row 3; "STATUS, step 2" WHOLE, with "What differed from this
   design" (two rules of creation: a list walked as items creates a missing element as it is BUILT -- `\(...)` is
   in that list) and its last line, **what step 3 finds**: both `p-refgen-list` sites ask the table already; C7 is
   still a reading of `of` for `\X`; `\do { $f }` is right through VarAnnotator's `_ev_do_tails`; C20, C26, C27 and
   R8 are untouched.  The breaking-case table's row 3.  1a and 1b for the four askers (C20 `_backslash_of` /
   `_backslash_lvalue_form`; C26 `_refgen_list_place_target` / `_gen_backslash_multi_term_form`; C27
   `_ref_slot_form` / `_place_sigil`; R8 `%p-alias-expansion`, refaliasing, at run time on the FORM).
2. **Read besides**: s557s's commits on main (`git log --oneline --grep s557s`) and its guard rows
   (`Pl/t/place-list-01.t` or where its rows went), `Pl/Place.pm` as it is NOW; the tasks above WHOLE;
   `docs/not-supported.md` on refaliasing (what is listed stays listed: a listed shape keeps its perl-shaped
   refusal, and a commit that removes a refusal greps `Pl/t` for its text).
3. **"The order" 0**: the numbers on YOUR base, both tables whole; then the cells this step is to move, by cause
   key, re-counted today (steps 1 and 2 moved some: 74 is an upper bound from before them).
4. **"The order" 1, commit (a), a pure move**: every spelling of `\` -- `\X`, `\(X)`, `\(LIST)`, `\my X`, `\local
   X`, `\&f`, `\&$c`, `\*g`, `\@$r`, `\(@$r)`, `\$#a`, `\substr(...)`, `\vec`, `\pos`, `\do { }`, `\ COND ? A : B`,
   a `\` under a prototype slot (`\@`, `\%`, `\[$@%]`, `\&`, `+`, `*`) and the left side of a refaliasing assignment
   and of `foreach \my %h (...)` -- asks `Pl::Place::of` and `place_form`; C20 C26 C27 are deleted or become
   one-line readings of `of`; every difference to perl STAYS as a `gap` row.  corpus-diff and emission-ab
   IDENTICAL; both tables with NO cell moved.
5. **"The order" 2, commit (b)**: the gaps filled, and R8 replaced by what the compiler now says (rule 12 for the
   macro that changes; check-parens after EVERY edit of a `.lisp` file).
6. **"The order" 3, THE BREAKING CASES, hard bars by VALUE** (perl -> base -> tree; rows beside s557s's): `\(@a)`
   is one reference for EACH element and `\@a` is one; `\my @a` and `\my ($x, $y)` and `\(my @a)`; `\(@a, $x)`
   and `\((@a), 1)`; `\(@$r)` (#6664); `\((@b)[7])` must NOT grow `@b` (#4742; #4682's rows stay green);
   `\(f())` and `\f()`; `\(COND ? @a : 0)`; `\(A, B)` in scalar context (#1683: the LAST element's reference);
   `\$h{zz}` CREATES the key and `\(scalar($h{zz}))` -- say what perl does and match it; `\$a[5]` past the end;
   `\local $x`; a `(\@)` / `(\[$@%])` prototype slot handed `@a`, `@$r`, `my @a`, an element (perl refuses: rule 9,
   no cell); `\&f` of a sub not yet defined (**#9401 is s558c's, in flight: the IDENTITY of the function object is
   not yours -- do not touch it; say if your move meets it**); a reference to a raw-slot `my` variable (the
   verdict: the variable must be boxed -- C38; the bench rows with a `\$x` in the loop must not move).
7. **In flight, merging before or beside you**: s557p (imports; `Pl/Environment.pm`, the import record),
   s558b and s558c and s558h (`cl/pcl-runtime.lisp`: the stash maker; `open` modes, the numeric coercion, the sub
   value; the uncaught internal error).  None is in `Pl/ExprToCL.pm`'s backslash code.  Main when this was written:
   MAIN-READY-221 `364218058` (v2-26850) with s558a (the line register, v2-26950) in its merge gate -- rebase onto
   what `git -C /home/bernt/pcl log --oneline -1` shows.  THE STACK RULE as in the model.
8. **Records**: the design doc gets "STATUS, step 3" (what differed from the plan; what step 4, the targets of a
   list assignment, finds), `docs/ir-spec.md` for every form whose meaning moves, one line in `docs/DECIDED.md`, a
   session-log section.  **Step 4 is NOT yours.**
9. Cost: the bench rows with a `\` in the loop, base against tree, bounded, interleaved three times, as RATIOS.
