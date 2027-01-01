# One reader of a term (#7670; design, s557f, 2027-01-01)

Read on main `1f8f4b1ae`, whose code is MAIN-READY-206 (`31744bcf0`, v2-26050).  A design: nothing under `Pl/`, `cl/` or `lib/` changed.
Line numbers are `Pl/PExpr.pm`'s on that commit unless a file is named.  perl's side: `perly.y` and `toke.c` of 5.40.3.
Companion: `docs/place-lowering-design-s557.md` (#7072), whose two conditions hold here too: **every asker is moved and a test refuses a
new one; the promise is made for a question, not for a cluster**.

Four questions are asked here: (a) what follows a term and how does it reduce, (b) what does a cast run bind to, (c) what is a block in term
position, (d) is this word or scalar an object / handle / comparator / program, and where do the arguments after it end.

## 0. The answer in short

- **36 askers, 10 of them silent** (an unknown shape becomes another reading and nothing is said).  Section 1.
- perl's four rules as 4,407 cells (every one a line perl compiles, each run): 2,975 equal, 1,016 loud, 148 silent of which **93 are this
  grammar's**.  **9 rules nobody answers, 9 answered two or more times.**  Section 2.
- **The cluster does hold an ordinary silent wrong, and no task had it**: `$$r ** 2` gives undef (now #9070).  Nothing measured before could
  see it: the parse comparer refuses the line, the drop census counts drops.
- The blindness is measured: of the 26 open tasks, 12 are statements the comparer never reaches, 6 are grouped wrongly and compared equal.  Section 3.
- **Three of the steps were built in scratch.**  One is ONE NUMBER in one line.  The three together take 22 lines out of the file net and make 341
  cells equal that were not.  Section 4.
- Order: 1 the cast is part of the term; 2 where a call's arguments end; 3 the cast run has one reader; 4 the block; 5 the slot; 6 the chain as a table.
  Step 1 is the smallest and closes the one ordinary silent wrong, so it is first.  Step 2 closes the ordinary loud one.

## 1. The askers

`silent` = the unknown shape gets another reading; `loud` = it dies, or falls through to "Bug. Fell through", which is a dropped statement
(announced, dies when reached).  Silent ones are marked **S**; (m) = a cell of section 2 shows it, (r) = read in the code only.

| # | asker | line | shapes it knows | unknown |
|---|---|---|---|---|
| | **(a) the postfix chain** | | | |
| A1 | `_mark_list_slice_runs` | 2847 | `[ ]` after a List, Condition, qw | loud |
| A2 | `_insert_elided_call_arrows`, `_is_elided_call_prev` | 2888, 2903 | `( )` after a Subscript or after `->( )` | loud |
| A3 | `_precollapse_dyn_glob_slots`, `_glob_slot_spec`, `_attach_glob_slot` | 2914-3010 | `*{E}{S}`, `*$v{S}`, `*$$r{S}`; an empty slot reads as SCALAR | **S** (r) |
| A4 | `_extend_postfix_chain` | 2346 | Subscript, `->` Subscript, word, `$m`, `( )`, `->@*` and its family, slices | loud |
| A5 | `_term_extent` | 2410 | A4 plus glob slot, kv-slice, method arguments; a `[ ]` after a cast deref ENDS the term | **S** (m) |
| A6 | `_fold_terms` | 2740 | its own list of starts and five skip rules | loud |
| A7 | the arrow removal (Case 0) in `parse` | 1284 | `] -> [` and its family | loud |
| A8 | the arrow loop in `parse` | 1299-1795 | 12 arms under 9 predicates of its own | loud (two `die`s) |
| A9 | `_dynamic_method_end`, `_follows_arrow` | 335, 348 | `$m`, `$$m`, `${ }` | loud |
| | **(b) the cast run** | | | |
| B1 | `_cast_run_start` | 320 | every cast but `\` | loud |
| B2 | `_all_arrow_deref_casts`, `_arrow_invocant` | 363, 402 | `$`, `*`; with `&` in it the arrow binds first | **S** (m) |
| B3 | `_all_scalar_casts` | 373 | `$` | loud |
| B4 | the subscript arm's own run logic | 1578-1711 | `$`, `*`, the outermost cast as access kind | loud |
| B5 | the kv-slice predicates | 1325-1339 | `%` before one scalar or block | loud |
| B6 | `_precollapse_dyn_glob_slots`, its run | 2928 | `*` then `$`... | loud |
| B7 | `op_info`: a cast is an operator of precedence 90, and the prefix-run rule | 5032, 1957 | all; `**` (91) and `++` `--` (92) bind tighter | **S** (m) |
| B10 | `Pl/ExprToCL.pm`: turns `cast (post++ x)` back into `post++ (cast x)` when it generates | 5077-5096 | one `$` `@` `%`; a second cast, `$#`, `&`, `*` stay wrong | **S** (m) |
| B8 | the `&NAME(list)` and `& scalar (list)` arms | 3515, 3538 | one name; one scalar or one block | loud |
| B9 | `_unary_operand_declined` | 2656 | declines what it does not know | loud |
| | **(c) the block** | | | |
| C1 | `parse`, one Block alone | 834-874 | a bareword, a hash, ONE expression | loud |
| C2 | 16 places that unwrap "a block of exactly one statement" by hand | 862 2957 2996 3024 3039 3135 3158 3184 3200 3552 3677 3882 3916 4596 5141 5314 | one statement without `;` | loud |
| C3 | `_block_is_hash_constructor` and the seven readers beside it | 3021-3200 | a literal key, a bareword, digits | loud |
| C4 | `_brace_after_name_is_hash`, `_ctor_deref_verdict` | 6194, 3055 | name + brace | loud |
| C5 | `_embedded_block`, to `Pl::Parser::embed_block` | 3011 | any statements; THE RIGHT ONE, used by `do` `eval` `map` `grep` `sort` `sub` | - |
| | **(d) the object, the slot, the end of the arguments** | | | |
| D1 | the pre-pass `METHOD Class ARGS` | 3281-3433 | its argument end: `(`, `,`, `and` `or` `xor` | **S** (m) |
| D2 | the pre-pass `new CLASS` | 3444-3500 | its argument end: `(`, `,`, `=>`, `->`, `and` `or` `xor` | **S** (m) |
| D3 | `_head_word_calls_sub` | 6095 | asks `Pl::Bareword::kind`: right, and the one both pre-passes share | loud |
| D4 | the slot of `print` `printf` `say` | 4542-4635, 4348 | word, `$x`, one-statement block | loud |
| D5 | the same inside parentheses, `_extract_paren_filehandle` | 5276 | the same | loud |
| D6 | `sort( ... )` | 3705-3756 | word, `$x`, block; `$x ,` leaves the decision to the run time | **S** (m) |
| D7 | `sort ...` | 4125-4164 | the same, written again | **S** (m) |
| D8 | `system( ... )` `exec( ... )` | 3650-3693 | block | loud |
| D9 | `system ...` `exec ...` | 3874-3898 | block | loud |
| D10 | `SUPER::m { ... }` | 3910 | block | loud |
| D11 | a block call `f { ... }`, its argument end | 4054-4066 | `,` `=>` `->` | **S** (m) |
| D12 | `import PACKAGE` in `Pl/Parser.pm` | 2805 | two words | loud |

Ten silent: A3 A5 B2 B7 B10 D1 D2 D6 D7 D11.  Rows: 9 + 10 + 5 + 12 = 36.  B10 is why `$$r++` is right and `$$$r++` is not: it repairs one shape of B7's mistake after the parse.  Fifteen are inside the two giants: `handle_subcalls` is 1,483 long, `parse` 1,447.
`word_class`, `_operand_extent`, `_listop_arg_ceiling` and `word_kind` already have one answerer each: they are asked below, not replaced.

## 2. The grammar as data

perl's rules are short.  `indirob: BAREWORD | scalar | block` is ONE nonterminal (perly.y 1684) used in ten places: after the seven casts
(`$ @ % & * $#` and `->$#*`'s twin), as the handle / comparator / program of a list operator, with and without parentheses (1095, 1099), and as the object of an
indirect call (1115, 1120).  A `block` is always `{ stmtseq }`.  A cast with its `indirob` is a TERM, so no operator binds tighter.

**Counted** (`scratch`: `gen.pl`, `perl-side.pl`, `pcl-side.pl`; a cell is kept only when perl compiles it; each is compared by value):

| table | cells | equal | loud | silent | perl dies |
|---|---|---|---|---|---|
| one primary x one chain step | 541 | 438 | 89 | 12 | 2 |
| two chain steps | 381 | 325 | 48 | 8 | 0 |
| block x the slot it stands in | 321 | 157 | 164 | 0 | 0 |
| an operator before or after the term | 1,071 | 863 | 107 | 79 | 22 |
| an indirect object x what follows | 928 | 315 | 393 | 15 | 205 |
| a slot of a list operator x what follows | 794 | 582 | 151 | 26 | 35 |
| a block call x what follows | 371 | 295 | 64 | 8 | 4 |
| **all** | **4,407** | **2,975** | **1,016** | **148** | **268** |

(A hash read in another order counts as equal.)  Of the 148 silent ones 93 are the grammar; 8 are one run-time fault (section 6); 47 are noise of
the instrument (an address as a number, a file's age in seconds, a glob assigned by an earlier cell, a list assignment to one slice).

**The chain**

| rule of perly.y | answered by | cell |
|---|---|---|
| `term -> [ ] { } ( )`, `-> name`, `-> scalar`, with or without `( )` | A4, A5, A8 | DOUBLE, equal |
| arrowless `[ ] { } ( )` after a subscript | A2, A7, A8 | DOUBLE, equal; `$c->(1){k}[0]` is dropped (#8233) |
| `( )[ ]`, `qw[ ]` | A1 | one |
| `-> $* @* %* &* **  $#*`, `->@[ ]` `->@{ }` `->%[ ]` `->%{ }` | A4, A8 | one table would do |
| `term ->* { NAME }` | nobody | **EMPTY** (1): 61 loud cells; #1877 and what is left of #1454 |
| `@{E}[i]`, `@$r[i]` and then `->` | A5 says nothing may follow | **EMPTY** (2): 8 silent, 22 loud |
| `*x{S}`, `*$x{S}`, `*{E}{S}` | A3, A5, A8 | DOUBLE, equal |
| `%h{ }` `%h[ ]` `%$r{ }` | A5, A8, B5 | DOUBLE, equal |

**The cast run**

| rule | answered by | cell |
|---|---|---|
| a cast run binds tighter than `**` `++` `--` | B7, wrongly | **EMPTY** (3): 29 silent, 10 loud |
| the run before a subscript | B1 + B4, B6, A5 | DOUBLE, equal |
| a run of `$` and `*` before `->` | B2, B3 | equal |
| a run with `&` before `->` | nobody | **EMPTY** (4): 22 silent, 102 loud |
| `& scalar ( )` with more than one `$`; `& name` with a space | nobody | **EMPTY** (5): 3 silent, 29 loud |

**The block**

| rule | answered by | cell |
|---|---|---|
| `{ E }` in any of 20 slots | C1, C2 | 16 readers, equal |
| `{ S; E }`, `{ E; }`, `{ L: E }`, `{ if ... }` under a cast, in a slot or as an object | nobody | **EMPTY** (6): 166 cells, all loud.  The `do` `eval` `map` `sort` columns are right: C5 |
| the same inside a string, `"@{ S; E }"` | nobody | EMPTY with (6): 18 loud |

**The object, the slot, the end**

| rule | answered by | cell |
|---|---|---|
| `METHCALL0 indirob`, a class | D1 and D2, with two argument ends | DOUBLE |
| a scalar or a block as the object | a ruling (`ns-indirect-object-scalar`) | 274 loud: not a hole, listed |
| what cannot start a term ends the arguments: `new C OP`, `c ? new C : x`, `f { } OP` | nobody | **EMPTY** (7): 19 silent, 175 loud |
| the handle as `$x`, a block | D4, D5 | DOUBLE, equal |
| the comparator as `$x`, a word, a block | D6, D7 | DOUBLE; `sort $x, LIST` asked at run time: 6 silent |
| the program as a block | D8, D9 | DOUBLE, equal |
| handle or comparator as `$$x`, `${ }` | nobody | **EMPTY** (8): 44 loud (#5622) |
| the program as any scalar | nobody | **EMPTY** (9): 16 loud (#5621) |
| a word nobody declared, `print Foo "x"`: a handle when a term follows | `Pl::Bareword`, slot `print`, says not-known | 91 loud.  A row of ITS table, not of this one |

Nine EMPTY, nine DOUBLE (chain 4, cast 1, object and slots 4; the block's 16 readers agree and are not counted as double).  The six other silent cells are `print GG || 5`, `sort(f (1))` and the like: one each, not looked into.

**How often the held programs write them** (text search over 11,090 distinct files: the CPAN boards, the samples, the Rosetta corpus, `lib/`, `everyday/`):
`$$x ** ` 1 file (Math-BigInt's `t/Math/BigInt/Scalar.pm` 173, `$$x ** $$y`); `f { } ||` 3 files (`Plack::Test::Suite` line 17, a Type-Tiny test, a Test-Fatal example); `&$c->` 2 (one real: List::Gen
1650); `->*{NAME}` 3; `$#{ }++`, `$$$x++`, `&$$c(`, `@$x[i]->`, `system $p LIST`, `sort $$r`, `new C ? :`, `new C || x` 0.  So the cluster is mostly rare by measurement,
and two of its holes are ordinary by the definition of `supported-subset.md`.

## 3. What the two existing instruments see

**The parse comparer** (s556p3: PCL's parentheses written into the source, both deparsed).  It was run on the seven-table files and on one file with the reproducer of each open task:

| | cells | seen (differs, or perl refuses PCL's grouping) | compared EQUAL |
|---|---|---|---|
| silent in tables 1, 2, 4, 5, 6 | 140 | 29 | **111** |
| loud in the same | 788 | 232 | 556 |
| equal in the same | 2,523 | 52 (false alarms) | 2,471 |

Of the 29 seen, 28 are refusals (`$($r ** 2)` is no Perl).  The published run counted refusals apart and had none in its 200 held files; repeated here on -206 it gives one
difference, which is Deparse's, and no refusal.

| the 26 open tasks of the cluster | ids |
|---|---|
| never reached: the statement is dropped (12) | 938 1454 1826 1877 1952 2096 3838 5621 5622 6601 7521, and the loud half of 8053 |
| grouped wrongly, compared equal (6) | 404 1692 5700 7781 8202 8054 (its text is in a string eval); and the silent half of 8053 |
| seen (2) | 6309 5290 |
| not a grouping (4) | 191 (ruled) 7575 8600 8665 |
| the reproducer equals perl today (2): to be closed by the reviewing session | 671 3325 |

Why it is blind: it takes the nesting of a postfix chain from the source text, and it has no place in the file for a token PCL made up.  So **a term reducer is not measured by the comparer
but by cells that run**.  The seven tables are the instrument of this plan; step 1 makes them a table of `tools/closed-set/`.

**The drop census** (17 files, 78 drops; texts by `tools/drop-harvest.pl`, which finds all 78 again):

| question | rows | which |
|---|---|---|
| (a) chain | 0 | |
| (b) cast run | 0 | |
| (c) block | 7 | `t/op/lex.t` 99; `t/op/goto.t` 832 834 836; `t/comp/parser.t` 432 733 733 (764 is probably an eighth) |
| (d) object, slot | 4 | `method.t` 72 and `ref.t` 335, in both populations: ruled |
| other | 67 | 43 assign to an lvalue sub, 20 unknown `\N{}` names, 4 single |

The census counts perl's own tests, and they do not write the shapes of (a) and (b).

## 4. The functions

### 4a. What a cast is

`op_info` answers 93 for a cast, above `**` and `++` `--`, except for `\`, which IS an operator (perly.y REFGEN).  That alone is step 1.  The end state is that a cast never reaches the
precedence loop: `_term` has reduced it.

### 4b. `_term(\@e, $i, $limit) -> ($node, $next)`

The walker and the reducer in one pass.  `_term_extent` walks and then `_reduce_term` parses the same tokens again, where A8 walks them a second time with other predicates: that is where A4, A5 and A8 differ.

    _term:   run   = _cast_run($e, $i)            # every cast but `\`, outermost first
             base  = _indirob or a primary         # name, number, literal, ( ), [ ], word( ), word ->
             loop:   step = %POSTFIX row for the next tokens; none: stop
                     node = row's builder(node, tokens)

    %POSTFIX:  step           arrow     after                 builder
               [ ] { }        elidable  subscripted, name     elem / elem_ref
               ( )            elidable  subscripted           call_ref
               ( )[ ]         none      list, qw              list slice
               word  scalar   needed    any term              method, with an optional ( )
               $* @* %* &* ** $#*       any term              deref
               @[ ] @{ } %[ ] %{ }      any term              slice
               *{NAME}        needed    any term              glob slot      (new: #1877)
               {NAME}         none      glob                  glob slot

A cast binds to the base before the loop, with one exception that perl has too: the LAST cast is the access kind of an arrowless subscript (`$$r[0]` is `${$r}[0]`, `@$r[0,1]` a slice).
After a slice the loop goes on: perl takes the slice's last element for a following `->`.  An arrow with no row **dies**, as A8 does today.

**What leaves:** A1, A2, A4 to A9, B1 to B6 and the arrow loop.  **What stays in `handle_subcalls`:** a WORD as head of a list operator, its arguments, its block.  **What does not move:** the emission node types, which the place design reads.

### 4c. `_block_value($block, $slot)`

One statement and no `;`, or a hash constructor where the slot allows one: today's nodes, unchanged (so the emission does not move).  Anything else: `_embedded_block($block, 'do')`, the
lambda form with `block_arg` that `do { }` uses, called.  `_lower_block` handles pragma, label, declaration and `if` already.  One caller is the cast, the others are the slots of 4d.  The 16 hand unwraps ask it.

**The breaking case**: `${ no strict; ... }` and `@{ my $x = ...; $x }` open a scope; a cast block that is an lvalue (`${ S; \$x } = 1`, `push @{ S; $r }, 1`) needs the value of the block as a
reference, once.  The lambda gives exactly that, since the deref is outside it.

### 4d. `_indirob($e, $k, $site)` and `_call_args_end($e, $k)`

`_indirob` reads `word | scalar | block` at `$k` and says `{kind, end}` or nothing.  Sites: `handle`, `comparator`, `program`, `object`, `cast`.  It owns no knowledge of names:

- a word: `Pl::Bareword::kind(name, slot, site)`, and for an object `_head_word_calls_sub`, which asks the same;
- a scalar: the token run `$`... name or block (`_cast_run`), and then toke.c's test (5469-5531) of what follows, `_is_print_term_start`, for `handle`, `comparator`, `program`; for `object` the ruling;
- a block: `_block_value`.

`_call_args_end`: a list `( )` is all of them; nothing, or an operator that cannot start a term, means no arguments; else `_listop_arg_ceiling`.  **Built**: 14 lines, which replace 36 in D1, D2 and D11.

## 5. The order

Each step is two commits: (a) the move, with `corpus-diff` and `emission-ab lib/**/*.pm` IDENTICAL; (b) the change.  In step 1 (a) is empty: the two lines depend on each other.

| step | askers gone | lines | closes by construction | cells to equal | census rows |
|---|---|---|---|---|---|
| **1** the cast is part of the term | B7 B10 | -20 | **#9070 (ordinary, silent)** #8202 #7571 | 39 | 0 |
| **2** the end of a call's arguments | the ends of D1 D2 D11 | -22 | #8053 #6309 #3838, the ordinary loud `f { } OP` (no task of its own) | 190 | 0 |
| **3** the cast run has one reader | B2 B3 B6 B8 | about -60 | #5700 #7781 #7521 #6601 | 156 | 0 |
| **4** the block | C1 C2 | about -60 | #1952, #2096 first half, #938 member 2 | 184 | 7 |
| **5** the slot | D4 to D10 | about -250 | #5621 #5622 | 66 | 0 |
| **6** the chain as a table | A1 A2 A4 to A9 B1 B4 B5 | about -500 | #1877 #1454 #8233 | 91 | 0 |

The line numbers of 3 to 6 are estimates from the spans of section 1.  Together: 13 open tasks of the cluster (1454 1877 1952 3838 5621 5622 5700 6309 6601 7521 7781 8053 8202) and half of 2096, and
#9070 #7571 #8233 beside it.

**Is a batch here worth it?**  Steps 1 and 2 are: they are small, they close the two ordinary holes, and both are already written.  Step 3 is half written.  Steps 4 to 6 close rare, loud things; their gain is that the
next hole cannot open, and step 6 is the one that could regress.  My recommendation: cut 1, 2 and 3 as ONE batch now; 4 and 5 as a second; decide 6 after the place design's step 1, which reads the same nodes.

### 5a. Step 1, as a brief

**BUILT, s557n** (v2-26350).  As written, except: `_is_prefix_op_token` lost its Cast line too (#463 item 2: a cast is no operator any more).  **Only `++` and `--` of #7571 are cured**: `chomp`, `chop`, a
foreach alias and an `@_` alias of `$$$r` still change a copy, in the prototype tree as well; item 3's claim was wrong.  Their emission hands over the VALUE of the inner cast, a place question (`docs/place-lowering-design-s557.md` step 5).

1. Delete `Pl/ExprToCL.pm` 5077-5096 (B10): the nesting it repairs no longer arises.
2. `op_info`, line 5042: `prec => ($op->content eq '\\' ? 90 : 93)`.  The comment says why: perly.y 1638-1664, a cast and its `indirob` are a term.
3. Guard rows, in a new small file: `$$r ** 2`, `${$r} ** 2`, `-$$r ** 2`, `!$$r ** 2`, `$$r ** 2 ** 0`, `@$a ** 2`, `$#$a ** 2`, `&$c ** 3`, `$#{$a}++`, `$#$a--`, `$$$q++`, `${$$q}--`, `chomp $$$q`, `for ($$$q) { .= }`, `f($$$q)` with a writing callee.
   All equal perl in the scratch tree and wrong on the base.
4. Inverses, equal on both: `\$$r`, `\@$a`, `- -$$r`, `2 ** -$$r`, `++$$r`, `$$r--`, `$$h{k} ** 2`, `-e $$r`, `~$$r`.
5. The "Left:" sentence of `ns-triple-deref` (`docs/not-supported.md`) loses #7571 in the same commit; `docs/ir-spec.md` needs nothing, no form is new.
6. The seven tables become one table of `tools/closed-set/` (`term`), recorded on the base first, so every later step is measured by it.

**What moves and is right**: `$$r++` now takes the lvalue path like `$$r += 1`.  So under strict refs `my $s = "x"; $$s++` dies as in perl (today it lives, in silence), and `${$_[0]}++` on a missing element works (today it dies with a Lisp backtrace).
The cost is the strict check on that one form; not measured.

Bar: `corpus-diff` shows `do.t`, `join.t` and `or.t`, one `++` / `--` through a reference each (`:strict-lv`, `p-aref-box`), and nothing else; generation bump and the three artifacts; the sweep.

### 5b. Step 2

**BUILT, s557n.**  Two heads, `object` and `block`: an object's `( )` is the whole list, behind a block it is the first argument (`f { } (1, 2), 3`).  `*` `%` `&` `<` `<<` `/` `//` keep the drop at ALL three places, not behind `(&;@)` alone: perl reads `new C * 2` as
the glob `*2` too, and refuses `f { } * 2` under `(&)`.

`_call_args_end` as in 4d, in three places.  **The breaking case, found by the cells**: after `f { ... }` with a prototype that takes more, `* 2` is `*main::2` and `% 2` a hash (toke.c: XTERM after the block).  Today that is a dropped statement;
with the prototype's `_is_binary_only_op` it becomes a silent multiplication (4 cells).  So for a `(&;@)` head `*` `%` `&` `<` must stay as they are (a drop) until PPI lexes them as a term; for `(&)` they are operators and right.
The general list operator has the same predicate and keeps its answer.  Second case: `new C - 1` has arguments (`-1`), and the cells confirm the predicate says so.

### 5c. Step 3

**BUILT, s557n.**  Every arrow arm asks the one predicate, now with `$` `*` `&`; the `$glob_too` switch is gone (`*$g->autoflush` is a method of the glob: right now, wrong before).  The `&` arm uses `_dynamic_method_end` for its callee.  `& name` is made one
Symbol in `Pl::Parser::_canonical_spaced_symbols`, which both document entries pass, and not in `PExpr.pm`: `_passes_args_on`, the backslash, `defined` and the statement router all read the token.

`_all_arrow_deref_casts` also takes `&` (one line, built: 112 cells), the method arms ask it too (`&$c->m`, 12 loud cells left by the prototype), the arm at 3538 takes a cast run where it takes one scalar, and `& name` is the token pair made one.
**The breaking case**: `&$c->(1)` passes the live `@_` to `&$c`; `Parser2::_passes_args_on` already says so, so the licence side is right.  `*$o->m` must still die.

### 5d. Steps 4, 5, 6: what would break

- **4**: `{ %$x }`, `{ foo => 1 }`, `+{`, `{;` under `map`: the hash question stays C3's and is asked before.  `@{shift}`, `${ name }`, `@{^CAPTURE}` are names, not blocks.  `${\ ... }` and `@{[ ... ]}` are the hot forms: one statement, emission unchanged.
- **5**: `print $x -1` and `print $x - 1`; `print {$ok ? *STDOUT : *STDERR} ...`; `sort $sub @l` against `sort $x, $y`; `sort f @l` against `sort f(@l)`; `system { $p } @a`.  The static limits (`docs/static-parse-limits-review-s512.md`): a sub defined
  at run time is not known at the slot; the detector (#2610) announces it, and the function must not guess in its place.
- **6**: `$h{x}(1)` against `$x (1)`; `"$x->[0]"` is `InterpScan`'s, which builds tokens and comes back through the same function; `$x->method {`; `$x->@*` beside `$x->@ *y`.  `_fold_terms` skips a Block after a word on purpose (an argument, not a subscript).

**Step 4 BUILT, s557r** (v2-26625).  What differed: (1) one statement WITH a `;` keeps today's nodes too (`@{ $r; }`), else `push @{ $q{x}; }, 1` would lose the place.  (2) The many-statement block is the nodes of `do BLOCK`, not only its
lambda, so Place, the context pass and the emitter needed nothing new, save one thing the design did not see: perl's `doref()` walks INTO the block, so `push @{ S; $h{k} }, 1` creates `$h{k}` (`ExprToCL::_do_deref_base`; it cures
`push @{ +do { $h{k} } }, 1`, silent before).  (3) The readers outside PExpr had to ask too: a string, a pattern, the `local` targets (`Pl::Stmt::cast_block_parts`), and the `delete local ${ E }{k}` they share.  (4) The `;` of `${; ... }` was deleted by a
pre-pass that rewrote a lone word behind it into a call; it stays now, and the rewrite is gone.  (5) Three census rows of `goto.t` also needed `study ++X`.  A word before a block of several statements (`nosuch { S; E }`) is refused, as before: perl's indirect object.

**Step 5 BUILT, s557r.**  `_indirob` returns `{kind, toks, end}` for the sites `handle`, `comparator`, `program`.  The object keeps its two pre-passes, which share `_head_word_calls_sub` and `_call_args_end` since step 2, and `SUPER::m { }` is a LIST of the block
(`_block_list`), no slot.  The parenthesised print no longer prunes its handle out of the source tree and puts it back.  **The breaking case the design did not have**: behind `$$x` or `${ E }` perl's lexer has lost the list operator (`PL_oldoldbufptr`), so a glued sign is binary.

### 5e. The guard, `Pl/t/term-one-reader-01.t`

Model: `Pl/t/bareword-one-answerer-01.t`.  Each step lowers a count and nothing raises it.  Code lines of `Pl/PExpr.pm` on this commit that:

**BUILT, s557n**, with the counts measured after step 3: a test for `PPI::Token::Cast` 34, not 3: the other 31 are A3-A5, B4-B6 and B9, which steps 1 to 3 do not touch (steps 4 to 6 do).  `xor` as an end 3.  **s557r**: after step 4 one place takes a statement off a group (`_brace_tokens`), from 17; `PPI::Token::Cast` stays 34; after step 5 the slots have one reader.  The `{kind, end}` half waits for step 6, when there is such a table.

| count | now | after |
|---|---|---|
| test for `PPI::Token::Cast` | 37 | 3 after step 3 |
| ask `is_arrow_op` or compare with `'->'` | 26 | the table, after 6 |
| look for `xor` as the end of something | 5 | 2 after step 2 |
| unwrap "one `PPI::Statement`" | 20 | 4 after step 4 (the paren lists) |
| ask `_is_print_term_start` / read a slot's word themselves (s557r) | 4 / 4 | 3 / 3 after step 5 |

Part 1 of the guard is the answers: a token run to `{kind, end}`, and a made-up kind dies naming itself.

### 5f. The prototypes (`~/pcl-agent-scratch/s557/s557f-prototype/`)

| tree | change | cells made equal | made worse |
|---|---|---|---|
| `tree` | step 1: one number | 39 | 0 |
| `tree2` | + `&` in `_all_arrow_deref_casts`: one line | + 112 | 0 |
| `tree3` | + `_call_args_end` in three places: 36 lines out, 14 in | + 190 (and 56 more where perl dies and PCL now dies with the same words) | 4, the breaking case of 5b |

Emission over `perl-tests/*.t`, `lib/`, `everyday/` and the Rosetta programs that hold a cast (582 files, 9.5 MB): **579 identical in all three trees**; the other three are those of step 1, the same in all three.  So
steps 2 and 3 move nothing in the corpus.  With B10 deleted (`tree1b`) five files, those three among them, come out as with it.

## 6. What it does not close, and what is not measured

- **Open tasks of the cluster that stay**: 191 1826 938 (its other members) 8665 (ruled or a pool); 8054 (package facts of a string eval: `Pl::Bareword`); 404 (filetests stack through parentheses: a rule of the filetest operator); 1692 (`=~` over a ternary);
  5290 (a negated word); 7575 (`goto` with a slice); 8600 (an arity row); 2096's second half (`"${$}"`, InterpScan).
- **Found and not filed** (rare): `${*GO}->add(3)` and `$g->**->$*->add(3)` lose the method's arguments in silence (8 cells).  The emission is right, `(p-method-call (p-cast-$ (p-make-typeglob ...)) "add" 3)`; the fault is at run time.
  `sort $c, 9` with a code reference as first ELEMENT takes it for the comparator (`%p-sort-classic`, decided at run time).
- **Not measured**: speed of the compiler and of the generated code (steps 1 to 3 change no form that was right); the cell tables with `my` variables (they use globals, so the raw-slot paths are not crossed) or under `strict`; three chain steps and more; the cells
  inside a string; the gate and the sweep on the prototypes, and no everyday run; the reach counts are a text search, which misses a shape split over lines.
- **What would make it fail**: step 6 without the place design's node list beside it; a step that leaves its old asker as a fallback; a new word list in `_indirob`.
