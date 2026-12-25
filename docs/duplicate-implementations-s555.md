# One question, several answers -- the sweep for second implementations (s555v)

A STUDY: no code changed.  Read at commit `a424a2f23` (2026-12-25, generation
v2-22800; three fix batches were editing
`Pl/PExpr.pm`, `Pl/InterpScan.pm`, `Pl/VarAnnotator.pm`, `Pl/Parser2.pm` and the
glob macros the same night, so a line number may have moved).

**The question asked:** where does the compiler (`Pl/**`) or the shipped runtime
(`cl/*.lisp`), or a `lib/` shim that re-implements either, answer THE SAME
QUESTION in more than one piece of code, and have the answers drifted apart?
Two kinds of evidence: the TEXTUAL half (copied code, section 1) and the
QUESTION half (different code, same question, sections 2-5).  The second half is
where the wrong answers are.

## 1. The textual half: `tools/dup-census.pl`

31 files (`Pl/*.pm`, `Pl/PExpr/*.pm`, the runtime, `pcl-test.lisp`,
`pcl-xs.lisp`, `build-exe`): **229 runs (14 exact, 215 of the same shape), 1,738
deletable lines (114 exact, 1,624 shape)**.  By file: `Parser.pm` 663, runtime
271, `PExpr.pm` 252, `ExprToCL.pm` 198, `Parser2.pm` 175, `PPIBugs.pm` 35,
`InterpScan.pm` 25.  The generated `cl/pcl-pack.lisp` is left out (its source
`cl/pack-impl.pl`: 20 runs, 174 lines; a port of perl's template walk, leave).

The twenty largest families, by deletable lines:

| # | lines | where | verdict |
|---|---|---|---|
| 1 | ~63 | `Parser.pm` `_process_block` 4966/5165, `_process_block_in_tail_context` 4948, `_process_scheduled_block` 9346, `parse_block_to_cl_string` 5554: the v1 text-block trailer | leave: a closing helper saves 21 lines, the whole functions go with the v1 seam (`codegen-review-s526.md` C2) |
| 2 | ~55 | `Parser.pm` `_process_expression_statement` 2750, `_process_variable_statement` 2920, `_process_tail_stmt` 4706/4763: the v1 prologue | leave: goes with the seam |
| 3 | ~32 | `PExpr.pm` `_block_is_hash_constructor` 3005, `_block_is_empty` 3021, `_block_caret_name` 3117, `_block_word_subscript` 3140, `_block_sole_bareword` 3166, `_block_sole_digits` 3181; `Parser.pm` 5689: "the only statement of this brace" | **extract: ~25 lines**, one `sole_statement_children` (#7670 (c)) |
| 4 | ~30 | `qw` tables in `CLForm`, `ExprToCL` | boilerplate, leave |
| 5 | ~26 | `=>` tables, `StringInterpolation` node building | boilerplate, leave |
| 6 | ~25 | `PExpr.pm`, the same brace unwrap in its other spelling | with row 3 |
| 7 | ~24 | v1 parenthesis closers | boilerplate, leave |
| 8 | ~22 | `PExpr.pm` `parse` 1309/1317/1337: the key/value dereference tests | shared upstream point: the postfix chain as data (#7670 (a)) |
| 9 | ~22 | `PExpr.pm` `handle_subcalls` 3802/4014/4100, 3728/3809, 4210/4754: the block operand | shared upstream point (#7670 (c)) |
| 10 | ~20 | v1 `_process_if_statement` / `_process_if_tail` | leave: seam |
| 11 | ~18 | `ExprToCL.pm` `gen_funcall_form` 3763/3781/3816: `exists` / `defined` of `&name` | extract: ~10 lines |
| 12 | ~18 | `PPIBugs.pm` registry rows | data, leave |
| 13 | ~17 | `ExprToCL.pm` 3475/3507, `gen_methodcall_form` 4645: "the argument is a call with one child" | extract: ~12 lines |
| 14 | 16 | runtime 13578/13589/13600: `p-setf`'s nested element arms | shared upstream point: the place table (#7072) |
| 15 | ~15 | argument unpacking | boilerplate, leave |
| 16 | ~15 | v1 `(block nil (tagbody :redo` openers | leave: seam |
| 17 | 15 exact | `PExpr.pm` `extract_declarations` 579/681 | **extract: 15 lines**, inside the function |
| 18 | ~14 | argument unpacking | boilerplate, leave |
| 19 | 14 exact | runtime `%p-local-array-elem-plain` 42899, `%p-local-array-elem-init-plain` 42936 | **extract: 14 lines** (the hash twin already is functions, 42649-42714); HAS DRIFTED, row 14 of the ranked table |
| 20 | 13 exact | `Parser.pm` `parse_hash_block_to_cl_string` 5691, `parse_hash_block_to_cl_form` 5718 | **extract: 13 lines** |

Just below: `p-list-=` 13163/13200 (12); `Parser2.pm` `_args_elem_written` 15981
and `_nodes_write_var` 16104 (12, the same question, section 4 row 1);
`_walk_module_prototypes` / `_walk_file_prototypes` (11).

**What the textual half says: about 100 lines are worth extracting; 600 leave by
themselves with the v1 seam.**  The census cannot see the expensive kind: only
two of the drifted questions below (rows 1 and 14) show up in it at all.

**No caller found in `Pl/`, `cl/`, `tools/` or `Pl/t`** (by a search for the
name): `Binder::has_string_eval` 427, `DataForm::island_count` / `form_count` 162,
`PPIExpect::_bare` 1506, `Parser::use_constant_names` 11123 /
`_find_symbols_and_undefs_in_list` 5864, `Stmt::node_mentions_goto` 612.  Called
by tests only: `PExpr::debug_dump_tree` 6144 / `get_nodes` 6180,
`Parser::use_constant_pairs` 11290, `Stmt::standalone_label` 591.

## 2. The question list

Source: **a** = a "Fix once" line of `docs/task-mechanisms.md`; **b** = one of
perl's own single answerers; **c** = names in the code (`_is_*`, `*-p`, twins).

**Compiler**

| id | question | source |
|---|---|---|
| C1 | which tokens interpolate, and what is their text | a, c |
| C2 | where an interpolated name and its subscripts end (`S_scan_ident`, `S_intuit_more`) | a, b |
| C3 | is this `{` a block or a hash (`yyl_leftcurly`) | b, c |
| C4 | the sole content of a block | c |
| C5 | is this word an indirect object (`S_intuit_method`) | b |
| C6 | what is this bareword | a, c |
| C7 | does the previous token end a term (`PL_expect`) | a, b |
| C8 | which package / pragma / feature is in force here | c |
| C10 | the assignment operators; the low-precedence operators; is there one below the assignment | c |
| C11 | is this place written, may this operand write its argument (`op_lvalue`) | a, b |
| C12 | does this dereference vivify | b, c |
| C13 | is this node one scalar or a list (`scalar` / `list`) | a, b |
| C14 | the constant string value of a literal token | c |
| C15 | is this word quoted here (`{word}`, `word =>`) | b, c |
| C16 | what does this string escape decode to; `\U \L \Q` | b, c |
| C18 | quote delimiters and modifier letters | c |
| C19 | perl name to CL symbol; the names forced into main (`gv_fetch*`) | a, b |
| C20 | is this a magic / punctuation variable | a, c |
| C22 | which names does a statement declare; which does a closure capture | a |
| C24 | the parts of a signature; the prototype of a sub | a, c |
| C26 | what does this `use` line import; which file does a module name mean | a |
| C27 | statement modifier keywords; loop keywords | c |
| C29 | is this a string eval | c |
| C31 | the shape of a sort comparator; is this a range | c |
| C33 | the items of a comma list; a parenthesis with one thing in it | c |
| C39 | a perl version number | c |
| C41 | does this code write match state | c |
| C45 | is this name a builtin, and with how many arguments (keyword class table) | b, c |
| C46 | does this sub look at `@_` | c |

**Runtime**

| id | question | source |
|---|---|---|
| R1 | truth (`SvTRUE`) | b |
| R2 | the number in a string (`grok_number`, `sv_2nv`, `looks_like_number`) | b |
| R3 | the string of a value (`sv_2pv`) | b |
| R4 | compare two values | b |
| R5 | is this a handle, which handle (`sv_2io`) | a, b |
| R6 | the method a name means (`gv_fetchmeth*`); the overload handler | a, b |
| R7 | the ancestors of a class, in order (MRO) | a, b |
| R8 | what kind of thing does this reference point at (`ref`, `reftype`, the text) | a, b |
| R9 | is this value defined | b |
| R10 | does this sub exist, has it a body | a, c |
| R11 | the code a value means (`sv_2cv`) | b |
| R12 | copy a scalar (`sv_setsv`) | b |
| R13 | flatten an argument list | a, c |
| R15 | the array index a subscript means | c |
| R16 | the entries of a hash (marker hashes) | a |
| R18 | what a builtin answers on failure | a |
| R19 | is this character white space | b, c |
| R20 | does this command need a shell; make a child | a |
| R22 | decode UTF-8; is this string wide (the UTF-8 flag) | a, b |
| R24 | errno names and numbers | c |
| R25 | parse and compare versions | c |
| R28 | package name conversion | a |
| R29 | the slots of a glob | a |
| R32 | build and raise a die / warn message | a |
| R33 | a `lib/` shim's own copy of a runtime answer | brief |
| R34 | the test layer's comparisons | a |

**The closed set of value kinds.**  The runtime tests a value's kind with
`p-box-p` 408 times, `stringp` 352, `vectorp` 200, `hash-table-p` 128,
`p-typeglob-p` 93, `symbolp` 87, `numberp` 79, `functionp` 66, `streamp` 36; 12
`typecase` / `etypecase`; **53 definitions dispatch over five or more kinds, 19
over seven or more.**  See section 6.

## 3. How the answerers were compared

By reading, and by about 100 small programs run beside perl 5.40.3
(`scratch/s555v/b*.txt` in the batch's worktree; the runner writes a case, runs
it with perl and with `./runpcl`, prints SAME or DIFF).  A wrong answer already
in the task store is named by its number and not filed again.  "DRIFTED" means
two answerers give different answers to the same input, shown by a probe or by
the text of the two (the row says which).

**The tally: 55 questions.  17 have one answerer** or several that agree by
construction (section 7); **6 were not compared** (section 8, "Not read"); **32 have
several answerers: 4 agree** (C2, C8, R12, R24), **28 have drifted** -- 14 shown by a
probe here, 10 known from an open or design task, 4 only in the text (no wrong
answer found).

## 4. The ranked table

Rank = open tasks the split causes, then the silent-wrong risk, then the size.
Sites are counted here and listed in the appendix (section 8).  Size: S = one
function and its callers, M = a batch, L = a design.

| # | question | perl's answerer | sites | verdict | open tasks from the split | size | design task |
|---|---|---|---|---|---|---|---|
| 1 | C11 is this place written; may this operand write its argument | `op_lvalue` | 11 compile, 5 runtime | **DRIFTED** (probes: a list-assignment target `($_[0], $_[1]) = ...`, a foreach / `map` list in a closure, 4-argument `substr` and `\($x)` in a closure, `&#124;.=` on `$_[0]`: each known to one walker and unknown to another) | #7303 #7621 #7620 #7640 #7100 #209 #7095 #7097 #967 #7811 #7812 | M for the compiler's verdict, L whole | #7072 (the lowering; the VERDICT half is not in it) |
| 1a | C46 does this sub look at `@_` | the frame always has it | 2: `_body_observes_args`, `_sub_writes_args` | **DRIFTED, and wrong in ORDINARY code** (probe: `$#_` is -1 after `my ($x) = @_`, a trailing `&name` passes nothing; the second walker reads tokens and sees the call) | #7820 | **S**: fix now | none |
| 2 | R5 is this a handle, which one | `sv_2io` | 12 | **DRIFTED** (known rows) | #5802 #3674 #1453 #2611 #1434 #3181 #7524 #7523 #1819 | L | #5802 |
| 3 | R7 / R6 the ancestors of a class in order; the method and overload lookup | `mro_get_linear_isa`, `gv_fetchmeth` | 8 walks | **DRIFTED** (probes: the overload walk is breadth-first; no method, `can`, AUTOLOAD or DESTROY walk reads `use mro 'c3'`, only `mro::get_linear_isa` does; class names compare without letter case in `isa`, and so do the reserved method names) | #4522 #3631 #581 #1738 #6840 #4865 #7822 | M | none |
| 4 | R13 flatten an argument list | the list is on the stack already | 14 | **DRIFTED** (probe: a hash among an array slice's subscripts; `flatten-list-elements` and `%p-flatten-slice-args` do not know a hash, `%p-utime-spread-p` alone knows a Lisp list) | #7104 #5812 #5620 #7814 | M | #7672 (named there, not designed) |
| 5 | C6 what is this bareword | `S_intuit_*`, `gv_fetch*` | 8 compile, 2 runtime | DRIFTED (the s553 reading) | the cluster `bareword-resolution` | L | #7073 |
| 6 | C13 is this node one scalar or a list | `op_contextualize` | 11 | **DRIFTED** (probes: `\(my ($p, $q))`, `\(f())`, `\(COND ? @a : 0)`, `\((@a), 1)`, `\(@{[...]})` make ONE reference where perl makes one per element) | #1290 #6664 #258 #4783 #7813 | M | none |
| 7 | C22 which names a statement declares, which a closure captures | the pad | the seven rename families | DRIFTED (known) | the cluster `lexical-cell-identity` | L | #7302 |
| 8 | C26 what a `use` line imports | run it | 5 doors | DRIFTED (known) | the cluster `static-import-facts` | L | #7300 |
| 9 | R18 what a builtin answers on failure | `pp_*` through one macro | per builtin | DRIFTED (known) | #632 #1845 #3322 #5760 #5810 | L | #7672 |
| 10 | R16 the entries of a hash (`%ENV`, `%INC`, `%SIG`, `%!`) | magic on the element | 61 marker tests, 26 literal marker names | DRIFTED (known) | #7102 #7104 #7405 #2264 #4841 | M | "Fix once" of `marker-hashes` |
| 11 | C5 / C2 / C4 indirect object; the postfix chain; a block in term position | `S_intuit_method`; one grammar | 6 / 2 / 18 | DRIFTED (known). CORRECTED s555y: two of the six indirect-object sites ask perl's question and share one answerer now (`PExpr::_head_word_calls_sub`, #7527); the other four ask their own (a handle, a comparator, a program block, an importable package) | the cluster `operand-grammar` | L | #7670 |
| 12 | R8 what a reference points at | `sv_reftype` | 9 | **DRIFTED** (probes: `reftype(\v1.2)` is SCALAR, `ref` and the text say VSTRING; `${ f() }` goes one level too deep when the referent is itself a reference, `$$x` does not) | #3833 #3674 #1453 #7815 | M | "Fix once" of `referent-kind` |
| 13 | R2 the number in a string | `grok_number` | 7 runtime, 2 shims | **DRIFTED** (probe: `"\r5" + 0`, `"\f5"`, `"\x0b5"` are 0 in arithmetic, a number to `looks_like_number`; four different white-space sets) | #7816 | **S** | none |
| 14 | R15 the array index a subscript means | `av_fetch` | 6 | **DRIFTED** (probe: `local $a[-5]` on one element localizes element 0; by the text a plain store dies as perl does) | #1306 #5765 #7817 | **S** | none |
| 15 | C14 the constant string value of a literal token | the op tree holds the value | 18 | **DRIFTED** (probe: `use parent -norequire, q{Foo}` sets no parent, `use base qq{Foo}` neither; text: the eighteen differ in whether `q{}` / `qq{}` count, whether escapes are decoded, and which characters make a text interpolate) | #7818 | **S** | #7300 partly |
| 16 | C1 which tokens interpolate | `scan_str` + the delimiter | 9 | DRIFTED in the text (only the Binder honours the `'` delimiter of `m'..'`, `qx'..'`; three lists lack `qr` or `<...>`); no wrong answer found | -- | **S** | none |
| 17 | C7 does the previous token end a term | `PL_expect` | 14 (3 for "after `->`") | DRIFTED in the text | the cluster `operand-grammar` | L | "Fix once" of `operand-grammar` |
| 18 | C8 the package / pragma in force here | `PL_curcop` | 7 | agree by answer; the cost is the drift | #6743 | M | #6743 |
| 19 | C15 is this word quoted here | one lookahead | 12 | DRIFTED in the text (two carry the same list of 18 keywords that perl does quote; the keywords agree by probe). The key of a `local` element has a path of its own: probe `local $h{"a", "b"}` makes two keys | #7821 | S | none |
| 20 | R33 the shims' own numeric tests | `SvAMAGIC`, `grok_number` | `Scalar::Util`, `POSIX` 2, runtime | DRIFTED in the text: `looks_like_number` of the shim asks the STRING of an overloaded object | #7816 | S | none |
| 21 | R12 copy a scalar | `sv_setsv` | 10 | **AGREE** on 12 kinds x 21 copy paths (probe `copy-matrix`), one exception: `sort` of one reference | #7814 | L | none; leave |
| 22 | C3 block or hash | `yyl_leftcurly` | 5 + PPI | DRIFTED in the text (`_block_is_hash_constructor` knows only `WORD =>`); no wrong answer found | -- | S | #7670 (c) |
| 23 | R19 is this character white space | `isSPACE` | 41 inline trims, 2 predicates | DRIFTED (row 13 is its visible part) | #7816 | S | none |
| 24 | R20 make a child | `my_popen` / fork + exec | 8 `run-program` sites | DRIFTED (known) | the cluster `signals-processes` | L | #7461 |
| 25 | R10 / R11 does a sub exist; the code a value means | `sv_2cv` | 9 / 9 | DRIFTED on one row: `can` skips a forward-declared sub, `defined` / `exists` / the stash do not; `sort $overloaded` dies where a call works | #1744 #1819 #5620 | M | "Fix once" of `sub-value-model` |
| 26 | R24 errno names and numbers | `errno.h` | 3 tables | agree today by copying | #673 #2065 | S | none |
| 27 | R34 the test layer's comparisons | Perl code | `cl/pcl-test.lisp` | DRIFTED (known) | the cluster `tap-layer` | L | #7671 |

**What the table says.**

1. Eight of the 28 rows already have a design task; the sweep adds nothing to
   them but the site lists.
2. **The largest split without an owner is row 1's VERDICT half.**  "Is this
   variable written here" is asked by a term walk, by a regex over the closure's
   text, by a walker for `$_[N]`, by a walker for a loop variable, and by a
   private copy of the assignment operators.  All the wrong answers of the row
   are the same event: a write form added to one walker and not to the others.
   #7072 describes the lowering; the verdict has to read the same table.
3. Rows 13, 14, 15, 16 and the compile-time half of 1 are small.  They are the
   cheap five (section 5).
4. Row 1a is one regular expression and an ordinary wrong answer: it needs a fix, not
   a unification.
5. Copying a scalar looks like the worst duplicate in the runtime (ten
   functions, each with its own list of kinds) and gives one answer everywhere.
   A split that agrees is not worth a batch.

## 5. The cheap five

Ordered by what they remove.  Each is one batch member, S or a small M; none
waits for a design task.  Umbrella task: **#7810**.

1. **Is this occurrence written** (row 1, compile half).  DONE s555y.
   Stays: one `written_by($symbol, $end)` in `Pl/PExpr/TokenUtils.pm`, answering
   for ANY variable or `$_[N]`: assignment operators from `is_assign_op`, a list
   target, `++`, `=~`, `\` and `\( )`, a foreach / `map` list whose body writes, an argument-writing builtin
   (`arg_writing_builtin`, which knows 4-argument `substr` already).
   Will ask it: `_args_elem_written` 15987, `_nodes_write_var` 16104,
   `_args_array_escapes` 16038, `_implicit_topic_write` 16059,
   `_text_gate_tags` (`VarAnnotator` 575, for a closure body, which has tokens at
   hand); `$ASSIGN_OP_RE` 15937 goes.
   Guard row: one table of write forms x three positions (the sub's own
   `my`, a captured `my`, `$_[0]`) in `Pl/t/raw-slot-arg-01.t`, each compared
   with perl; a form added to one place alone fails two cells.
2. **The ancestors of a class** (row 3).
   Stays: one `%p-linear-isa (class)` -- depth-first, or C3 when the class asked
   for it, `UNIVERSAL` and its parents last -- the list `mro::get_linear_isa`
   already computes.
   Will ask it: `%pcl-isa-ancestry` 45982, `%p-find-overload-mro` 5873,
   `%pcl-find-method-in-chain` 45827, `%pcl-find-autoload-in-isa` 45718, the two
   walks inside `p-method-call` 45363 and the one in `p-super-call`.
   Guard row: a diamond, under DFS and under C3, asked by a call, `can`,
   `AUTOLOAD`, `DESTROY`, `SUPER::`, `""` and `isa`: seven answers, one class
   name.  COST TO MEASURE: the walk stops early today; the list needs a cache
   per class with the generation #4524 proposes.
3. **The number in a string** (rows 13, 20, 23).
   Stays: `parse-perl-number` 5671, with perl's `isSPACE` set as ONE constant
   (`%perl-space-char-p` minus the non-ASCII part) and a second value "all of it
   was a number".
   Will ask it: `looks-like-number` 7477, `%p-range-numeric-string-p` 15410,
   `p-hex` 9456, `p-oct` 9474 (white space only), `Scalar::Util::looks_like_number`
   and `POSIX::strtod` through a `builtin::` name.
   Guard row: 25 strings (every ASCII blank in front and behind, `Inf`, `5e`,
   `.5`, `0 but true`, `1_000`) x (`+ 0`, `==`, `++`, `looks_like_number`,
   `$a[S]`), compared with perl.
4. **The constant string value of a literal token** (row 15, with row 16).  DONE s555y (`literal_value`).
   Stays: one `literal_value($token)` in `TokenUtils.pm`: the decoded text of
   `'..'`, `q`, `".."`, `qq`, the words of `qw` (PPI's `literal`), or undef when
   the text interpolates; it asks `Binder::_interp_texts` (moved beside it)
   whether it does.
   Will ask it: the 18 sites of the appendix; first the five that decide a CLASS
   or a FILE: `_extract_parent_classes` 3969, `_classify_isa_parents` 3778,
   `_include_string_args` 790, `glob_literal_name` 1746, `_process_use_vars`
   11048.
   Guard row: six spellings of one name (`'F'`, `"F"`, `q{F}`, `qq{F}`,
   `qw(F)`, `"F\x6f"`) x (`use parent`, `use base`, `@ISA =`, `use vars`,
   `require`, `*{...} =`).
5. **The index a subscript means, for a write** (row 14).
   Stays: `%p-array-index` 8235 + `%p-non-creatable-index` 8267, as one
   `%p-writable-array-index`.
   Will ask it: `%p-local-array-elem-plain` 42899, `%p-local-array-elem-init-plain`
   42936 (which become one save / restore pair, 14 exact lines less), the
   argument alias `p-aref-argbox` (#1306), `%p-ta-index` 43520.
   Guard row: index -N-1 on an array of N x (`=`, `local`, `local ... =`,
   `f($a[..])` that writes, `\`, `push @{ }`): perl's one message in each.

**How the sweep could be repeated.**  The half that finds text needs no person:
`tools/dup-census.pl` runs in two seconds and says little.  The half that finds
drift was cheap for one reason: a MATRIX -- one question, every way of asking
it down the side, every kind of value across, each cell run beside perl --
finds a split without knowing the code (`copy-matrix` settled ten functions in
one run; the write-form cases found nine wrong ones in two).  So the thing to repeat is the matrix and not the
reading: a ninth table for `tools/closed-set/`, "one question, every asker",
with the ten questions of rows 1, 3, 4, 6, 12, 13, 14, 15, 21, 25 as its rows.  It would
then run with the others, whole once per round, and a new asker costs one line.
Reading is worth repeating only for a name: `grep` for a new `_is_*` or `*-p`
whose question is already in section 2, at the meta review.

## 6. The closed set of value kinds

53 definitions dispatch over five or more kinds of value, 19 over seven or
more.  They fall into four groups, by the question asked:

| question | definitions | could be one? |
|---|---|---|
| what does this value turn into (string, number, truth, bit operand) | `stringify-value` 7091, `box-nv` 6811, `%p-true-p-slow` 7350, `%p-bitwise-kind-of` 15895 | no: one generic per conversion, and each is that already |
| copy it into a cell | `box-set` 5403, `%p-array-store-scalar` 11439, `%p-assign-snapshot` 12547, `%p-map-copy-scalar` 36548, `%p-param-copy` 11369, `p-copy-scalar-arg` 4493 | yes in principle (`%p-container-snapshot` 11540 is the shared tail); they agree, leave |
| what kind is it (`ref`) | `p-ref` 39796, `p-reftype` 39919, `%p-ref-string` 39485, `%p-ref-shaped-p` 39718, `%p-referent-shaped-p` 39321, `%scalar-holds-ref-p` 39304, `%p-ref-payload-p` 17420, `%p-copy-referent-kind` 6433, `%p-glob-rhs-slot-kind` 41098, `%p-tie-key` 43546 | **yes: one `%p-kind-of` returning a keyword.**  Five of the ten are predicates over the same list with one or two members different (`%p-ref-shaped-p` has streams, `%p-referent-shaped-p` has not; `%p-ref-payload-p` has no glob, regexp or box) |
| undefine, die, scalar(), cast | `p-undef` 7307, `p-die` 22075, `p-scalar` 44082, `p-cast-$` 39017, `%p-glob-assign-slots` 41165, `p-method-call` 45363 | no: each does something different per kind |

The smallest closed question is asked most: "is this a Perl array", `(and
(vectorp x) (not (stringp x)))`, is written out in full on 140 lines of 112
definitions beside the function that says it (`%p-spread-vector-p` 36488).  They
agree, and a compiler does not mind; a reader does.

## 7. SINGLE questions: one answerer, or several that agree by construction

R1 truth (`p-true-p` and its slow arm); R3 the string of a value (`to-string` ->
`stringify-value`; the reference text is `%p-ref-string` for both `""` and
`overload::StrVal`); R4 comparison and sort order (`p-str-cmp`, `p-<=>`; the
sort's fast arms agree with them on the probed rows); R9 defined
(`%pcl-definedp`); R22 the UTF-8 decoders (four, each with a stated use: strict
scan, one character of a buffer, octets of a string, `utf8::decode`; the probes
agree) and the wide-character tests (four, differing in the message only); R25
version compare (`%p-version-parts` for modules, `%p-parse-require-version` for
perl itself; the version probe agrees in every cell); R27 the overload conversion entry
(`%p-conversion-value`); R28 package names (`perl-pkg-to-cl-pkg-name` and its
inverse, 21 callers); C10 the operator lists (one table in `TokenUtils`; the
exception is `$ASSIGN_OP_RE`, row 1); C16 string escapes (one table,
`_decode_escape`; `tr`, `qq` and `s///` ask it; `%p-esc-decode` reads PCL's own
notation, another question); C24 signature parts (one split since #7540) and
prototypes (`Environment::get_prototype`); C27 modifier keywords (`Config` 268;
`Parser2` 3663 is a copy that agrees); C29 string eval (`is_string_eval_word`;
`Binder` 408 and `Parser2` 7057 are shorter copies reached only for words
already selected); C31 the range split (one, `VarAnnotator` 1227); C39 perl's
version number in the compiler (two readings, 5.012 / v5.12 / 5.10.1 agree); C41
match state (three questions with three answers: does the block's TEXT match,
does a lowered form write, has the statement a `/g`); C45 the keyword class
(`Config::keyword_class`); C12 (three questions, appendix).
`%CTX_MACRO` (`CLForm` 46) is one table.

## 8. Appendix: the sites

Line numbers at `a424a2f23`.  P = `Pl/Parser.pm`, P2 = `Pl/Parser2.pm`, PX =
`Pl/PExpr.pm`, EC = `Pl/ExprToCL.pm`, VA = `Pl/VarAnnotator.pm`, SI =
`Pl/PExpr/StringInterpolation.pm`, TU = `Pl/PExpr/TokenUtils.pm`, PE =
`Pl/PPIExpect.pm`, RT = `cl/pcl-runtime.lisp`.

- **C1**: `Binder::_interp_texts` 680 (the best one); P2 `_interp_token_candidate`
  5119, `_fix_interp_token` 5164, `_interp_token_text` 10548,
  `_local_rhs_reads_operand` 8499, `_token_inert_before_local` 8559; P
  `_vars_referenced_in_closures` 5889; VA `_tw_region_facts` 1252, `_tw_walk` 1934.
- **C2**: `InterpScan::scan_one`; beside it a regular expression reads names in
  text at P 5945, P2 6177 (`_eval_operand_may_name`), 8517, 16986, 18274, P 9453,
  VA 575, 1190, 1323, 1358, 1727, `Stmt::text_mentions` 133 (deliberately wide: a
  veto).  #388 holds what is left.
- **C3**: PX `_block_is_hash_constructor` 3005, `_ctor_deref_verdict` 3039,
  `_brace_after_name_is_hash` 6395; PE `_curly_lookahead_is_hash` 796 (the port of
  `yyl_leftcurly`); P2 `_brace_of_map_or_grep` 7161.
- **C7**: P2 `_ends_term` 9723, `_word_is_term` 9594, `_word_in_operator_position`
  6649, `_is_method_name_word` 9658; PX `_is_unary_at` 206, `_is_zero_arg_func` 283,
  `_follows_arrow` 339, `_word_is_method_name` 483, `_is_elided_call_prev` 2887,
  `_is_print_term_start` 5396, `_after_declared_term_word` 7490,
  `_glob_rebuild_position_p` 7636; PE `_word_in_term_position` 1014, `_starts_term`
  1494.
- **C11**: P2 `_args_elem_written` 15987, `_deref_vivifies` 15951,
  `_args_array_escapes` 16038, `_implicit_topic_write` 16059, `_nodes_write_var`
  16104, `$ASSIGN_OP_RE` 15937, `%ARG_VALUE_FN` 15910; VA `arg_writing_builtin` 378,
  `_text_gate_tags` 575, `_ev_foreach_alias_list` 1671, `_tw_mark_magic_lvalue_args`
  2533, `_tw_alias_list_operands` 2563, `_tw_mark_lvalue` 2632; P
  `_magic_lvalue_call_head` 6777, `_foreach_magic_call_elem_p` 6908; EC
  `%MAGIC_LVALUE_BASE` 310; PX `lvalue_context` 6007; RT
  `%p-magic-lvalue-alias-form` 12122, `p-list-=` 13163, `p-setf` 13578,
  `%p-lvalue-builtin-place-p` 14045, `%p-fh-place-form`.
- **C12**: P2 `_deref_vivifies` 15951; EC `_rvalue_form` 2687, `_viv_container_form`
  2698, `_deref_is_rvalue` 5343, `%RVALUE_DEREF_FN` 5332: three questions (does the
  argument count as written; which macro reads; which operator reads), not one.
- **C13**: EC `_is_list_slice_node` 2932, `_push_item_is_scalar` 4274,
  `_ref_operand_is_single` 4317, `_list_operand_is_scalar` 4887,
  `_node_is_definitely_scalar` 6498, `_child_is_list_expr` 6516 (a list of 14
  builtin NAMES), `_is_list_node_for_refgen` 6568, `_is_refgen_spread_node` 6611; P2
  `_scalar_rooted_root` 16387, `_rhs_one_scalar` 17588 (asks EC); PX `lvalue_context`
  6007.
- **C14**: P `_include_string_args` 790, `glob_literal_name` 1746,
  `_classify_isa_parents` 3778, `_extract_parent_classes` 3969, 9034 (`require`),
  `_parse_use_import_list` 11003, `_process_use_vars` 11048, `_use_constant_name`
  11140, `constant_fold_cl` 11303, `eval_literal_text` 11490,
  `_constant_literal_token` 11820; P2 1597, `_const_elem_key` 8526,
  `_static_key` 8627, `_literal_list_decl_pairs` 8715, `_local_literal_key` 17634;
  VA 2844, 2903.
- **C46**: P2 `_body_observes_args` 11319 (a regex over text; asked at 7300, 7380,
  11269, 11339, 11707), `_sub_writes_args` 16157 (tokens).
- **C15**: PX `_fat_comma_quotes_word` 508, `_block_word_subscript` 3139,
  `_array_subscript_word_node` 6802, `_subscript_autoquote_text` 6828; P
  `_token_autoquoted` 984, `_subscript_key_expr` 2555; P2 `brace_name_of` 6291,
  `_topic_raw_interp_ok` 14811, `_local_key_form` 17280; SI
  `_is_braced_word_subscript` 387, `_interp_hash_key` 578; PE
  `_in_subscript_forced_word` 1522.
- **C20**: `ExprToCL::%SPECIAL_VARS` 329 (the table), `Manifest::_is_magic_name` 169,
  `GlobalPartition::is_exception_global` 123, `Environment::punct_glob_name` 1312,
  `InterpScan::_braced_magic_name` 351; RT `*p-magical-glob-words*` 41428,
  `*p-magical-caret-words*` 41433.  Five subsets of one list, each stated by hand;
  the "Fix once" of `magic-variables`.
- **C26 (the file)**: P `_find_module_file` 9622, `must_win_shim` 144; RT
  `%p-require-locate` 33357, `%p-do-locate` 22241, `%p-must-win-shim` 33099.  They
  differ by @INC hooks (the compiler skips a reference in @INC) and in who adds
  the core directories.
- **R2**: RT `parse-perl-number` 5671 (blank set: space, tab, newline),
  `looks-like-number` 7477 (+ CR; takes `5e`), `p-hex` 9456 and `p-oct` 9474 (space,
  tab), `%p-range-numeric-string-p` 15410 (+ CR), `parse-number` 22600 (the Lisp
  reader), `%p-static-version-number` 33150; `Scalar::Util` 58 (`\s`), `POSIX::strtod`
  451 (`\s`).
- **R5**: RT `%p-resolve-fh` 22898, `%p-install-fh` 24557, `%p-fh-arg` 26815,
  `%p-image-bareword-names-sub-p` 26658, `%p-resolve-dh` 28715, `%p-dh-key` 28729,
  `%p-inc-hook-handle-p` 33260, `%p-handle-payload-p` 39332, `p-openhandle` 39984,
  `%p-glob-slot-of-handle` 41775, `%p-handle-invocant-class` 44965, `p-defined-fh` 23053.
- **R6 / R7**: RT `%p-find-overload-mro` 5873 (breadth-first),
  `%p-destroy-method` 44714, `p-method-call` 45363 (two walks inside),
  `%pcl-find-autoload-in-isa` 45718, `%pcl-find-method-in-chain` 45827,
  `%pcl-isa-ancestry` 45982, `p-can` 46010, `%p-isa-mro` 46115 (compares class names
  with `string-equal`), `p-super-call`; `cl/pcl-mro.lisp`.
- **R8**: the ten of section 6.
- **R10**: RT `%p-live-sub-p` 1896, `%p-sub-has-body-p` 1915, `%p-stash-sub-p` 19689,
  `%p-image-bareword-names-sub-p` 26658, `%p-package-has-sub-p` 36061,
  `%p-lisp-defined-fn-p` 37895, `%p-lazy-stub-p` 43199, `%p-sub-defined-p` 43209,
  `%p-class-sub-known-p` 45026.
- **R11**: RT `%p-sig-named-sub` 31093, `%p-glob-code` 36712, `%p-denoted-code` 36717,
  `p-sort-get-fn` 36733, `%p-sort-resolve-comparator` 36796, `%p-sub-operand` 37857,
  `%p-call-code` 37978, `p-get-coderef` 38384, `%p-code-function` 44215.
- **R12**: RT `p-copy-scalar-arg` 4493, `box-set` 5403, `p-box-init` 10705,
  `%p-dualvar-copy` 10715, `%p-storable-raw` 11297, `%p-param-copy` 11369,
  `%p-array-store-scalar` 11439, `%p-ref-container-copy` 11540, `%p-assign-snapshot`
  12547, `%p-map-copy-scalar` 36548.
- **R13**: RT `flatten-list-elements` 8528 (no hash), `%p-builtin-arg-list` 11400,
  `%p-flatten-arg-values` 11411, `%p-flatten-list` 12733, `%p-hash-keyval-list` 12809,
  `p-flatten-args` 17317, `%p-flatten-slice-args` 18712 (no hash),
  `%p-flatten-for-list` 20318, `%p-write-list` 21232, `%p-open-spread-args` 26300 (no
  hash in the test), `%p-utime-spread-p` 30796, `%p-collect-list` 36506,
  `%p-sort-values` 37187, `%p-join-args` 37372.
- **R15**: RT `%p-array-index` 8235, `%p-non-creatable-index` 8267, the inline
  `(max 0 ...)` at 42899 and 42936, `%p-ta-index` 43520, `p-aref-argbox`.
- **R24**: RT `*p-errno-name-numbers*` 4706, `lib/Errno.pm` 113, `lib/POSIX.pm` 229.

### Not read

- **Questions of section 2 whose answerers were NOT all collected**: C19 / R29
  (name to symbol, the slots of a glob: left to #5802), C20 (five hand-written
  subsets of the magic names, listed, not compared), R32 (building and raising a
  message), `\U \L \Q` (`Pl/CaseMods.pm`), C18 (quote delimiters and
  modifier letters: the sites were listed by name -- `InterpScan` 394,
  `P` 10232, `P2` 15428, `EC` 1019 and 1119-1128, `SI` 314, `RegexTier` 105, RT 46195,
  46212, 47643, 47802 -- and not compared), C33 (comma lists and
  parentheses: six small unwraps in P2, not compared), R26 time and the
  `gmtime` / `Time::Local` pair, R31 `quotemeta` and the pattern escapes.
- **Shims**: `Scalar::Util`, the folds of `List::Util` and the number half of `POSIX` were read; `version`,
  `Storable` against `%p-deep-copy`, `Encode`, `Data::Dumper`, `Carp`, `Cwd`,
  `File::Glob`, `Socket`, `IO`, `B` were only probed or not touched.
- **Files not opened**: `Pl/RegexTier.pm`, `Pl/CaseMods.pm`, `Pl/OpcodeTree.pm`,
  `Pl/BlockAnalyzer.pm`, `Pl/ProtoCache.pm`, `Pl/AskPerl.pm`, `cl/pcl-xs.lisp`, `cl/pcl-build-exe.lisp`, `cl/pcl-test.lisp`
  (#7671 has it).
