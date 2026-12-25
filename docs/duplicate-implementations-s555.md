# One question, several answers -- the sweep for second implementations (s555v)

A STUDY: no code changed.  Read at commit `a424a2f23` (2026-12-25, generation
v2-22500 or the fix train above it; three fix batches were editing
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

**No textual caller found** (82 lines; `Pl/t` was not checked for a caller):
`Binder::has_string_eval` 427, `DataForm::island_count` / `form_count` 162,
`PExpr::debug_dump_tree` 6144 / `get_nodes` 6180, `PPIExpect::_bare` 1506,
`Parser::use_constant_names` 11123 / `use_constant_pairs` 11290 /
`_find_symbols_and_undefs_in_list` 5864, `Stmt::standalone_label` 591 /
`node_mentions_goto` 612.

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
