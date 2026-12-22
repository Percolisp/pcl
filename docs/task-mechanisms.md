# Task mechanisms: the closed vocabulary (s553m)

**What this is.**  Every task gets ONE slug: the piece of the compiler or the runtime whose missing
generality produced the bug.  Not the symptom, not the Perl feature alone, not the program that
showed it.  The classification exists to answer one question: which piece keeps producing bugs,
so the next structural batch goes there.

**The vocabulary is CLOSED**: 40 mechanisms and 8 non-bug classes.  A new slug needs three tasks
and an entry here in the same commit; a bug that fits nothing is `unclear`, and `unclear` is a count
to look at, not a place to leave things.

## How to choose

1. Name the ROOT, not the place where it showed.  A wrong count printed by `keys` because `%ENV` is
   a marker symbol is `marker-hashes`, not `builtin-answers`.
2. If two slugs fit, take the one whose "fix once" would remove the bug.  A handle found by a wrong
   NAME is `glob-stash-model`; a handle found and then read wrongly is `handle-layer`; a WORD
   taken for a handle at compile time is `bareword-resolution`.
3. A mis-parse: the token stream is wrong -> `ppi-lexing`; the tokens are right and the operand's
   extent is wrong -> `operand-grammar`; the extent depends on a sub's prototype ->
   `prototype-application`, and if the prototype or constant was never SEEN -> `static-import-facts`.
4. A wrong value after a write: the write went nowhere or to a copy -> `place-lowering` (`local`:
   `local-forms`); the VARIABLE is the wrong one -> `lexical-cell-identity`.
5. A bug of one shipped module is `shipped-module-surface` only when the fix is in the shim.

"Table" is the closed set the mechanism is a hole in, rows x columns.  `places`, `hash-readers`,
`decl-sites`, `list-items` and `proto-args` are the five tables of batch s553t; `builtins`,
`overload` and `local` exist in `tools/closed-set/`.  Other tables are proposals, not yet built.
Counts are not kept here: they go stale (`tools/task-triage.pl --mechanisms`; the reading of
s553 is `docs/mechanism-clusters-s553.md`).

## Keeping it current

A task carries these fields, written by whoever files or fixes it:

- **`mechanism`**: one slug of this file.  `unclear` when none fits, with the reason.
- **`mechanism_reason`**: one line, what in that piece is missing.
- **`found_by`**: who found it, the batch FIRST: `s553m (its probe table)`.
- **`fixed_by`**: the batch that fixed it: `s553f`.  Written by the batch with its DONE note.  It does not
  close the task: the reviewing session sets `completed`.
- **`duplicate_of`**: `#N`, the task to keep; that one says `keeper of #M`.

`tools/task-triage.pl --mechanisms` computes the table from them.  Found per fixed counts a finder only
when some task has it in `fixed_by`: a census finds without fixing, and would only measure its own size.
Tasks older than `fixed_by` are read from `baselines/where-we-are-s553/found-fixed*.tsv`, which do not grow.

A cluster is printed as `STRUCTURAL-CANDIDATE` when two of three hold: stock, more found than fixed, many
filed in the last four sessions.  The limits are `%LIMIT` in the tool.  The flag says "read this piece
next", not "build it".

The gate (`Pl/t/verdict-register-01.t`) fails on an open task created on or after 2026-12-24 whose
`mechanism` is absent or not a slug.

## Compiler: the parser side

### `ppi-lexing`
- **Is:** PPI tokenizes or structures the source differently from perl's lexer.
- **Where:** `vendor/PPI` (the `pcl` branch), `Pl/PPIBugs.pm` (the registry), the `_repair_*` passes of `Pl/Parser.pm` and `Pl/Parser2.pm`.
- **Table:** the token before (term or operator expected) x the ambiguous character (`/ ? % & * < - x {`).
- **Examples:** #822 #4901 #6998
- **Fix once:** one expect-term state in the tokenizer, set by every token, read by every ambiguous character. The program that drained most of this is closed; what is left is single cells.

### `operand-grammar`
- **Is:** the tokens are right and PExpr gives an operator or a list call the wrong operand, or has no arm for the term.
- **Where:** `Pl/PExpr.pm` `parse`, `handle_subcalls`, `_is_print_term_start`; the arity table in `Pl/PExpr/Config.pm`.
- **Table:** `builtins` (named operator x operand shape); term shapes x postfix chains for the rest.
- **Examples:** #147 #6309 #6977
- **Fix once:** operand extent from one table read from perl's own `toke.c` classes, asked by one function. A term with no arm dies naming its node type at one site.

### `bareword-resolution`
- **Is:** whether a bare word is a call, a string, a class or a handle is decided differently at different sites.
- **Where:** `Pl/PExpr.pm` `_bareword_callable_here`, `_mark_unplaceable_bareword`, `_read_star_slot_bareword`, `_extract_paren_filehandle`; `Pl/Environment.pm` `print_slot_handle`, `fh_bareword_shape`; `Pl/ExprToCL.pm` `_class_name_bareword`; `%p-expr-slot-defers-to-sub` and `p-bareword-value` in the runtime.
- **Table:** proposed `barewords`: what is known of the word (sub above, sub below, import, constant, opened handle, class, nothing) x the slot it stands in.
- **Examples:** #641 #640 #6628
- **Fix once:** one resolver with the slot as an argument, answering from what is declared and never from capital letters. The slot list is data beside the builtin table.

### `interpolation-scan`
- **Is:** the extent or the content of code inside a string, a regex or a replacement is read wrongly.
- **Where:** `Pl/InterpScan.pm`, `Pl/PExpr/StringInterpolation.pm`.
- **Table:** proposed: interpolated form x text kind (string, regex, replacement, here-document, glob).
- **Examples:** #237 #3635 #6639
- **Fix once:** the scanner finds the extent and hands the bytes to the ordinary expression parser with the context stated. No text kind keeps its own reading of a subscript or a block.

### `lexical-cell-identity`
- **Is:** which storage cell a variable name means is wrong: a rename, a promotion or a capture test gave a use another cell, or refused the program.
- **Where:** `Pl/Parser2.pm` `_rename_spanning_lexicals`, `_rename_captured_file_lexicals`, `_promote_captured`, `_block_captures_name`, `_shadow_rename_blocker`; `Pl/Binder.pm` `captures`.
- **Table:** `decl-sites`.
- **Examples:** #328 #6970 #6665
- **Fix once:** each declaration gets one binding record when it is parsed and each use points at it. Renames and promotions become attributes of the record and no pass searches text for a name.

### `statement-lowering`
- **Is:** a statement, or a declaration under a modifier, has no lowering, is dropped with too much around it, or leaves a loop or label wrongly.
- **Where:** `Pl/Stmt.pm` `classify`; `Pl/Parser2.pm` `_lower_block_1`, `_lower_compound`, `_apply_modifier`.
- **Table:** proposed: statement kind x position (file level, tail, under a modifier, BEGIN body, string eval).
- **Examples:** #1055 #1580 #5723
- **Fix once:** every classified kind has one lowering used in every position. A kind with none becomes a run-time die of that statement alone.

### `phase-model`
- **Is:** BEGIN, UNITCHECK, CHECK, INIT, END or `use` runs at another moment, or in another state, than in perl.
- **Where:** `Pl/Parser.pm` `begin_body_statements`, `_open_section`; `p-run-compile-phase-blocks` and `%p-run-end-phase` in the runtime.
- **Table:** proposed: phase block x where it is written (file, block, sub body, string eval, `do FILE`) x how the program ends.
- **Examples:** #174 #474 #3632
- **Fix once:** a compilation unit is an object with its own phase queues, and files, evals and `do` all open one. BEGIN bodies are lowered by the same path as other code.

### `eval-compile-scope`
- **Is:** a string eval is compiled without something its site had: a lexical, a package, a feature, a hint.
- **Where:** `Pl/Parser2.pm` `_reg_eval_capture`, `_eval_reach_promoted`, `_eval_site_our_aliases`; `p-eval` in the runtime.
- **Table:** proposed: fact of the site x where the eval stands. See also `decl-sites`.
- **Examples:** #1455 #5401 #2643
- **Fix once:** the site emits one scope record (variables, subs, package, pragmas) and the eval's compile starts from it. Nothing is sent as a separate argument.

### `static-import-facts`
- **Is:** the parse does not know a prototype, a constant, an override or a hint that running the `use` or BEGIN would have installed.
- **Where:** `Pl/Parser.pm` `_extract_module_prototypes`, `_merge_module_prototypes`, `_merge_facts_overlay`, `_use_import_arg_tokens`; `Pl/ProtoCache.pm`; `Pl/AskPerl.pm`; `lib/PCL/Facts`.
- **Table:** proposed: what an import can install (sub, prototype, constant, override, strict / feature hint) x how it is installed (Exporter list, own `import`, glob in BEGIN, string eval, `require` then `import`).
- **Examples:** #478 #6625 #6697
- **Fix once:** one importer that records the effects of a `use` line once, for every fact kind, with an explicit "not known". The parse sites ask the record only.

### `prototype-application`
- **Is:** the prototype IS known and its character is applied wrongly to the argument.
- **Where:** `Pl/PExpr.pm` `handle_subcalls`; `Pl/ExprToCL.pm` `_core_amp_aggr_kind`, `_scalar_lvalue_node_p`.
- **Table:** `proto-args`.
- **Examples:** #6975 #6982 #7010
- **Fix once:** one function turns (prototype character, argument node) into the emitted argument, for user subs, overridden builtins and `&CORE::` alike.

## Compiler: code generation

### `place-lowering`
- **Is:** an expression used as an lvalue is lowered as a value: the write is lost, goes to a copy, vivifies wrongly or is evaluated twice.
- **Where:** `p-setf`, `box-set`, `p-list-=`, `+p-elem-place-box-accessor+` in the runtime; `Pl/ExprToCL.pm` `_write_through_form`, `_is_elem_lvalue_target`, `%ELEM_BOX_FORM`, `%MAGIC_LVALUE_BASE`.
- **Table:** `places`.
- **Examples:** #6973 #1452 #1306
- **Fix once:** one function from an lvalue node to a place (the cell, or a reader and a writer), used by every way of writing. A node that is no place dies at compile time.

### `local-forms`
- **Is:** a target of `local`, or a position `local` stands in, has no lowering or restores wrongly.
- **Where:** `Pl/Parser2.pm` `_lower_local`, `_lower_local_terms`, `_hoist_local_term`, `_local_elem_place`; `p-local-store` in the runtime.
- **Table:** `local`.
- **Examples:** #3414 #5800 #6706
- **Fix once:** `local` as an ordinary expression that pushes a restore on the dynamic scope and yields a place. The hoisting of `local` out of expressions goes away.

### `context-propagation`
- **Is:** an expression is evaluated in, or told, the wrong context: list, scalar or void.
- **Where:** `Pl/PExpr.pm` `child_context`, `annotate_contexts`; `*wantarray*` and `p-list-ctx` / `p-scalar-ctx` in the runtime; `%WANTARRAY_SENSITIVE`.
- **Table:** `list-items`; for the rest, construct x position x context.
- **Examples:** #164 #5706 #6920
- **Fix once:** every node carries the context the parent decided, and the lowering of each kind has an arm per context. A value block passes its own context to its tail only.

### `raw-slot-verdict`
- **Is:** the analysis that keeps a scalar unboxed gives a verdict that the emitted code, or an alias, does not respect.
- **Where:** `Pl/VarAnnotator.pm` `_tw_mark_lvalue`, `_ev_foreach_alias_list`; `Pl/Manifest.pm`.
- **Table:** `places` read the other way: a way of writing x whether the verdict sees it.
- **Examples:** #3060 #5120 #2573
- **Fix once:** the verdict asks the same place table as the lowering. A write kind unknown to the table forces a box.

### `symbol-name-mapping`
- **Is:** a Perl name becomes the wrong Lisp symbol: wrong package, case, separator, or a runtime name.
- **Where:** `Pl/ExprToCL.pm` `cl_name`, `_fh_designator`; `%pcl-cl-sub-name`, `%pcl-invert-case`, `perl-pkg-to-cl-pkg-name` in the runtime.
- **Table:** proposed: name shape (qualified, leading `::`, `'`, forced-main, runtime export) x entity (sub, variable, handle, package).
- **Examples:** #85 #2952 #7001
- **Fix once:** user packages do not inherit runtime functions, and one function maps (package, name, kind) to a symbol on both sides.

## Runtime

### `glob-stash-model`
- **Is:** a typeglob is a label (package and name) and a stash is a snapshot, so aliasing, deletion, blessing and identity of globs differ.
- **Where:** `p-typeglob`, `p-glob-copy`, `%p-glob-assign-slots`, `%p-glob-detach`, `p-stash`, `p-glob-slot` in the runtime.
- **Table:** proposed `globs`: slot (scalar array hash code io format) x operation (alias, read, clear, delete, local, bless, compare, list the stash).
- **Examples:** #5840 #4204 #437
- **Fix once:** one glob object per name, holding the slots, found through a real per-package table; `*a = *b` shares it. Compiled code may still hold the slot cells directly.

### `handle-layer`
- **Is:** the state or behaviour of an open handle differs: layers, buffering, position, errno, dup and re-open.
- **Where:** `%p-open-impl`, `%p-install-fh`, `%p-resolve-fh`, `%p-rebind-std`, `%p-close-impl`, `%p-open-dup`, `%p-open-memory` in the runtime.
- **Table:** proposed `handles`: kind of handle (file, pipe, socket, in-memory, dup, fdopen, std, directory, tied, closed, never opened) x operation.
- **Examples:** #139 #661 #1447
- **Fix once:** a Perl handle is one record with its descriptor, buffer, layers, line count, EOF and error flags. Every I/O builtin works on the record and none on a Lisp stream directly.

### `lifetime-without-refcounts`
- **Is:** something perl does when the last reference goes (close, flush, DESTROY, free) happens late, never or too early.
- **Where:** `%p-flush-dropped-value`, `p-scope-close`, `%p-destroy-register`, `%p-own-stream` in the runtime; `Pl/Parser2.pm` `_fh_drop_flush_form`.
- **Table:** proposed: how a reference is dropped x what holds it x what perl does then.
- **Examples:** #198 #5411 #6786
- **Fix once:** scope-owned objects (#2370) for the cases a compiler can prove; the rest is a listed limit. Another shape for the drop flush is not a fix.

### `magic-variables`
- **Is:** a punctuation variable is a constant, a copy or a plain cell where perl computes it or reacts to a store.
- **Where:** `Pl/ExprToCL.pm` `%SPECIAL_VARS`; `p-magic-cell`, `*computed-magic-getters*`, `%p-sig-set`, `p-errno-string` in the runtime.
- **Table:** proposed `magic-vars`: variable x use (read, store, `local`, `\`, alias, glob slot, tie).
- **Examples:** #144 #1448 #2668
- **Fix once:** every special variable is one cell with a getter and a setter, declared in one table. The compiler has no accessor form and no constant for any of them.

### `marker-hashes`
- **Is:** `%ENV`, `%INC` (marker symbols) or `%SIG`, `%!` (tables with magic cells) reach a hash operation that does not know them.
- **Where:** `%p-hash-marker-p`, `%p-hash-user-count`, `p-delete`, `p-local-store` in the runtime.
- **Table:** `hash-readers`.
- **Examples:** #6994 #6995 #2264
- **Fix once:** the four become ordinary tables whose element cells carry the magic, or all readers go through one hash protocol.

### `tie-dispatch`
- **Is:** a read or a write of a tied variable makes no FETCH or STORE, or makes two.
- **Where:** `p-tie-proxy`, `%p-tie-call`, `%p-fetch-once`, `%p-when-tied` and the `unbox` / `box-set` pair in the runtime.
- **Table:** proposed: runtime entry point x tied kind x number of FETCH / STORE calls.
- **Examples:** #1842 #5772 #1814
- **Fix once:** each entry point reads its operand once, at the top, and passes the plain value on. The table of call counts checks it.

### `numeric-model`
- **Is:** a number has another type, range or spelling than perl's IV / UV / NV.
- **Where:** `to-number`, `%p-assign-op`, the arithmetic functions, `p-box-nv-ok` in the runtime.
- **Table:** proposed: operator x operand kind (small, past 2**53, past 2**64, float, string, undef).
- **Examples:** #1515 #6200 #2955
- **Fix once:** one rounding rule applied to the result of every arithmetic operator. The unlimited-integer choice is documented, so most of this waits on a decision.

### `byte-strings`
- **Is:** a string does not know whether it holds octets or characters, so high bytes are treated as characters.
- **Where:** `quotemeta`, case mapping, `bytes::` twins, `%p-literal-path` and the encoding of `$0` and `@ARGV` in the runtime.
- **Table:** proposed: string operation x content (ASCII, high bytes from octets, high characters, wide).
- **Examples:** #1389 #146 #2685
- **Fix once:** a site regime passed to the operations that need it, or a flag on the string. Task #1389 is the decision.

### `overload-dispatch`
- **Is:** an operation on an object does not look for the class's overload, or finds it by another rule.
- **Where:** `p-find-overload`, `%p-overload-fallback-of`, `p-register-overloads` in the runtime.
- **Table:** `overload`.
- **Examples:** #1234 #5541 #1569
- **Fix once:** done for the operators; the remaining keys enter the same function. What is left is listed in the table.

### `method-resolution`
- **Is:** `can`, `isa`, `SUPER::`, AUTOLOAD, `next::method` or a plain call finds another method than perl.
- **Where:** `p-method-call`, `p-can`, `p-isa`, `%p-isa-symbol` in the runtime.
- **Table:** proposed: asker (call, `can`, `isa`, `DOES`, AUTOLOAD, `SUPER::`) x where the method is (class, parent, `UNIVERSAL`, parent of `UNIVERSAL`, stub).
- **Examples:** #6974 #1485 #3631
- **Fix once:** one linearized lookup per class, `UNIVERSAL` and its parents included, that every asker uses.

### `regex-translation`
- **Is:** a pattern means something else after translation, or the engine lacks the construct.
- **Where:** `perl-regex-to-ppcre`, `%pcl-rx-scan-step` in the runtime; cl-ppcre.
- **Table:** exists as a one-time read (every regex escape, s543u); proposed: construct x flags x origin (literal, `qr`, string).
- **Examples:** #6978 #2385 #196
- **Fix once:** the constructs cl-ppcre has not are a list with an owner's decision. The translation part is nearly drained.

### `match-state`
- **Is:** `pos`, the capture variables or `@-` / `%+` hold the state of another match, or lose it.
- **Where:** `%p-global-scan`, `*p-match-pos*`, `%match-whole`, `%p-plus-hash` in the runtime.
- **Table:** proposed: match variable x moment (scope exit, callee's match, `s///e`, list `//g`, failed match).
- **Examples:** #932 #1751 #5543
- **Fix once:** one match record per successful match, bound per dynamic scope, that all the variables read.

### `signals-processes`
- **Is:** `fork`, `exec`, `system`, `wait`, a pipe child or a signal behaves differently.
- **Where:** `p-fork`, `p-system`, `%p-sig-set`, `%p-exit-process`, `%p-open-fork-pipe` in the runtime.
- **Table:** proposed: signal x moment (Perl code, blocking read, `system`, runtime internals) x disposition.
- **Examples:** #2262 #359 #6903
- **Fix once:** the runtime makes its own children (fork and exec with perl's rules) and runs handlers at safe points only.

### `location-caller-warnings`
- **Is:** an error, a warning or `caller` has the wrong place or frame, prints when it is off, or shows Lisp text.
- **Where:** `%p-loc-string`, `%p-die-error`, `p-warn`, `p-caller`, `%p-uncaught-die-hook` in the runtime.
- **Table:** proposed: raise site x (class of condition, location, honours `no warnings`, calls the hook).
- **Examples:** #221 #1427 #1360
- **Fix once:** one raise function and one warn function, each given a category; warnings read a lexical bit at the site. A bare Lisp `error` for a Perl fatal fails the gate.

### `builtin-answers`
- **Is:** one builtin returns another value, or reads its arguments otherwise, than perl.
- **Where:** the `p-NAME` function of the builtin.
- **Table:** `builtins`, plus two columns it lacks: the FAILURE value and the value with an array argument.
- **Examples:** #5810 #632 #5620
- **Fix once:** the success and failure values are data per builtin, read from perl and applied by one wrapper. The rest is one cell at a time.

### `pack-sprintf-port`
- **Is:** a `pack` letter or a `sprintf` conversion differs.
- **Where:** `cl/pack-impl.pl`; `p-sprintf` in the runtime.
- **Table:** proposed: conversion or letter x flags x operand kind.
- **Examples:** #1472 #1477 #148
- **Fix once:** port `sv_vcatpvfn`'s parse of a conversion once instead of testing shapes. `pack` already is a port; its `U` mode is the hole.

### `module-loading`
- **Is:** `require` / `use` / `no` finds, caches or records a file otherwise than perl.
- **Where:** `%p-require-run`, `p-use` in the runtime; `Pl/Parser.pm` `_use_lib_lists_above`.
- **Table:** proposed: loader spelling (`use`, `no`, `require`, `do`, `use parent`) x `@INC` entry kind x outcome.
- **Examples:** #5602 #1936 #528
- **Fix once:** one search used by the parser and the runtime, and `no` lowered as `use` with `unimport`.

### `first-run-build`
- **Is:** the run that builds a compiled file answers differently, because building evaluates the `use` lines and loading evaluates them again.
- **Where:** `%p-build-module-fasl`, `%p-run-exit-build`, `%p-run-script-cached-1` in the runtime.
- **Table:** proposed: effect of an import (push, alias, print, count) x first run or later.
- **Examples:** #6690 #6699 #6710
- **Fix once:** a module runs from its text on the first run, as the program itself does since #2702, and is compiled afterwards from the finished image.

### `sub-value-model`
- **Is:** a code reference lacks something perl keeps on the CV: name, attributes, lvalue-ness, being undefined but present.
- **Where:** `p-sub`, `p-anon-sub`, `p-declare-sub`, `*p-declared-subs*`, `%pcl-sub-names` in the runtime.
- **Table:** proposed: property of a CV x way the sub was made (named, anonymous, forward, glob, `&CORE::`).
- **Examples:** #1530 #284 #6979
- **Fix once:** one record per CV reachable from the function object, replacing the tables beside it.

### `read-only-values`
- **Is:** a store into a literal or a read-only alias succeeds.
- **Where:** `%p-ro-box`, `%p-readonly-box-p`, `make-p-box` in the runtime.
- **Table:** `places`, rows for literals and constants.
- **Examples:** #330 #1391 #1143
- **Fix once:** the aliasing sites (`for`, `map`, `\`, `@_`) box a literal as read-only. One mark on the cell, no second storage.

### `referent-kind`
- **Is:** `ref`, `reftype` or a dereference takes a reference for something else, because the box does not say what it refers to.
- **Where:** `p-ref`, `%p-ref-referent`, `%p-wrong-referent-p`, `p-cast-$`, `p-backslash`, `box-set` in the runtime.
- **Table:** proposed `derefs`: referent kind x way of dereferencing x strict refs on or off.
- **Examples:** #249 #443 #2103
- **Fix once:** a reference is its own type with its kind and referent. The wrapper-or-variable question then cannot be asked.

### `size-limits`
- **Is:** the program is right and the heap, a stack or SBCL's compiler runs out, or grows without bound.
- **Where:** `Pl/Parser2.pm` `_lower_block` (one top-level form per file scope); the caches of the runtime.
- **Table:** none; `tools/scaling-probe.pl` measures it.
- **Examples:** #6760 #6593 #6791
- **Fix once:** split the giant top-level form. The caches get a bound each.

### `other-runtime`
- **Is:** driver, loader and platform bugs with no common piece.
- **Where:** `pcl`, `tools/lib/PCLSbcl.pm`, the loader part of the runtime.
- **Table:** none.
- **Examples:** #2275 #2663 #1799
- **Fix once:** nothing to fix once; if this grows past ten, split it.

## Shims and the test layer

### `shipped-module-surface`
- **Is:** a module PCL ships in `lib/` lacks a name, a value or a behaviour of the real one.
- **Where:** `lib/**/*.pm`.
- **Table:** proposed `shim-exports`: module x (export lists, prototype, constant value, `$VERSION`), read from the installed module.
- **Examples:** #6635 #2065 #6631
- **Fix once:** a guard that compares every shim's surface with the real module and lists the accepted holes. Constants of the platform come from the platform, not from a list.

### `tap-layer`
- **Is:** PCL's own Test::More / Test::Builder differs from the real one.
- **Where:** `cl/pcl-test.lisp`.
- **Table:** proposed: exported function x (argument shape, return value, printed text, exit status).
- **Examples:** #6708 #6260 #4886
- **Fix once:** run the real Test::More on PCL and keep the Lisp layer for speed only, or give its functions ordinary Perl argument lists.

## Not a bug in a mechanism

- **`tooling`**: an instrument, a runner, a baseline, the board. Examples: #6370 #6802.
- **`speed`**: right answer, slow; scaling included. Examples: #6787 #5103.
- **`design`**: a plan, a review, an umbrella. Examples: #816 #5801.
- **`decision`**: the owner's word is what is missing. Examples: #6308 #6722.
- **`docs`**: text only. Example: #5807.
- **`xs-parked`**: waits for the XS bridge. Examples: #117 #4285.
- **`not-a-bug`**: withdrawn, or perl does the same. Empty at the first classification.
- **`unclear`**: not reduced, or a bundle of unrelated shapes. Examples: #1459 #4087.
