# Clusters of tasks by mechanism: the reading of s553

**A dated snapshot (2026-12-23): the live table is `tools/task-triage.pl --mechanisms`, and this file is the s553 reading of it.**

Code read on main 37a241dd; the task store as read on 2026-12-23. The slugs are defined in `docs/task-mechanisms.md`. How each column was made is under the table.

| # | mechanism | open | silent, ordinary | silent, rare | loud | other | s550 | s551 | s552 | s553 | done since 11-15 | found / fixed | ratio |
|--|--|--|--|--|--|--|--|--|--|--|--|--|--|
| 1 | `handle-layer` | 45 | 0 | 9 | 34 | 2 | 0 | 0 | 3 | 1 | 16 | 9 / 9 | 1.00 |
| 2 | `place-lowering` | 40 | 2 | 12 | 19 | 7 | 0 | 1 | 2 | 3 | 12 | 7 / 10 | 0.70 |
| 3 | `glob-stash-model` | 36 | 0 | 5 | 20 | 11 | 1 | 1 | 8 | 1 | 7 | 11 / 5 | 2.20 |
| 4 | `location-caller-warnings` | 34 | 0 | 2 | 21 | 11 | 0 | 0 | 2 | 0 | 5 | 3 / 3 | 1.00 |
| 5 | `shipped-module-surface` | 33 | 0 | 2 | 28 | 3 | 2 | 5 | 4 | 0 | 18 | 7 / 13 | 0.54 |
| 6 | `referent-kind` | 33 | 0 | 7 | 21 | 5 | 2 | 0 | 1 | 1 | 5 | 4 / 3 | 1.33 |
| 7 | `lexical-cell-identity` | 32 | 1 | 7 | 24 | 0 | 0 | 1 | 3 | 2 | 21 | 9 / 8 | 1.12 |
| 8 | `bareword-resolution` | 31 | 0 | 6 | 24 | 1 | 0 | 6 | 4 | 1 | 11 | 10 / 7 | 1.43 |
| 9 | `builtin-answers` | 31 | 1 | 9 | 18 | 3 | 0 | 0 | 0 | 1 | 6 | 5 / 4 | 1.25 |
| 10 | `static-import-facts` | 29 | 2 | 5 | 19 | 3 | 0 | 5 | 3 | 1 | 10 | 7 / 7 | 1.00 |
| 11 | `operand-grammar` | 27 | 0 | 4 | 22 | 1 | 1 | 1 | 1 | 3 | 10 | 6 / 8 | 0.75 |
| 12 | `magic-variables` | 26 | 0 | 4 | 18 | 4 | 1 | 0 | 2 | 0 | 4 | 4 / 3 | 1.33 |
| 13 | `regex-translation` | 25 | 0 | 3 | 13 | 9 | 0 | 0 | 0 | 1 | 13 | 6 / 9 | 0.67 |
| 14 | `local-forms` | 23 | 1 | 6 | 14 | 2 | 1 | 1 | 1 | 1 | 27 | 16 / 18 | 0.89 |
| 15 | `context-propagation` | 22 | 1 | 5 | 16 | 0 | 0 | 1 | 1 | 1 | 20 | 3 / 10 | 0.30 |
| 16 | `method-resolution` | 21 | 1 | 2 | 18 | 0 | 2 | 1 | 3 | 2 | 3 | 3 / 3 | 1.00 |
| 17 | `statement-lowering` | 20 | 1 | 2 | 16 | 1 | 0 | 0 | 0 | 2 | 4 | 1 / 2 | thin |
| 18 | `size-limits` | 20 | 0 | 0 | 17 | 3 | 1 | 2 | 6 | 0 | 7 | 4 / 4 | 1.00 |
| 19 | `tie-dispatch` | 20 | 0 | 5 | 14 | 1 | 0 | 0 | 1 | 1 | 4 | 5 / 1 | thin |
| 20 | `lifetime-without-refcounts` | 18 | 0 | 7 | 6 | 5 | 0 | 1 | 3 | 0 | 10 | 13 / 9 | 1.44 |
| 21 | `ppi-lexing` | 18 | 0 | 4 | 11 | 3 | 1 | 1 | 2 | 2 | 32 | 5 / 8 | 0.62 |
| 22 | `module-loading` | 18 | 1 | 1 | 14 | 2 | 1 | 2 | 2 | 0 | 3 | 1 / 3 | 0.33 |
| 23 | `pack-sprintf-port` | 17 | 0 | 1 | 15 | 1 | 0 | 0 | 0 | 0 | 1 | 0 / 1 | thin |
| 24 | `symbol-name-mapping` | 16 | 0 | 1 | 14 | 1 | 1 | 0 | 0 | 3 | 7 | 3 / 5 | 0.60 |
| 25 | `interpolation-scan` | 16 | 0 | 5 | 10 | 1 | 0 | 1 | 0 | 0 | 8 | 4 / 5 | 0.80 |
| 26 | `phase-model` | 16 | 0 | 1 | 15 | 0 | 1 | 1 | 1 | 1 | 3 | 4 / 2 | thin |
| 27 | `signals-processes` | 16 | 1 | 3 | 11 | 1 | 1 | 0 | 0 | 1 | 6 | 5 / 5 | 1.00 |
| 28 | `sub-value-model` | 16 | 0 | 5 | 10 | 1 | 2 | 1 | 1 | 1 | 1 | 1 / 1 | thin |
| 29 | `eval-compile-scope` | 15 | 0 | 3 | 11 | 1 | 3 | 1 | 1 | 0 | 18 | 13 / 17 | 0.76 |
| 30 | `numeric-model` | 14 | 0 | 3 | 6 | 5 | 0 | 0 | 0 | 1 | 3 | 2 / 0 | thin |
| 31 | `overload-dispatch` | 14 | 0 | 6 | 8 | 0 | 0 | 0 | 0 | 0 | 15 | 8 / 14 | 0.57 |
| 32 | `tap-layer` | 11 | 1 | 2 | 7 | 1 | 0 | 2 | 4 | 0 | 12 | 3 / 7 | 0.43 |
| 33 | `match-state` | 9 | 1 | 4 | 4 | 0 | 0 | 0 | 0 | 1 | 4 | 2 / 3 | 0.67 |
| 34 | `read-only-values` | 9 | 0 | 0 | 8 | 1 | 0 | 0 | 0 | 0 | 0 | 0 / 0 | - |
| 35 | `raw-slot-verdict` | 8 | 0 | 0 | 5 | 3 | 0 | 1 | 1 | 0 | 7 | 1 / 5 | 0.20 |
| 36 | `byte-strings` | 8 | 0 | 0 | 5 | 3 | 0 | 0 | 1 | 1 | 1 | 2 / 1 | thin |
| 37 | `prototype-application` | 7 | 0 | 4 | 2 | 1 | 0 | 0 | 0 | 3 | 2 | 1 / 2 | thin |
| 38 | `other-runtime` | 5 | 0 | 0 | 4 | 1 | 0 | 0 | 0 | 0 | 0 | 0 / 0 | - |
| 39 | `first-run-build` | 4 | 0 | 1 | 3 | 0 | 0 | 0 | 3 | 0 | 1 | 3 / 1 | thin |
| 40 | `marker-hashes` | 4 | 1 | 1 | 2 | 0 | 0 | 0 | 0 | 2 | 4 | 2 / 3 | 0.67 |
| - | `tooling` | 106 | 0 | 0 | 4 | 102 | 5 | 1 | 5 | 3 | 10 | 12 / 5 | 2.40 |
| - | `speed` | 85 | 0 | 0 | 27 | 58 | 0 | 2 | 24 | 3 | 23 | 9 / 7 | 1.29 |
| - | `design` | 29 | 0 | 0 | 0 | 29 | 0 | 0 | 3 | 1 | 3 | 0 / 0 | - |
| - | `unclear` | 11 | 0 | 0 | 10 | 1 | 1 | 0 | 0 | 0 | 0 | 1 / 0 | thin |
| - | `xs-parked` | 9 | 0 | 0 | 0 | 9 | 0 | 0 | 0 | 0 | 0 | 0 / 0 | - |
| - | `decision` | 8 | 0 | 0 | 0 | 8 | 1 | 0 | 2 | 0 | 0 | 0 / 0 | - |
| - | `docs` | 1 | 0 | 0 | 0 | 1 | 0 | 0 | 0 | 0 | 0 | 0 / 0 | - |
| | total | 1056 | 15 | 147 | 588 | 306 | 28 | 39 | 98 | 45 | 377 | 215 / 231 | 0.93 |

## How the numbers were made

- **Classified:** 1,056 open tasks and 377 completed since 2026-11-15 (completion dates from the git history of the task files). One slug each; the reason is in each task's `mechanism_reason`.
- **Reading depth:** every task by subject, an excerpt, its cause sentences and the functions it names. The low, `unclear` and non-tooling medium ones were read further. Not every description was read to its end.
- **silent / loud / other:** `silent` is `PCLTriage::silent_marked` on triage `in`, the rule of `tools/task-triage.pl`; without a frequency field it counts as ordinary. `loud` is the rest of triage `in`. `other` is triage out, tooling or decision. The silent totals (15 and 147) equal the tool's own on the live store.
- **Filed in s550..s553:** by the date the task file entered git and the session its text names. Tasks not yet in git with an id of 6900 or more count as s553.
- **Found / fixed:** the two hand-kept lists, joined on the task id: #5740 step 1 (17 batches, s543) and `baselines/where-we-are-s553/found-fixed.tsv` (fix batches s543ab..s552f and the reviews). Together 215 found and 231 fixed. A task found by one batch and fixed by another is in both columns, so a mechanism whose bugs get fixed at once shows a ratio near 1.
- **Too thin:** fewer than three fixed gives `thin`, not a ratio. A ratio on 3 to 5 fixes (`magic-variables`, `referent-kind`, `builtin-answers`, `glob-stash-model`) is a hint only. What the census batches filed is in neither list, so the ratio says what FIXING a piece uncovers, not how often real programs meet it.
- **In flight:** eight open tasks carry a DONE note of s553f and will close with its merge: three of `place-lowering` (#6689 #6973 #6991) and one each of `prototype-application` (#6982), `lexical-cell-identity` (#6970), `marker-hashes` (#6994), `statement-lowering` (#6992) and `local-forms` (#6993). This tree does not have that code, so what is said below about `p-setf` is about main before it.
- **Duplicates:** 60 tasks repeat an older or fuller one (field `duplicate_of`), most of them open on both sides. Fourteen further pairs first noted as duplicates were read again and are not: one fix may serve both, but each has a shape of its own. They inflate `read-only-values` (3 of 9 open) and `pack-sprintf-port` (5 of 17) most.

# THE READING

## Where the next structural batch should go

1. **`place-lowering`.** It is the largest compiler-side cluster and holds two of the fifteen ordinary silent wrongs (one bug, filed twice; its fix is in s553f). Its table (`places`) is being built now, and the fix is one function that replaces lists already in the code. `raw-slot-verdict` and most of `read-only-values` are rows of the same table.
2. **A glob object and a handle record, as one design (#5802).** `handle-layer` plus `glob-stash-model` is 81 open tasks, 8 % of the store. The glob half has the worst ratio measured: 11 found for 5 fixed. It is also the dearest item here, and none of its open tasks is an ordinary silent wrong, so it should follow a design note, not start as a fix batch.
3. **`bareword-resolution`.** Ratio 1.43 and ten tasks in s551 and s552. The knowledge exists; it is asked at too many places. Cheaper than 2.

Not worth a structural batch now: `lifetime-without-refcounts` (its ratio comes from a method that cannot converge), `shipped-module-surface` (needs a guard, not a design), `location-caller-warnings` (needs a decision first).

One small change should not wait for any of them: **`box-set` answers silently when its first argument is not a box** (`unless (p-box-p box) (return-from box-set value)`). Every lost store that reaches it is silent for that reason. Its documentation string calls this Perl's rule for `undef = val`, so a batch must first count which callers rely on it, then make the rest die (rule 12).

## The five largest clusters

### 1. `handle-layer` -- 45 open, 16 done, 9 found / 9 fixed

**Why it keeps producing bugs.** PCL has no object for a Perl file handle. The scalar holds a bare Lisp stream (or a socket, a directory record, a glob or a name), and everything else Perl keeps on the handle is in side tables keyed by that stream: line count (`*p-fh-lines*`), EOF flag (`*p-eof-seen*`), child pid (`*p-pipe-pids*`), failed write (`*p-write-failed*`), autoflush (`*p-autoflush-handles*`), socket stream, name, class, anonymous glob, open output streams. I count eleven keyed by the stream or its box, and three more keyed by a symbol.

Three kinds of bug follow:
- **The stream is replaced and the tables are not.** `%p-rebind-std` builds a new stream for STDOUT and moves the pid by hand; `%p-carry-autoflush` exists to move one flag. Re-open, dup and `binmode` bugs are what was not carried (#3209 #5121 #5123).
- **No stream means no state.** Never opened, closed and undefined all look alike once the table entry is gone (#220 #631 #661 #1421).
- **The Lisp stream's own buffer and format are used as Perl's layers.** So there is no `:crlf`, no pushback, no order between `syswrite` and `print` (#139 #1704 #4722 #4806), and an in-memory handle is a copy of the string and not the string (#1446).

`%p-resolve-fh` and `%p-install-fh` each dispatch over the same six designator shapes, and the compiler has its own list in front of them. That part was made one rule in s543n and has been quiet since.

**What a structural fix replaces.** One `p-handle` record: descriptor, read and write buffer, layer list, line count, EOF and error flags, pid, state (never opened, open, closed). It takes the place of the eleven tables and the stream in the scalar. The buffers become ours, which gives layers, pushback and `sysread` order.

**Cost.** High. `%p-resolve-fh`, the open, dup, close and std families and every I/O macro change, and `print` and `readline` are hot paths: the bench rows for both have to be the bar. A first step pays alone and is much smaller: the record holding a Lisp stream, with the flags moved into it.

**Proof.** A table `handles`: kind of handle x operation, perl beside PCL, with `$!` and the return value in each cell. None of s553t's five tables covers it; set A of the closed-set reads has 38 open HANDLE cells (#5802).

### 2. `place-lowering` -- 40 open, 12 done, 7 found / 10 fixed

**Why it keeps producing bugs.** An lvalue is lowered as a READ and then rewritten into a write by whoever consumes it. Each consumer carries its own list of read forms it can rewrite. In the runtime: `p-setf` (about 25 arms, one per form shape, six of them for nested elements alone), `p-list-=`, the refaliasing expansion, the four `++`/`--` macros, the compound assignments, the aliasing rule of `for`/`map`/`grep`, and the open family's `+p-elem-place-box-accessor+`. In the compiler: `%ELEM_BOX_FORM`, `%ELEM_BOX_TWIN`, `%MAGIC_LVALUE_BASE`, `_write_through_form`, `_is_elem_arg` beside `_is_elem_lvalue_target`, and one more in each of `Manifest.pm` and `VarAnnotator.pm`. The four element accessors (`p-aref`, `p-gethash` and their `-deref` twins) are written out as a list in more than twenty places.

A form missing from one list falls into that consumer's default. For assignment the default is `box-set` on whatever the form returned, and `box-set` accepts a non-box and does nothing. That is the default that falls through.

**One row, measured.** The place is a ternary of two elements, `($c ? $a[0] : $h{k})`, on this tree:

| way of writing | perl | PCL |
|--|--|--|
| `=`, `+=`, `//=`, list assignment, `for` alias, `$_[0] =` in a sub, `substr(...) =` | stored | lost, silent |
| `=~ s///` | stored | dies "Modification of a read-only value" |
| `++`, `\`, `chomp` | right | right |

Eight of eleven are wrong and three are right, for one place. s553f gives `p-setf`, the compound operators and `=~` an arm for the ternary, and lists the alias cases (`ns-ternary-elem-alias`). That is the right fix for a program and the old method for the cluster: the list assignment and `substr` cells need a check after its merge.

**What a structural fix replaces.** One function in the compiler, `lvalue node -> place`, returning the cell form, or a reader and writer pair where there is no cell. A ternary, a `do` block, `my`, `local`, parentheses and a short-circuit are then recursion in that function and not arms of eleven macros. Every way of writing takes a place. A node that is not a place is a compile-time die with the node type in it.

**Cost.** Medium to high, all in emission: `p-setf` and its relatives shrink, every sweep file's emission may move, and the raw-element speed (#1203's constant slices, the s455 model) must be kept by letting a place say "raw element, setf-able". It can go in one consumer at a time, because old and new lowering can live side by side.

**Proof.** `places`, full: every kind of place x every way of writing. The count of non-SAME cells before and after is the measure, and a new kind of place must then need one line.

### 3. `glob-stash-model` -- 36 open, 7 done, 11 found / 5 fixed (2.20, the worst)

**Why it keeps producing bugs.** `p-typeglob` is two fields, a package and a name; the comment above it says it is "just a label". Perl's glob is an object, and `*a = *b` makes two names share one body. PCL copies the slots instead (`p-glob-copy`), so everything assigned to one name later is missed by the other, except where a mechanism was added to imitate sharing:
- `*p-fh-glob-aliases*`, so that a handle opened later is seen by both names;
- the frames of `local *NAME`, which re-point glob values made inside the scope;
- a ring of the last 16 glob values, so that a deleted glob can stay with its holder under a hidden name -- a value made 17 globs earlier does not;
- `*p-removed-agg-slots*` and `*p-stash-deleted*`, which mark what perl would have removed.

The stash is the same story: `p-stash` builds a fresh hash at each mention, with deletes written back through a side table and stores announced as unsupported. "Is this name in the stash" is answered from bound symbols minus three kinds of exceptions (`%p-stash-variable-name`).

Each of these is correct for the shapes it was made for, and each new consumer of globs finds the next one. **Read the ratio with care:** seven of the eleven found (#6540 #6681-#6684 #6692 #6694) came from s552's work on the modules that walk and edit stashes. It says that code which works on globs finds holes at once, not that ordinary programs do.

**What a structural fix replaces.** A glob object per name with six slots, a table per package from name to glob, and `*a = *b` pointing two names at one body. Bless, identity, `*x{THING}`, `local *x`, delete and the live stash then follow from the object. Compiled code may keep pinning the slot cells, as perl's own ops pin the glob.

**Cost.** The highest in this list. A package variable is a Lisp symbol today and `defined &f`, method lookup and `fboundp` all read symbols; the speed of package variables and sub calls rests on that. The workable form is a glob object that OWNS its symbols' cells and is created only for names that a glob operation touches. It needs a design note first, together with the handle record, because the IO slot is where they meet. #5802 already asks for the read.

**Proof.** A `globs` table: slot x operation, two names for each cell (write through one, read through the other).

### 4. `location-caller-warnings` -- 34 open, 5 done, 3 found / 3 fixed

**Why it keeps producing bugs.** It is three gaps rather than one, and it produces few new bugs; it is large because little of it gets worked on.
- **There is no `warnings` state.** Nothing in `Pl/` or `cl/` records `no warnings` for a scope (#221, ruled as wait until needed). So each diagnostic is either absent or unconditional, and every unconditional one is a future task: #2940 #3690 #5211. There are 21 `p-warn` calls in the runtime, so the set is still small. `caller`'s ninth element is undef for the same reason (#5106).
- **There are two ways to raise.** `%p-die-error` gives a Perl error with a location, the `__DIE__` hook and exit status 255. A bare Lisp `error`, or a Lisp condition from below, gives a backtrace and the loader's "While evaluating the form" lines (#1427 #1595 and its three duplicates, #4786, #5795).
- **Not every body writes a location or pushes a frame.** BEGIN, END and `use` bodies still go through the old text path and write no line (#5101, in `phase-model`); an anonymous sub has a frame only when its own body reads one (#5106 #5660); string-eval subs are off (#1360).

**What a structural fix replaces.** (a) a lexical warnings bit known at the call site and handed to the few runtime functions that warn, which is #221's own minimal shape; (b) one raise function for every Perl fatal, with a gate row that refuses a bare `error` outside the internal ones; (c) nothing new for frames: an owner's speed decision stands behind them.

**Cost.** (a) small to medium, with emission change only at sites that can warn; (b) small, a census of 87 string `error` calls, most of which are internal checks of generated forms; (c) a measured cost per anonymous call.

**Proof.** A table: raise site x (class, location, hook called, silent under `no warnings`). (a) and (b) are ordinary batch members, not a structural batch.

### 5. `shipped-module-surface` -- 33 open, 18 done, 7 found / 13 fixed

**Why it keeps producing bugs.** `lib/` holds 58 modules, some 14,000 lines, written by hand to stand for XS or for core modules PCL cannot load. Each was made to pass what a program needed that day, and nothing compares it with the real module afterwards. Eleven files in `Pl/t` test shims, by behaviour and not by surface.

The missing NAMES are now concentrated. I compared the names a real module exports, and that answer on this machine, with the text of the shim, for seventeen modules (POSIX could not be read this way):

| module | usable names | absent from the shim |
|--|--|--|
| `B` | 439 | 398 |
| `Socket` | 223 | 134 |
| `Cwd`, `Time::HiRes` | 26 | 1 each |
| `Fcntl` `Errno` `List::Util` `Scalar::Util` `Encode` `Storable` `Hash::Util` `Digest::SHA` `Digest::MD5` `IO::Handle` `Unicode::Normalize` `MIME::Base64` `File::Glob` | 521 | 0 |

"Absent" means the word does not occur in the file; a present word may still be wrong. What is left besides names is values and behaviour: errno numbers written down twice, in `Errno.pm` and in `POSIX.pm` (#2065); constants that are Linux's (#6701); a missing prototype (#6631); a `$VERSION` a program tests (#6711).

**What a structural fix replaces.** Not a design. A generated guard, `shim-exports`: names, prototypes, constant values and `$VERSION` of each shim against the installed module, with an accepted-holes list per module. The second errno list goes away, and platform constants come from the runtime's own headers as the poll bits already do.

**Cost.** Small, and it needs no change in the compiler or the runtime.

**Proof.** The guard itself. Behaviour stays with the CPAN boards.

## The other clusters where fixing finds more than it fixes

### `lifetime-without-refcounts` -- 18 open, 10 done, 13 found / 9 fixed (1.44)

**Why.** Perl closes, flushes and destroys when the last reference goes. PCL has no counts, so it recognises STATEMENTS that may drop a handle and flushes there: `undef $x`, `delete $h{k}` as a statement, `$h{k} = undef`, `@{...} = ()`. That is four macros (`p-flush-dropped-handle`, `-value`, `-store`, `-slot`), each with a matching recogniser in `Parser2.pm`. `%p-flush-dropped-value` looks one level into a container and at most at 64 elements. The set of ways to drop a reference is open, so every fix shows its neighbours: two levels down, an explicit return, a temporary, an overwrite, a statement modifier (#5406 #5409 #5410 #5411 #5412). Twelve of the thirteen found are that one chain.

**Structural fix.** Not another shape. #2370 (a compiler-proved owner for a scope) covers what can be proved, with `p-scope-close` as the existing half of it; the rest is `ns-escaping-filehandle`. #6786 and #6686 are different, side tables that keep values alive, and are ordinary fixes. **Cost:** #2370 is a design of its own. **Proof:** a table, way of dropping x holder, whose cells are decided once as supported or listed. **Advice:** stop filing single shapes here.

### `bareword-resolution` -- 31 open, 11 done, 10 found / 7 fixed (1.43)

**Why.** Perl asks one question when it meets a word: what is known of this name NOW. PCL asks it in eight places in the compiler, each for its own slot, and in two at run time: `_bareword_callable_here`, `_brace_after_name_is_hash`, `_read_star_slot_bareword`, `_expr_slot_bareword_operand`, `_extract_paren_filehandle`, `print_slot_handle`, `_class_name_bareword`, `_readline_bareword_name_p`, and at run time `p-bareword-value` with `%p-expr-slot-defers-to-sub`. Two things make them disagree:
- **Shape stands in for knowledge.** `fh_bareword_shape` calls a word a handle because it is in capitals. `_extract_paren_filehandle` (`print(WORD ...)`) asks nothing else, while the paren-less form asks `print_slot_handle`, which also looks at declared terms. Hence #640 #3182 #5701 #6500, one bug with four numbers.
- **The sub list is not by package.** An unqualified word matches a sub of any package unless the current package records the name itself (the comment in `_bareword_callable_here` says so), and a class word is compared by its last part (#5124 #6628 #7000).

**Structural fix.** One function (word, slot, site) -> call, string, class or handle, with the slot kinds as data beside the builtin table and the known names by package. Capitals decide only when nothing at all is known. **Cost:** medium, parser only; the order of the questions differs per slot, and perl's `*` slot differs between builtins and user subs, so the table comes first. **Proof:** a `barewords` table, what is known of the word x slot. `lib/` emission and the corpus diff show the rest.

**THE ASKERS, before the change (s556s1, on d713f3330 = v2-25300; #7073).**  The eight and two above were the ones a cluster task had named; a mechanical search of `Pl/` and `cl/` finds 38 at compile time and 2 at run time.

K = what it looks at: shape (capitals), sub (declared subs, by position), proto (prototype / import records), handle (registry), pkg (packages), core (builtin tables), image.

| # | where | slot | K | callers |
|---|---|---|---|---|
| 1 | PExpr `_bareword_callable_here` | any: is it a call | core sub proto; package-blind | 17 |
| 2 | PExpr `_is_known_callable` | method word of an indirect object; `import` | sub proto, by package | 5 |
| 3 | PExpr `_is_zero_arg_func` | is it a term | proto | 5 |
| 4 | Parser2 `_word_is_declared_term` / `_word_is_term` | word before `/` `%` `<` `x` | core, document scan, proto; shape | 5 / 1 |
| 5 | Environment `declared_sub_at_site` | invocant; gated keyword | sub, by package and position | 2 |
| 6 | ExprToCL `_package_records_sub` | invocant | proto by package | 1 |
| 7 | Environment `print_slot_handle` | `print W LIST` | shape handle proto | 2 |
| 8 | PExpr `_extract_paren_filehandle` | `print(W LIST)` | shape only | 1 |
| 9 | PExpr `_print_handle_before_list` | `print W (LIST)` | shape handle sub | 1 |
| 10 | PExpr handle_subcalls, the skip before a handle function | word after print / a `*` builtin | shape | inline |
| 11 | PExpr handle_subcalls, registered handle | any | handle sub | inline |
| 12 | PExpr handle_subcalls, `print W *NAME` | print | sub | inline |
| 13 | PExpr handle_subcalls, `print {W}` | block handle | handle | inline |
| 14 | PExpr handle_subcalls, before a binary operator | value | sub, shape, strict | inline |
| 15 | PExpr handle_subcalls, end of an operand | value | sub, shape, strict | inline |
| 16 | PExpr `_mark_unplaceable_bareword` + `_image_answers_bareword` | value | verdict, strict | 2 / 3 |
| 17 | PExpr `_negated_bareword_token` | `- W` | sub | 1 |
| 18 | PExpr `_split_negated_call_words` | `-W` | sub | 1 |
| 19 | PExpr `_qualified_word_callable` | before `=>`, hash subscript | sub | 3 |
| 20 | PExpr `_array_subscript_word_node` | `$a[W]` | core sub | 2 |
| 21 | PExpr `_read_star_slot_bareword` | `*` slot, builtin and user | shape sub | 2 |
| 22 | PExpr `_expr_slot_bareword_operand` + `_expr_slot_keeps_call` | filetest, stat | shape sub eval-mode | 1 / 2 |
| 23 | PExpr `_brace_after_name_is_hash` | `W {` | sub proto comma | 1 |
| 24 | PExpr `_is_known_class_word` + `_included_above` | class after a method word | core sub pkg | 2 |
| 25 | PExpr `_head_word_calls_sub` | `W1 W2` | sub shape handle | 2 |
| 26 | PExpr `_is_unseen_qualified_class` | `W1 A::B` | shape sub | 1 |
| 27 | PExpr handle_subcalls, the indirect-object pre-pass | `W1 W2`, second word | shape pkg sub | inline |
| 28 | PExpr `_sort_word_is_subname` | `sort W` | core only, no comma test (#8537) | 2 |
| 29 | ExprToCL `_class_name_bareword` | class of bless / tie | asks nothing (#2015) | 4 |
| 30 | ExprToCL gen_funcall_form, `defined W` | defined | shape sub | inline |
| 31 | ExprToCL gen_funcall_form, `readline(W)` / `select(W)` | handle | asks nothing (#5400) | inline |
| 32 | ExprToCL `_dup_source_handle` | open's dup source | sub | 1 |
| 33 | ExprToCL gen_methodcall_form + `_class_invocant_form` | invocant | pkg proto sub core handle | inline / 2 |
| 34 | ExprToCL gen_leaf, a registered handle | any | handle | inline |
| 35 | Parser2 `_rewrite_bareword_stmt` | a whole statement | sub | 1 |
| 36 | Parser `import W` | statement | sub | inline |
| 37 | TokenUtils `_list_operator_before` | print's handle word | shape, a copy | 1 |
| 38 | PExpr parse, a lone word | term | proto | inline |
| R1 | runtime `p-bareword-value` | value the compiler cannot place | image | emitted |
| R2 | runtime `%p-expr-slot-defers-to-sub` + `%p-image-bareword-names-sub-p` | filetest / stat in an eval string | image, SHAPE | 2 |

38 compile-time askers, 2 at run time.

**THE ASKERS, after the change (s556s1; #7073).**  ONE at compile time, `Pl::Bareword::kind(NAME, SLOT, SITE)`: all 38 are gone or are a slot
name at their call site (40 sites: PExpr 29, ExprToCL 6, Parser 2, Parser2 2, TokenUtils 1; the slots are data, `%SLOT`, 21 of them).  R2 is folded into R1: `not-known` is
emitted as `(p-bareword-value "NAME")`, and the filetest slot reads the same form (`%p-image-bareword-names-sub-p`); its capitals test is deleted.
Of the helpers above, `fh_bareword_shape`, `print_slot_handle`, `all_caps_shape`, `all_caps_call_guess`, `class_bareword_shape`,
`_bareword_callable_here` and the export `p-defined-fh` no longer exist.  The guard `Pl/t/bareword-one-answerer-01.t` fails on any line of `Pl/`
outside `Pl::Bareword` that reads the sub, handle or package tables for a word, or guesses from capitals (22 such lines on the base).
The table `barewords`: 2,656 -> 3,038 of 3,241 cells; no cell went from equal to differing.

NOT askers (read, then left out): `_readline_bareword_name_p` (spelling of an identifier between `<` `>`, asks nothing of the word), `_is_paren_list_term` and `_stringify_trailing_colon_package` (find the slot), `_word_is_method_name` (the slot), `require W` / `goto W` / `next W` (the slot admits one reading), `gated_keyword_at` (is a KEYWORD on, but it reads #5), `Pl/PPIExpect.pm` (the checker of PPI, no emission), `known_subs` in VarAnnotator (what a known sub DOES), `_detect_table_form` (writes the detector's table), the import and prototype merges in Parser.pm (they WRITE the records).


### `referent-kind` -- 33 open, 5 done, 4 found / 3 fixed (1.33)

**Why.** A reference is a box in a box, and so is a variable that holds a reference. `is-ref` on the outer box tells them apart only for scalar, glob and code references; `\@a` and `\%h` are a plain box round the container. The comment in `%p-wrong-referent-p` names the consequence: telling a scalar reference from a representation layer "needs a referent-kind tag on the box, which PCL does not have". So `p-ref`, `p-reftype`, `p-cast-$` and its setter, `%p-ref-referent`, `%p-scalar-referent-p` and others each work out the kind from the value's Lisp type and the number of levels, and each has notes on the case it cannot decide. The class of a blessed object has the same trouble: it may be on the variable, the wrapper, the target or in a table.

**Structural fix.** A reference type of its own with kind and referent, made only by `p-backslash` and the constructors. **Cost:** very high; it touches every value path, and element storage, `box-set` and all fasls depend on it. The tasks do not justify it now: 7 rare silent and no ordinary one. The cheap step is a single predicate, `(referent, kind)` from a value, which all dereferences call, and a `derefs` table (referent kind x way of dereferencing x strict) for #443 #2103 #2403 #1390, which are one task. **Proof:** that table.

### `magic-variables` -- 26 open, 4 done, 4 found / 3 fixed (1.33)

**Why.** Perl gives every special variable a getter and a setter on one SV. PCL has five representations: a plain cell nobody watches (`$^W`, `$/`), a box with a `p-magic-cell` (`$.`, `$?`), a symbol macro with a getter in `*computed-magic-getters*` (`$&`, `@-`), an accessor form in the compiler (`$!` is `(p-errno-string)`), and a constant (`${^LAST_FH}` is `(p-undef)`). Which one a variable has decides what works: `\$!` copies because the compiler emits a call although the runtime HAS a magic cell for `$!` (#144 #1748); a store to a plain cell is not checked or acted on (#2405 #2668 #601); a constant never changes (#1448).

**Structural fix.** One table, variable -> getter, setter, start value, and always a cell. `$!` first: the cell exists, only `%SPECIAL_VARS` has to name it. **Cost:** small per variable; `$!`, `$1` and `$&` in hot code need the direct accessor kept as an optimization for a plain read. **Proof:** `magic-vars`, variable x (read, store, `local`, `\`, alias, glob slot), about 50 rows from `%SPECIAL_VARS`.

### `builtin-answers` -- 31 open, 6 done, 5 found / 4 fixed (1.25)

**Why.** There is no common piece except its absence: each builtin writes its own false. The file operations show it. Perl answers 0 for a failing `mkdir`, `rmdir`, `rename`, `link`, `symlink` and `chdir`. Measured on this tree, PCL answers undef for four of them, the empty string for `link` and 0 for `symlink`; and `seek` on an unopened handle gives undef where perl gives the empty string. The code reads `nil`, `nil`, `nil`, `""`, `0`. `p-bool` exists and is used in some forty lines. In a condition nobody notices; printed or stored it differs. #5810 has one of these six and names its neighbours, and #5804 is the read of the whole set.

**Structural fix.** Success and failure value as data beside each builtin's arity, applied by one wrapper. **Cost:** small for the wrapper, then one line per builtin. **Proof:** two columns added to the `builtins` set: the failure value, and the value with an array argument (#5811 #5812). The rest of the cluster (`glob` quoting, version grammar, `sort`'s comparator) is single cells.

### `lexical-cell-identity` -- 32 open, 21 done, 9 found / 8 fixed (1.12)

**Why.** Named subs are hoisted out of the block where their variables live, and package sections are separate top-level forms, so a captured lexical needs a global cell. The compiler decides that by RENAMING variables in the parse tree: `__file__`, `__state__`, `__shadow__`, `__cond__`, `__emb__`, `__lex__`, `__lexsub__`. Each family has its own finder of the uses, its own vetoes and its own readers in strings and evals; `_promote_captured` alone is about 220 lines with half a dozen refusals. The review of s379 counted five scope resolvers. `Pl/Binder.pm` has replaced much of that and is why 21 tasks closed, but the renames stay: where a rename is refused, the program is refused or a cell is shared (#66 #328 #4663 #2642). The other half is one cell where perl makes a fresh one per entry (#6970 #4663 #5720).

**Structural fix.** The binding record of the Binder carries the storage decision (local, promoted, per iteration) and the emitter spells the cell from the record, so no token is renamed. **Cost:** high but divisible by family, and the fresh-cell half is separate and cheaper. **Proof:** `decl-sites`, with "captured by a closure" and "entered twice" among the columns.

### Too thin for a ratio, but found exceeds fixed

- **`tie-dispatch`** (20 open, 5 / 1). FETCH happens inside `unbox`, so its count is the number of times a function happens to look at its operand. `%p-fetch-once` repairs that where someone remembered: `ref`, `reftype`, `refaddr`. The proof is a FETCH-count column per runtime function; the fix is one read at each entry. Three of the five found are a read too many (#5770 #5772 #5773).
- **`phase-model`** (16 open, 4 / 2). There is no compilation-unit object, so UNITCHECK, "the end of this file" and "use inside a sub body" are each found by position. BEGIN bodies still pass through the old text path. #174 #1959 #2762 are one task.
- **`first-run-build`** (4 open, 3 / 1). One cause, measured: building a module's fasl evaluates its `use` lines and loading evaluates them again. The program itself was changed to run from text first (#2702); modules were not. Small cluster, silent, exactly one fix. A good member for any runtime batch.
- **`numeric-model`** (14 open, 2 / 0). The unlimited-integer choice is documented; #6200 waits for the owner. No batch.
- **`byte-strings`** (8 open, 2 / 1). All of it is #1389, a string without a byte or character flag. A decision, not a batch.

## What the table does not show

- **The newest tasks go elsewhere than the largest clusters.** Of the bug clusters, s550 to s553 filed most into `glob-stash-model` and `shipped-module-surface` (11 each), `bareword-resolution` (11), and `static-import-facts` and `size-limits` (9 each); into `handle-layer` only 4. The largest cluster is mostly an old stock.
- **The ordinary silent wrongs are spread thin.** Fifteen, over thirteen mechanisms; only `place-lowering` and `static-import-facts` have two, and the two of `place-lowering` are one bug, fixed in s553f. No single structural batch meets exit criterion 1, and structure is worth doing for the rate of new bugs, not for that count.
- **Reading a closed set worked.** `context-propagation` (3 / 10) and `overload-dispatch` (8 / 14) had one rule installed or a set read against perl, and have the low ratios. `local-forms` had its set read too and stands at 0.89, because its cells were listed rather than ported.

## The reading of s555 (three more clusters)

Read by s555p on 2026-12-25 (main f911a1ada, the code of MAIN-READY-167), because the calendar flagged them with no design task. Code and tasks were read, nothing was run; the shapes are proposals, not approved.

**`operand-grammar`** -- 31 open, 14 closed, 10 found / 14 fixed; design **#7670**. The question the vocabulary names, where an operand ends, has had one answer since s543ag, and no phase of Option B is left that would close a task. What still produces bugs is the rest of the term: the postfix chain written once for its extent and once for its reduction (3 tasks), the cast run folded by a different predicate in each arm (5), a block in term position parsed as one expression with 18 hand unwraps (3), and the indirect object decided by shape in six places where perl has one function (8, two of them behind a ruling); four more are the brace after a word and what follows a block call, and eight fit nothing. Of the three fixed in the same night #7422 was an instance, #7401 and #271 were not.

**`tap-layer`** -- 17 open, 14 closed, 9 found / 13 fixed (8 / 6 over the last four sessions); design **#7671**. Ten of the 17, and #7011 of another cluster, exist only because Test::More is Lisp functions exported from the runtime's own package: names visible everywhere (3), a calling convention that does not spread arrays (2), a module that is provided and not loaded (2), one builder with no Test2 beneath (3). Six are perl operations written a second time (`cmp_ok`'s operators first). Perl's own Test2 stack has run as text since s545b, so the reason to avoid the real modules is gone except for speed, which nobody has measured; the design lays out three shapes and the one measurement that chooses.

**`builtin-answers`** -- 35 open, 7 closed, 6 found / 5 fixed; design **#7672**. Flagged for its stock, and mostly a pile: nine tasks share a cause that spans builtins (the false value 4, the argument list flattened late 3, the omitted operand 2), ten are three single places (kv slice, glob, version), sixteen are single cells. Nine tasks are cells of a closed-set table already. The class table agreed as a structural step was built (s543ag) and says how a keyword parses, not what it answers; two columns in the `builtins` table (a failing call, an array argument) and #5804 are the next step, not a rewrite.

## The reading of s557: `interpolation-scan`

Read by s557g on 2027-01-01 (code of MAIN-READY-206); design task **#8536**, the whole of it in **`docs/interp-readers-design-s557.md`**.

69 places read the text of a literal; 15 ask the one scanner for everything, 54 have rules of their own. Most of the 54 are harmless: they ask "might this text name X?" too widely on purpose, or are the only reader of an escape. The silent wrongs sit in ONE of them, the rename (`Parser2::_interp_fixer`), which applies the rule of text to code: four silent shapes, two ordinary (#9080, #9085), all invisible to the binder, which reads the same token rightly.

**Structural fix.** One function gives the variables of a token with their places, read as the binder reads; the rename writes at them and its ten regexes go. **Cost:** small; a 38-line prototype equals the rename on 18,611 of 18,616 (token, name) pairs, and the five others are the rename being wrong. **Proof:** corpus-diff, rows for the shapes, a guard that counts escape lookbehinds outside the scanner.

**What it does not close.** Of the 20 pending tasks one is a second reader (#8811); seven already equal perl, seven are gaps of the scanner's own tables, five are about what the found code is compiled into. That part is a long tail.
