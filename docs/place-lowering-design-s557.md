# One function from an lvalue to a place (#7072; design, s557c, 2027-01-01)

Read on main `ca7e3c6dd` (MAIN-READY-205, v2-25950).  A design: nothing under `Pl/`, `cl/` or `lib/` changed.
Line numbers are of that commit.  Companion: `docs/raw-slot-verdict-design-s557.md` (s557b) owns "may this variable be a raw slot".

**Why one structural batch paid and the other did not.**  Overload dispatch was one question ("which handler does this operator call
run?").  The batch wrote one dispatcher, moved every place that asked, and no task about dispatch has been filed since.  The
builtin class table also answers one question ("where does this keyword's operand end?") and answers it rightly.  But readers that
never asked it stayed beside it: `not(X) OP Y` (#7260) and `return X or Y` (#8527) have the right class in the table and were wrong
because their reader did not look.  And its cluster held other questions, which no table of classes could close.  So two things
decide: **every asker is moved, and a test refuses a new one**; and **the promise is made for a question, not for a cluster**.
Here the question is: *what place is this expression, and how is it read, written, aliased, referenced, vivified, localized?*  Section 5 says which
tasks of the cluster are not that question.

## 0. The answer in short

- **62 askers**: 40 at compile time, 22 at run time.  **52 let an unknown shape through in silence**; 5 die or refuse, 5 only decide a licence.  Section 1.
- The disease is at the ALIAS need.  Of the 1,160 cells of `place-cross` that differ, 667 are an argument, `foreach`, `map` or `grep`; 586 of those are silent.
  Stores are mostly right or loud since #7070 made `box-set` die on what is no box.  An alias that is not taken says nothing: the consumer gets a copy.
- The compiler decides the same thing three times for one operand: before it generates (on the node), during (a flag,
  `lvalue_context`, set at 17 sites), and after (on the head of the form it got back).  The run time decides it a fourth time from the form.
- **The change**: `Pl::Place::of(NODE)` says what the place is, once, as data.  `place_form(PLACE, NEED)` writes the form from a table
  of kind x need.  A node type it does not know dies.  A cell not built is a row `gap => '#task'`, so it is counted and not silent.
- Six steps.  Together they can move at most 869 of the 1,160 cells (to 95.3 %) and close 34 of the 57 open tasks; 6 more already equal perl today.
- The first step was **built as a prototype**: `of` and nine of the compile-time predicates moved to it. Over 189 files (`perl-tests` and `lib`, 7.1 MB of emission)
  the output is the same (5b).

## 1. The askers

`silent` = an unknown shape falls through to an ordinary value (or to a scalar store) and nothing is said.  `loud` = it dies or is refused.
`safe` = it only decides a licence or an effect; "no" means the slower right path.

### 1a. Compile time

| # | asker | line | shapes it knows | unknown |
|---|---|---|---|---|
| | **`Pl/ExprToCL.pm`** | | | |
| C1 | `_gen_binary_op_form_1`, left operand of `=~`, `=`, `OP=` | 1972-2013 | element, ternary, assignment to an element | silent |
| C2 | the same, the arms of `=` by the HEAD TEXT of the generated left side | 2160-2280 | `keys`, `$#a`, globs, vector, casts, four element / slice heads, sigils | silent (hands it to `p-setf`) |
| C3 | `_call_target_kind` | 2286 | method, code, sub call | silent (not a call) |
| C4 | `_write_through_form` | 2579 | context binds, `substr` `vec` `pos`, `p-if`, elements through a reference | silent (undef; the caller keeps the value) |
| C5 | `_lvalue_target_form` | 2625 | elements, nested magic calls | silent (unchanged) |
| C6 | `_viv_container_form` | 2730 | the four element nodes | silent (unchanged) |
| C7 | `_scalar_noop_operand` | 2792 | unary `+`, `scalar(X)` | silent (the node itself) |
| C8 | `_scalar_lvalue_node_p` | 2840 | `$x`, ternary, elements, `$$r` | silent (0) |
| C9 | `_user_arg_lvalue_context` with its five predicates | 2884 | elements, ternary, short circuit, assignment to an element | silent (a copy) |
| C10 | `_short_circuit_place_arg`, `_handed_on_elem` | 2903, 2912 | elements below `\|\|` `&&` `//` | silent |
| C11 | `_ternary_place_arg` | 2933 | both arms an element or a leaf | silent |
| C12 | `_is_scalar_assign_arg` | 2951 | `$x = V`, element `= V` | silent |
| C13 | `_alias_slice_arg` | 2981 | magic calls, slices, list slice; on node AND form | silent |
| C14 | `_is_elem_lvalue_target`, `_elem_assign_target_p` | 3031, 3052 | elements, ternary with one, assignment to one | silent |
| C15 | `_ternary_list_target_p` | 3121 | aggregates, lists, slices in the first arm | silent (scalar) |
| C16 | `gen_funcall_form`: `chomp` `chop` `undef` | 3898 | none: sets the flag for any operand | silent |
| C17 | the same: what a `$` slot need not wrap | 3994 | literals, `$x`, C8, C9, C12, a cell head | silent (wraps: a copy) |
| C18 | the same: `utf8::decode`, 4-argument `substr` | 3951, 4043 | C14, C4 | silent |
| C19 | `_copy_back_args` | 4662 | a plain raw `$x` | silent |
| C20 | `_backslash_of`, `_backslash_lvalue_form` | 4985, 6726 | four element heads, magic calls | silent (a reference to the value) |
| C21 | `gen_prefix_op_form`: `++` `--`, casts | 4999 | elements, casts; `%` only under `=` or a walk | silent |
| C22 | `gen_postfix_op_form` | 5195 | the same, written again | silent |
| C23 | `_elem_box_form` (`pos` `tie` `tied` `untie`) | 5632 | elements | silent (the ordinary argument) |
| C24 | `_elem_container_key` (`exists` `delete`) | 5640 | elements, slices | silent (empty list; the caller's default) |
| C25 | `_slice_base_form`, `_slice_container_form` | 6037, 6048 | a plain aggregate; else a cast | silent (casts anything) |
| C26 | `_refgen_list_place_target`, `_gen_backslash_multi_term_form` | 6707, 6784 | by form head / by term | silent |
| C27 | `_ref_slot_form`, `_place_sigil` | 6750, 6765 | symbols, casts, `my`, one pair of parentheses | silent (`$`) |
| C28 | `_elem_setf_ok` | 4307 | element of a lexical aggregate | safe |
| | **`Pl/Parser2.pm`** | | | |
| C29 | `_void_ternary_stmts` | 8116 | a ternary statement with assigning arms | safe |
| C30 | `_alias_handed_on_form` | 15010 | ten operators over an element, by form head | silent |
| C31 | `_alias_box_form` | 15035 | a head another asker predicted | loud |
| C32 | `_local_target_item`, `_local_plan_elem`, `_local_plan_deref` | 17889, 17356, 17542 | variable, element, slice, deref, glob | loud |
| C33 | `_drop_place_p` | 18495 | four element heads | safe |
| | **`Pl/Parser.pm`**, **`Pl/Manifest.pm`** | | | |
| C34 | `_foreach_alias_rewrite`, `_foreach_single_scalar_p` | 6793, 6977 | TOKENS: element, deref element, magic call | silent |
| C35 | `_magic_lvalue_call_head`, `_foreach_magic_call_elem_p` | 6771, 6902 | TOKENS: `substr` `pos` `vec` | silent |
| C36 | `Manifest::_is_elem_place` | 385 | two heads (a statistic) | safe |
| | **`Pl/VarAnnotator.pm`** (the verdict's half, s557b) | | | |
| C37 | `_tw_mark_lvalue` | 2767 | the access chain down to its root | silent |
| C38 | `_tw_mark_magic_lvalue_args` | 2668 | `substr`, `vec` | silent |
| C39 | `_tw_alias_list_operands` | 2698 | symbol, paren, ternary, list slice, `scalar`, magic call | silent |
| C40 | `_ev_foreach_alias_list`, `_ev_foreach_ternary_slot` | 1772, 1761 | TOKENS: commas, ternary, magic call | silent |

### 1b. Run time (`cl/pcl-runtime.lisp`; all look at the FORM while a macro expands)

| # | asker | line | shapes it knows | unknown |
|---|---|---|---|---|
| R1 | `%p-copying-slice-form` | 12839 | two slice heads | safe |
| R2 | `%p-aliasing-slice-form` (`foreach` `map` `grep` `\(...)` `p-viv-slice`) | 12857 | slices, list slice, element, assigned element, ternary, magic call, `scalar` | silent (its comment: "the status quo") |
| R3 | `%p-scalar-alias-form` | 12969 | what `scalar(X)` hands on | silent |
| R4 | `%p-elem-box-head` | 12993 | four element heads | loud (`ecase`) |
| R5 | `%p-magic-lvalue-alias-form` | 13015 | `substr` `pos` `vec` | silent |
| R6 | `%p-assigned-cells-form` | 13770 | five list-assignment heads | silent |
| R7 | `p-list-=`, its own classification of each target | 13796 | placeholder, aggregate, cast, `x`, cells, `$x`, slices | silent (gives back the SOURCE value, not the cell); after an array: a Lisp type error |
| R8 | `%p-alias-expansion` (refaliasing) | 14212 | symbols, elements, backslashed sub / list | loud |
| R9 | `p-setf` | 14469 | about 25 arms | silent at expansion (`box-set` of whatever comes; dies when it runs only if that is no box) |
| R10 | `expand-autoviv`, `expand-autoviv-for-array` | 14784, 14816 | four element heads | silent (the form itself) |
| R11 | `%p-viv-root` | 14947 | symbol or not | silent |
| R12 | `%p-accessor-place-p`, `%p-head-place-p` | 14968, 15131 | 11 and 8 heads | silent |
| R13 | `%p-elem-place-form` | 15145 | element, slice, accessor, ternary, head place | silent (assumes a box) |
| R14 | `%p-assigned-element-form` | 15191 | 21 assignment heads | silent |
| R15 | `%store-back-form` (every `OP=`) | 15224 | R13's | silent |
| R16 | `p-pre++` `p-post++` `p-pre--` `p-post--`: four copies | 15726-15850 | `-box` heads but not the `-deref-box` ones, `p-cast-$`, accessors | silent |
| R17 | `p-.=` | 16443 | its own seven arms | silent |
| R18 | `p-self-append` | 16402 | four element heads | loud (`ecase`) |
| R19 | `p-undef` (compiler macro) | 16649 | slices | silent |
| R20 | `%p-open-name-form` | 27965 | `undef`, ternary, `//`, element, `shift` | silent |
| R21 | `%p-fh-place-form` | 28353 | four element heads, `p-cast-$`; no ternary, though R20 knows it | silent (unchanged) |
| R22 | `%p-with-buffer-place`, `%p-text-cell-form` | 29061, 29052 | accessors | silent (assumes a box) |

Lists that have drifted apart are where tasks come from: R16 / R17 (the `-deref-box` heads),
R20 / R21 (a ternary: #7100), C9 / C34 / R2 (an argument, a `foreach`, a `map`: #8422 #8423 #1480), C7 / C20 (`\(scalar($x))`: #4783).

`docs/ir-spec.md` 10d already lists the run-time macros' arms and calls them the IR's assembler.  That stays true: a macro maps a HEAD
to its functions.  What goes is a macro that finds out what KIND of place a form is.

## 2. The place as data

**Kinds** (closed) x **needs** (closed).  A cell is `n  w/t`: `n` = how many askers of section 1 have an arm for it, counted by reading;
`w/t` = cells of `place-cross` that differ from perl / run (this commit, one run).  `-` = perl has no such thing or refuses it.  **Bold** = no asker knows
it (n = 0).  `read` is one answerer everywhere (the node's own emitter) and is left out.

| kind | store | modify (`OP=` `++` `=~` `chop`) | alias | reference | base (vivify) | localize | `exists` `delete` |
|---|---|---|---|---|---|---|---|
| scalar variable (raw / boxed / package) | 3  0/28 | 4  0/56 | 3  0/88 | 1  0/8 | 2  4/8 | 1  0/2 | - |
| element of a named aggregate | 4  0/70 | 6  6/140 | 5  3/220 | 3  0/20 | 2  7/20 | 2  1/10 | 1 |
| element through a reference | 3  0/49 | 6  2/98 | 5  1/154 | 3  0/14 | 2  6/14 | 2  0/7 | 1 |
| `$$r` | 3  0/14 | 5  0/28 | 2  0/44 | 1  0/4 | 1  2/4 | 1  0/2 | - |
| slice | 2  6/42 | 2  5/98 | 3  8/154 | 2  0/14 | 1  1/14 | 1  0/7 | 1 |
| whole aggregate | 3  0/36 | 1  0/30 | 2  0/132 | 2  5/12 | 1  4/18 | 1  0/4 | - |
| glob, glob slot, stash element | 2 | - | 1 | 1 | - | 2 | 1 |
| `substr` `vec` `pos` | 2  0/7 | 5  2/14 | 4  0/22 | 2  0/2 | **0**  1/2 | **0**  1/1 | - |
| `$#a`, `keys` | 2  0/7 | 1  2/14 | 1  12/22 | 1  0/2 | - | - | - |
| ternary | 2  9/124 | 3  16/243 | 4  35/396 | 2  1/36 | **0**  18/36 | **0**  4/4 | - |
| `\|\|` `&&` `//` | - | **0**  7/12 | 2  118/264 | **0**  14/24 | **0**  12/24 | - | - |
| list, list slice, `x` | 1  9/78 | **0**  31/105 | 2  189/374 | 1  28/34 | **0**  17/35 | - | - |
| assignment (`=` `OP=` `++`, list `=`) | 2  53/142 | 2  52/326 | 3  130/582 | 1  20/54 | 1  25/51 | refused 20/20 | - |
| declaration (`my` `our` `state` `local`) | 2  8/73 | 2  32/156 | 2  82/252 | 2  4/24 | **0**  11/23 | 1  5/9 | - |
| `do` block, sub call | 1 | **0**  4/5 | **0**  84/110 | **0**  10/10 | **0**  4/5 | - | - |

- **85 cells exist.  14 are EMPTY, 46 are answered by two askers or more, 25 by one.**
- Wrong cells sit in both groups.  The simple kinds have five or six askers per cell and are right: many batches of fixes made them agree.
  The kinds that HAND A PLACE ON (`||`, a list, an assignment, `do`) have one, two or none, and hold 1,053 of the 1,160.
- So the finding is not "a double cell is wrong".  A double cell is **paid for**: each new operator or wrapper has to be taught to each of them.  An empty cell is a silent copy.
- 114 of the 123 cells of the base column are not about places: perl dies under strict refs, PCL lives.  Section 5.  `(X)`, `scalar(X)` (24 cells) and `values` (2) have no row: the first two are peeled (`via`), the third is an alias list.

## 3. The function

### 3a. The record (`Pl/Place.pm`, new; it emits nothing)

```perl
my $p = Pl::Place::of($xo, $node_id);     # dies: "PCL internal: Pl::Place: no kind for node type 'X'"
```

| field | |
|---|---|
| `kind` | one of: `scalar` `elem` `deref` `slice` `agg` `glob` `magic` `arylen` `ternary` `either` `list` `lslice` `rep` `assign` `incdec` `decl` `do` `call`, and `const` / `value` = no place |
| `id`, `via` | the node; the no-ops peeled on the way to it (`(X)`, `+X`, `scalar(X)`, a comma list of one) |
| `agg`, `ref`, `base`, `subs` | for an element or a slice: `@` or `%`; named or through a reference; the base NODE; the subscript NODES |
| `arms`, `items`, `target` | the children that are places themselves: of a ternary or `\|\|`; of a list; of an assignment |
| `fn`, `args` | of a magic call |
| `many` | does it give one thing or a list |

Children are node ids, not records: the caller asks again where it needs to, so nothing is computed for an operand nobody writes.

```perl
my $form = $self->place_form($p, NEED);   # Pl/ExprToCL.pm: %PLACE_FORM{kind}{need}
```

NEED is one of `value` `store` `modify` `alias` `alias_ro` (the callee is known to write no argument) `ref` `base` `local` `remove`.  A cell of the table is one of four things:

| cell | means |
|---|---|
| a sub | writes the form |
| `copy` | perl itself hands on a temporary here (`f($x . "a")`) |
| `refuse => TEXT` | perl refuses it, or `docs/not-supported.md` does |
| `gap => '#N'` | PCL copies and perl does not; the task is open.  **Every silent fall-through of section 1 becomes one of these, by name** |
| absent | dies naming kind and need |

`base` and `alias` are separate needs.  That is what two backed-out fixes of #753 were missing: one flag said "make the base" and "give the child as
a box" together, and 15 reads began to vivify.  With NEED as a parameter `lvalue_context` goes away; each step removes the sites it moves.

### 3b. What stays at run time, and why

The run time keeps ONE table of heads (`+p-place-heads+`: head -> box twin, lazy twin, writer, arguments to evaluate once), read by the macros.  It replaces the lists
in R4, R12, R14, R16 to R18 and R21.  It stays because:
- macros are also called on forms no node made: `cl/pcl-pack.lisp`, the hand-written runtime, the v1 text seam;
- whether a slot holds a box, whether an element exists, whether the callee wrote: known only when it runs (the lazy `-argbox` cell);
- a raw variable's slot is a CL place, and only a macro can write it.

### 3c. Speed: the element forms do not change

Emission on main, and with this design:

| Perl | form, before and after |
|---|---|
| `$a[$i]++` | `(p-post++ (p-aref-box @a $i))` |
| `$a[$i] += 2` | `(p-incf (p-aref @a $i) 2)` |
| `$h{$k} .= "x"` | `(p-.= (p-gethash %h $k) "x")` |
| `$h{$k} = 5` | `(setf (p-gethash %h $k) 5)` |
| `$o->{a}{$k} .= "y"` | `(p-.= (p-gethash (p-viv-container (p-gethash-deref $o "a")) $k) "y")` |

`modify` on an `elem` renders the accessor, not a box: an element stays raw in its container (`docs/boxed-aggregates-design-s455.md` 4.1).  The `elem-setf` licence
(C28) stays a question of its own, asked by the `store` cell.  A `my` variable appended in a loop stays on the string buffer (`docs/speed-review-s509.md`, lever A).
The bar of every step: these five lines are byte-identical, and the bench rows of `.=`, `++` and element stores are inside noise.
`$a[$i]++` takes the box accessor where `+= 1` does not, so it leaves a box in the slot.  Giving it the accessor may be a gain; it is no part of the steps and was not measured.

### 3d. What I need from the raw-slot verdict (s557b), in five lines

1. `verdict($name)` answers `raw` or `boxed` before any form is written, and never changes after.
2. It is computed from `Pl::Place::roots($p, NEED)`: the scalar variables that this need writes or hands out.  C37 to C40 become calls of it.
3. `roots` answers for EVERY kind, a `gap` cell included, and when in doubt names more variables, never fewer.
4. `place_form` of a raw variable for `alias` or `ref` DIES ("the verdict missed it").  Exceptions are data: `alias_ro`, and the copy-back of an unseen callee (C19).
5. `roots` is mine, the verdict is theirs.  Steps 1 and 2 need not wait for s557b: until it lands C37 to C40 stay, line 4 is a `gap`, and the cells of a plain `my` variable below `||` or `do` stay wrong (20 of step 1's 196).

## 4. The order

Cells: of the 1,160 in `place-cross` (main: 4,966 of 6,126 equal, the same 1,160 as on 2026-12-27); rows: of the 43 that differ in `places` outside `lvsub` (1,303 of 1,405 equal).
Both are upper bounds: a cell that a step reaches can show a second cause behind it.

| step | consumer moved | askers gone | lines, about | cells | rows | tasks closed by construction |
|---|---|---|---|---|---|---|
| **1** | the argument of a user call (three call forms) | C7-C15, C17 | +260 -230 | 196 | 2 | #8423 #2876 |
| 2 | the list of `foreach` `map` `grep` `first` `sort` | C30 C31 C34 C35, R2 R3 R5 | +150 -330 | 278 | 4 | #165 #1008 #1353 #1480 #7873 #7875 #8141 #8422 |
| 3 | `\` in every spelling, prototype slots, refaliasing | C20 C26 C27, R8 | +140 -220 | 74 | 0 | #4742 #4783 #4823 #6664 (and #7813 #1683) |
| 4 | the targets of a list assignment | R6 R7's classification | +200 -260 | 178 | 0 | #1452 #7850 #8421 |
| 5 | modify: `OP=` `++` `=~` `chomp` `chop` `undef`, 4-argument `substr` | C1 C4 C5 C16 C18 C21 C22, R12-R19 | +220 -420 | 118 | 11 | #2765 #6241 #7097 #7571 #8203 #8204 #8420 |
| 6 | `=`, the vivified base, `local`, `exists` / `delete`, the handle and buffer operands | C2 C3 C6 C23-C25 C32, R9-R11 R20-R22 | +250 -450 | 25 | 15 | #753 #1663 #5663 #6640 #7095 #7099 #7100 #7170 #7645 #8211 (and #7096) |
| | | | | **869** | **32** | **34** of the 57 |

C19, C37 to C40 belong to the verdict.  C28, C29, C33, C36 and R1 are licences and stay; C33 and C36 read the head table.

**STATUS, step 1 (s557d, 2027-01-01, generation v2-26225): DONE.**  C8 to C13, C15, C17 and C19 are gone; C7 and C14 are readings of `of` (for `\`, `=~` and `OP=`: steps 3 and 5); the `utf8` half of C18 is gone; C38 reads `Pl::Place::handed_on`.
What the next step finds, beyond 3a and 3b:
- `gen_node_form` renders a node named in `{_arm_need}` by `place_form`: a composite place (`_place_arms`) names the operands it hands on and generates itself as always.  No generator knows about needs.
- The needs are `alias`, `alias_fixed` (the FIXED rendering of 4a) and `alias_ro`; the third argument ONE is a `$` prototype slot.
- `do { X }`: the block is compiled before its consumer is known, so the tree keeps the generator of its one expression (`block_tail`, `Parser2::_note_tail_expr`) and the consumer writes that expression anew, in place.  `map` and `foreach` blocks can keep theirs the same way.
- A write-through cell (`substr`, `vec`) over a raw-slot variable DIES at the write, where the copy was silent: whoever renders one below an operator must have its target boxed (C38).
- A native runtime sub with a fixed lambda list (`utf8::decode`) takes ONE cell, never the vector of a one-index list slice.

**STATUS, step 2 (s557s, 2027-01-01, generation v2-26700): DONE.**  C30, C31, C34, R2, R3 and R5 are gone; C35 (`_magic_lvalue_call_head`) is left to one caller, VarAnnotator's token walk of a foreach list.  The needs are `item` and `item_ro` (a foreach whose body writes no item).
What differed from this design:
- **Two rules of creation, not one.**  A list walked as items (foreach, map, grep, `\(...)`, a sort with a comparator perl keeps) creates a missing element as it is BUILT; what an operator, `sort LIST` or `reverse` hands on is a read-only undef.  So `item` is a need of its own beside `alias_fixed`.
- **perl's answer for `do { ...; X }` of several statements is a copy**; only the block of one statement is its place.
- **R2 to R5 were four things**: the rewrite of elements, of `scalar`, of LVs, and of slices.  Only the last is left, `p-viv-slice`, and it takes slices alone.  With the rewrite gone `p-grep` and its siblings and `p-refgen-list` are functions; `p-map` stays a macro for its BLOCK (#2515 #3122).
- **#1480 was left** (the brief): it is the one word `item` in the row `arylen` -- the cell `_place_magic_cell` exists -- and array.t 172.
- **#9180 was not closed**: it is the same in a foreach and a map list, but the record has no evaluation order yet; the array beside the slice would have to be flattened before the slice runs.
What step 3 (`\`) finds: both `p-refgen-list` sites ask the table already; C7 is still a reading of `of` for `\X`, and `\do { $f }` is right through VarAnnotator's `_ev_do_tails`; C20, C26, C27 and R8 are untouched.

**Why this order.**  The alias need comes first: it holds 586 of the 925 silent cells, and moving it touches no store.  Arguments before lists,
because their askers already work on nodes and sit in one file; the lists have to come up from tokens and from macros.  Stores come last: they
are right today, so a mistake there can only cost.

**Already equal to perl, found on the way.**  The reproducers of **#258 #967 #1492 #1922 #2638 #8140** print what perl prints on this commit.  Read each task's other shapes, then close them.

**For every step:**
- *Two commits.*  (a) The consumer asks `of` and `place_form`; every difference to perl stays, as a `gap` row: no cell, no emission byte may move.  (b) The gaps are filled.
- *corpus-diff*: (a) IDENTICAL.  (b) only the shapes the step names.  Ordinary programs do not write them, so a diff outside a handed-on place is a mistake.
- *Tables*: both, whole; NEW = 0.
- *Guard*: `Pl/t/place-one-answerer-01.t` (4b).

**The case a wrong build breaks:**

| step | |
|---|---|
| 1 | `op/or.t` 11 and 12: under `\|\|` an operand wants the LAZY cell; a box creates the key.  `f($h{zz})` with a reading callee must not create `$h{zz}`.  An invocant stays a value read (#7874) |
| 2 | `for ((@a)[8])` must not grow `@a` (#4682); `for (1, $x)`: the literal stays read-only; `sort` in an `my @l = ...` must not box its elements (the bench row `sort`) |
| 3 | `\(@a)` is one reference for each element, `\@a` one; `\my @a` |
| 4 | `($a, $b) = ($b, $a)`; `my ($x, $y) = @_` must keep its fast path (emission identical); a count in scalar context |
| 5 | `$x .= $x`; `$h{$k} .= f()` where f changes `%h`; a tied element is fetched once; `"$s" =~ tr/a-z//` counts and creates nothing |
| 6 | `if ($h{a}{b})` creates `$h{a}` and not `{b}`; `exists $h{a}{b}`; `keys %{ $h{x} }` against `%{ $h{x} }` in a condition |

Evaluation order is one rule of the record in steps 5 and 6, not an arm: for `=`, perl runs the value, then base and subscripts; for `OP=`, base and subscripts,
then the value, and reads the old content last.  `(p-.= ...)` has that as `%p-.=-operand-form`, for itself alone; #2765 #6241 #6640 #8203 are its absence elsewhere.

### 4a. Step 1, as a brief

**Subject.**  The argument of `f(...)`, `$obj->m(...)`, `$code->(...)`: `gen_funcall_form` (3895-4010, only for a user sub), `gen_methodcall_form` (4816-4824), `gen_ref_funcall_form` (4870-4878).

**Commit (a), a pure move.**
1. `Pl/Place.pm`: `of`, as in 3a, for every node type the emitter knows: the 27 handler names of `ExprToCL` (114-140), the operators (`\|\|` `&&` `//` `or` `and` = `either`;
   `TokenUtils::is_assign_op` = `assign`; `x` = `rep`; every other = `value`), and the leaf classes.  `value` is a written list, not an `else`.
   A `progn` or `tree_val` with one child is `via`; with more it is a `list`.  An `a_ref_acc` over a `tree_val` or `progn` is an `lslice`.
2. `%PLACE_FORM{*}{alias}` and `{alias_ro}` in `ExprToCL`, and one sub `_user_arg_form($kid, $callee)` = `of`, then `place_form`, which the three call forms use in place of
   the four calls each makes now (`_scalar_noop_operand`, `_user_arg_lvalue_context`, `gen_node_form` under the flag, `_alias_slice_arg`).
   `alias_ro` when `sub_info` says the callee writes no argument.  It differs from `alias` for an element through a reference and for `either`, and for nothing else: that is main's rule today.
3. A `$` prototype slot asks the record: `many` = 0 and a place, or a constant: no `p-scalar`.  The list at 3994 goes.
4. C7 to C15 are deleted.  What `\`, `=~` and `=` still need of them (`_scalar_noop_operand`, `_ternary_lvalue_id`, `_is_elem_lvalue_target`, `_handed_on_elem`) becomes one-line readings of `of` until steps 3 and 5.
5. Gap rows: `list` #8423, `rep` #7873, `lslice` under `$` #2876, `do` #1008, `either` with a variable operand #165, `assign` in a ternary arm and a third store #8421, list `assign` #7850, `deref` over a call #8204.

Bar of (a): `corpus-diff` and `emission-ab lib/**/*.pm` IDENTICAL; both tables with no cell moved.

**Commit (b), the gaps of the argument.**

| kind | the form |
|---|---|
| `list` in an argument | its items are arguments: each item's own `alias` form, spliced (`f(($h{a}, $x))` = `f($h{a}, $x)`) |
| `either` | as today: `p-\|\|` hands on the cell it chose.  New: a missing element is a FIXED cell (below).  A plain `my` variable waits for `roots` |
| `do` | the block's last statement renders `alias`; the others are as today; a missing element is a fixed cell.  Only a `do` of one expression statement; more stays a gap |
| `rep` | `p-list-x` over the items' lazy cells, not their values: perl repeats the alias |
| `lslice` | already `p-viv-slice`; its items render `alias`, missing ones as a fixed cell |
| `assign` as an arm | `store` with the element's box as its value, no flag held while the right side is generated (that is #8420) |
| `deref` over a call | the box, through the head `p-cast-$-box`, which exists |

**Two cells for a missing element** (probed, perl 5.40.3).  The callee writes `$_[0] = 7`:

| | perl | PCL today |
|---|---|---|
| `w(($h{z}, 1))`, `w(($h{z}) x 2)` | creates the key | writes a copy |
| `w($c ? $h{z} : 1)` | creates the key | the same |
| `w($c && $h{z})`, `w($h{y} \|\| $h{z})` | dies, "Modification of a read-only value attempted" | creates the key |
| `w(do { $h{z} })`, `w(($h{z}, 1)[0])` | dies, the same | writes a copy |

So `alias` has two renderings of a missing element, and the WRAPPER decides: `lazy` (the `-argbox` head) below a list, `x` and a ternary; `fixed` below `either`, `do` and a list slice.  `fixed` is
the one new run-time head of this step: the element's box when it exists, else a read-only undef.  The kind table holds the word, so `foreach` takes it in step 2 (#7875).

Gaps left for step 4: `assign` of an assignment, list `assign`.
Bar of (b): the 196 argument cells (`#8423` 40, `#1008` 32, `#8141` 27, `#2876` 26, `#165 #8422` 26, `#7873` 24, the ternary arm of `#8421` 21), less the 20 that wait for `roots`, and the rows `callref` x `argwrite`, `methwrite`.
Probes first, perl / base / tree: the breaking cases above, each also with a callee that only reads, and with a raw `my` variable as the other operand (the verdict must have boxed it: C39 has no `either`).
The bench rows with a call in the loop must be inside noise: a plain `$x` argument takes two hash reads more at compile time and none at run time.

### 4b. The guard, `Pl/t/place-one-answerer-01.t`

Model: `Pl/t/bareword-one-answerer-01.t`.  It lands with step 1 and is tightened by each step.
1. **Answers.**  A table of source text -> `kind` and fields, one row for each node type.  A made-up node type dies, naming itself.
2. **No second answerer at compile time.**  No line of `Pl/` outside `Pl/Place.pm` compares a node's type with an access type
   (`/_acc\b/`, `slice_`), or a generated form's head with an element head (`p-(aref\|gethash\|aslice\|hslice\|cast-)`).  A count for each file is allowed; **a step lowers it, nothing raises it**.
   On this commit: `/_acc\b/` stands on 62 code lines of `Pl/` outside `PExpr.pm`.
3. **The run time.**  A head of `+p-place-heads+` in a quoted list or a `case` of a macro outside the table fails.  From step 5.
4. **The gaps.**  The `gap` rows of `%PLACE_FORM`, read from the code: every `#N` is an open task (as `verdict-register-01.t` does it).  Their number is the remaining work.
5. The guard finds an asker put back: two lines of the base, as text.

## 5. What it will not close, and the cost

### 5a. Of the 57 open tasks

| tasks | what they are instead |
|---|---|
| #258 #967 #1492 #1922 #2638 #8140 | the reproducer equals perl already |
| #930 | `:lvalue` subs (ns-lvalue-subs, 59 rows of `places`): what a CALL returns |
| #1543 #2404 | a die under strict refs: what a deref does with undef.  With it the 100 `#2103` cells |
| #1481 | `delete` gives a copy of the removed cell: a run-time function |
| #261 #396 | where `pos` is kept when an element is reached by two ways (#261's shape as I read it is right today, #396 is not) |
| #1871 | `$#a` of a freed array: lifetime.  Its `foreach` half closes with step 2 |
| #209 | `scalar substr $s, 3, 2` as an argument: the no-op peel reaches it, so step 1 may close it; its paren-less operand was not read |
| #7172 | `chomp` of a lazy cell writes when there is nothing to remove.  With it the 33 cells of #7098 (`chop` and `tr` on undef): the OPERATOR's answer |
| #7853 #7874 | read-only match variables; the cost of an aliased invocant |
| #7962 #8207 | when `.` reads an operand; how often a tied or overloaded base is asked |
| #8232 #8233 | the context of a subscript; the parse of `$cr->(){k}` |
| #6923 | the run-time reader of `${*$fh}` as a box has no glob arm |
| #735 | a warning from File::Temp, never reduced |

Not reached in `place-cross`, 291 cells: a refused `local` inside an expression 116 (ns-local-rare-forms), strict refs 100, #7098 33, cells that name one place twice 22, others 20.

All of this is rare code: no open task of the cluster is ordinary, and the reading of 2026-12-27 found none of the new causes in the samples.  **So the batch does not pay by the
open list.  It pays if the next ordinary one does not come**: 15 of the 43 tasks it would have made impossible were ordinary (`docs/details-plan-s556.md` 8b), 7 of them met by a program.

### 5b. The cost

Measured with the prototype: `Pl::Place::of` (103 lines) and nine predicates of C9 to C11, C13, C14 and `_ternary_lvalue_id` turned into readings of it
(`ExprToCL.pm` 71 lines shorter).  It is the heart of commit (a), not all of it: the three call forms still make their four calls.

| | base | prototype |
|---|---|---|
| emission, 111 `perl-tests` + 78 `lib` files, 7.1 MB | | **the same**: 187 files byte for byte; `IO.pm` and `concat.t` differ only in the trees' path length and in Perl's own line numbers |
| wall time of the whole A/B (one pair after another) | 352.7 s | 354.8 s |
| `lib/Math/BigInt/Calc.pm`, CPU, 7 runs, minimum / median | 6.95 / 8.89 s | 6.54 / 7.88 s |
| `lib/Data/Dumper.pm` | 2.54 / 2.91 s | 2.60 / 2.91 s |
| calls of `of` in the two files | | 1,420 and 377 |

So the compile time is inside the noise (the box was loaded: differences under 10 % cannot be read from it), and emission size does not move in a pure step.
The prototype is in the batch's scratch directory, not in the tree.

Not measured: the run time of any step (no runtime code was written; the measurement is the bench before and after step 1 (b) and step 5); the emission size after (b) (only handed-on places grow; the measurement is
`corpus-diff` at (b)); how many cells show a second cause (the measurement is `place-cross` after each step).

### 5c. What would make it fail

- **Stopping after step 2.**  Then there are two systems, and this is the class table again.  Steps 1 to 3 are a whole for the alias and reference needs; that is the earliest place to stop.
- **Filling gaps in the move commit.**  A difference in the tables could then be either.
- **Making the store side loud in the same batch.**  #7070 did that and brought two loud regressions in a day (#7740, #7742).
