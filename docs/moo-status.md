# Moo support status (PCL)

**As of s550b (2026-12-12), measured** (first measured s548e).  Moo's own test suite
(`Moo-2.005005-0`, 71 files under `t/`, 841 rows under perl 5.40.3, all
passing, no skips; `xt/` is author-only and is not run) is on the CPAN board
since s548e, so this page is a measurement, not a recollection.  The June text
(s253c) said "essentially all of everyday Moo runs"; the suite shows what that
covered and what it did not.  The rows and their causes are
`baselines/cpan-board14-fails.tsv` (dist `Moo-2.005005-0`); the census is in
`docs/session-log.md` `## Session s548e`.

**Moo alone under PCL (the s550b tree, on main `b545ceb7`, generation v2-19300):**
55 PASS / 10 PARTIAL / 6 FAIL / 0 TIMEOUT / 0 SKIP of 71 files, 748 rows ok /
40 not ok (perl: 841 ok; s548e on MAIN-READY-140: 49 / 14 / 8, 712 / 34 -- s550b
fixed the three ordinary causes below, and croak-locations.t now runs 26 rows
instead of 3, so its location rows are counted).  Moo takes its PURE-PERL accessor path
under PCL (`$Method::Generate::Accessor::CAN_HAZ_XS` is 0: Class::XSAccessor is
XS and does not load, `docs/not-supported.md` ns-xs); perl uses
Class::XSAccessor.  Moo, Role::Tiny, Class::Method::Modifiers and Sub::Quote /
Sub::Defer are transpiled from text like any module (Moo from the dist's
`lib/`, the others from the oracle perl's site_perl; the dist's `lib/` and the
installed 2.005005 gave identical tables).

## What the suite shows working

The 55 files that pass whole cover: construction and
`Moo::Object`'s `new` / `does` / `BUILDARGS`; `BUILDARGS` of a class's own and
`FOREIGNBUILDARGS` (buildargs.t, foreignbuildargs.t); `has` with `is => 'ro' |
'rw' | 'lazy' | 'rwp' | 'bare'`; defaults (plain, CODE, Sub::Quote'd), builders,
`required`, `init_arg`, predicates and clearers, triggers; `isa` and `coerce`
with a CODE value and with an OBJECT (a blessed constraint that overloads
`&{}`, Type::Tiny's kind; an object that does not is rejected as perl rejects
it: coerce-1.t, method-generate-accessor.t); `BUILD` / `BUILDALL` and a
sub-constructor; `extends` between Moo classes (C3 included) and from a non-Moo
parent, also one whose name has `::` (extends-non-moo.t); roles -- `with`,
`does`, `requires`, role attributes, composition into roles and classes,
conflicts, roles declared inside an anonymous block (mutual-requires.t);
`around` (stacked through roles, on `new`), `before` and `after`; `handles`
with an array or a hash; `has '+attr'`; `no Moo` followed by a later `use Moo`
(use-after-no.t).  A `handles` naming a role, and currying, are in
accessor-handles.t, which dies whole on the curried case (#6306): not shown
either way.

## What fails, by cause (the board's blessed rows carry these keys)

| cause | what | rows |
|---|---|---|
| NS:ns-caller-fidelity (#233; until s555aa #1360, #5101, both fixed) | the missing frame of an anonymous sub (12 rows since s555aa): croak-locations.t names the test's own line or its helper's instead of the eval text's `#line` file (15 rows, 14 of them new since s550b let the file run past row 3; isa-interfere.t 1) | 16 |
| NS:ns-destroy-gc (#2370) | `DEMOLISH` runs at exit, not at scope exit or `undef $obj` | 7 |
| ~~NS:ns-no-module-unimport (#5602)~~ FIXED s552i (#6842) | `no Moo;` / `no Moo::Role;` / `no Moo::sification;` run the unimport | 0 |
| NS:ns-weaken-no-free | `weak_ref` attributes never turn undef (no reference counts) | 6 |
| ~~#6306 (NS:ns-eval-multi-package)~~ FIXED s551e | curried delegation (`handles => { n => [m => @args] }`) and `do FILE` of a two-package file compile: accessor-handles.t 14 of 14; accessor-weaken-pre-5_8_3.t runs its `do`'d file (accessor-weaken.t's own 7 rows) and then dies on done_testing's undef (NS:ns-tap-layer-rare) | 0 (1 *ABORT*) |
| NS:ns-strict-refs | the compile-time half of `strict subs`: a broken module's bareword compiles, so loading it does not die | 2 |
| NS:ns-mro | always C3: a DFS-legal `extends` list dies (moo.t); `next::method` is not provided (non-moo-extends-c3.t, whole) | 2 files |
| NS:ns-b | B::Deparse (overloaded-coderefs.t deparses a constructor) | 1 file (whole) |
| NS:ns-live-stash-hashes | `$Pkg::{name} = sub {...}` is lost | 1 |
| #6300 #6307 #6308 | rare: an @INC hook cannot hide a must-win shim; `weaken` of an assignment; a `$^X` child given PCL's lib/ (a decision) | 3 |

Fixed in s550b, with the rows that left the board: #6305 (`$o->A::B::SUPER::new`
with a `::` class name died, so a Moo class named `My::Kid` extending a non-Moo
class could not be constructed: 3 rows, buildargs.t / extends-non-moo.t /
foreignbuildargs.t whole), #6302 (`\&$v` of a non-CODE reference neither died
nor applied a `&{}` overload: an object constraint became a call of a sub named
`HASH(0x..)`: 6 rows), #6301 (a `use` inside an anonymous block ran at the
file's section head, so a role declared in `exception { package R; use
Moo::Role; ... }` counted its methods as non-methods: 2 rows).  #6303
(`Carp::format_arg` is missing from PCL's Carp) and #6304 (a BEGIN in an
anonymous sub in eval text) are still open but no longer hold a Moo row.

## The June list, re-read

1. *Identifier collisions with CL builtins* (`package Car`, `has log`): fixed
   long ago; a `package Car; use Moo; has log => ...; has list => ...` program
   prints what perl prints (probed s548e), and no row of the suite shows it.
2. *Native array/hash delegation* needs Sub::HandlesVia under perl too: still
   not a PCL gap.
3. *Module compile-load double execution*: every module is compiled once since
   s540d (`docs/caching.md`).
4. *DESTROY / DEMOLISH*: `DESTROY` runs at program exit since s538b; at scope
   exit it is #2370, parked by the owner (the 7 rows above).
5. *Type::Tiny / coercions*: the suite's CODE constraints and coercions pass,
   and since s550b (#6302) its OBJECT constraints and coercions (Type::Tiny's
   kind: a blessed object that overloads `&{}`) pass too.

## Bottom line

Everyday Moo -- classes, attributes, roles, modifiers, plain delegation, object
constraints, a Moo subclass of a non-Moo class, roles declared inside an
anonymous block -- runs.  The three ordinary holes the suite found in s548e
(#6302, #6305, #6301) are fixed (s550b); what fails now is listed divergences
(caller locations, DEMOLISH timing, `no MODULE`, weak references, C3 only and
no `next::method`) or rare spellings.
