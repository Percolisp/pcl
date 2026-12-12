# Moo support status (PCL)

**As of s548e (2026-12-12), measured.**  Moo's own test suite
(`Moo-2.005005-0`, 71 files under `t/`, 841 rows under perl 5.40.3, all
passing, no skips; `xt/` is author-only and is not run) is on the CPAN board
since s548e, so this page is a measurement, not a recollection.  The June text
(s253c) said "essentially all of everyday Moo runs"; the suite shows what that
covered and what it did not.  The rows and their causes are
`baselines/cpan-board14-fails.tsv` (dist `Moo-2.005005-0`); the census is in
`docs/session-log.md` `## Session s548e`.

**Moo alone under PCL (main `9b7ba11c` = MAIN-READY-140, generation
v2-19100):** 49 PASS / 14 PARTIAL / 8 FAIL / 0 TIMEOUT / 0 SKIP of 71 files,
712 rows ok / 34 not ok (perl: 841 ok).  Moo takes its PURE-PERL accessor path
under PCL (`$Method::Generate::Accessor::CAN_HAZ_XS` is 0: Class::XSAccessor is
XS and does not load, `docs/not-supported.md` ns-xs); perl uses
Class::XSAccessor.  Moo, Role::Tiny, Class::Method::Modifiers and Sub::Quote /
Sub::Defer are transpiled from text like any module (Moo from the dist's
`lib/`, the others from the oracle perl's site_perl; the dist's `lib/` and the
installed 2.005005 gave identical tables).

## What the suite shows working

The 49 files that pass whole (585 rows) cover: construction and
`Moo::Object`'s `new` / `does` / `BUILDARGS`; `has` with `is => 'ro' | 'rw' |
'lazy' | 'rwp' | 'bare'`; defaults (plain, CODE, Sub::Quote'd), builders,
`required`, `init_arg`, predicates and clearers, triggers; `isa` with a CODE
constraint and `coerce` with a CODE coercion (also quoted); `BUILD` /
`BUILDALL` and a sub-constructor; `extends` between Moo classes (C3 included)
and from a non-Moo parent whose name has no `::`; roles -- `with`, `does`,
`requires`, role attributes, composition into roles and classes, conflicts;
`around` (stacked through roles, on `new`) and `after` (on deferred subs);
`handles` with an array or a hash; `has '+attr'`; `no Moo` followed by a later
`use Moo` (use-after-no.t).  `BUILDARGS` beyond `Moo::Object`'s is in
buildargs.t, which runs 38 rows and then stops on #6305; `before` appears only
there (Class::Method::Modifiers' own suite on the board covers all three
modifiers).  A `handles` naming a role, and currying, are in
accessor-handles.t, which dies whole on the curried case (#6306): not shown
either way.

## What fails, by cause (the board's blessed rows carry these keys)

| cause | what | rows |
|---|---|---|
| #6302 | `\&$v` of a non-CODE reference neither dies nor applies a `&{}` overload: every blessed `isa` / `coerce` / `default` object -- a Type::Tiny constraint -- becomes a call of a sub named `HASH(0x..)`, and an invalid one is not rejected | 6 (coerce-1.t stops) |
| #6305 | `$o->A::B::SUPER::new` with a `::` class name dies: a Moo class named `My::Kid` that extends a NON-Moo class cannot be constructed | 4 files (2 whole) |
| #6301 | a `use` inside an anonymous block runs at the file's section head: a role defined in `exception { package R; use Moo::Role; sub m {} }` counts `m` as a non-method | 2 |
| #6306 (NS:ns-eval-multi-package) | curried delegation (`handles => { n => [m => @args] }`) and `do FILE` of a two-package file are refused | 2 files (whole) |
| NS:ns-no-module-unimport (#5602) | `no Moo;` / `no Moo::Role;` do nothing | 5 |
| NS:ns-weaken-no-free | `weak_ref` attributes never turn undef (no reference counts) | 6 |
| NS:ns-destroy-gc (#2370) | `DEMOLISH` runs at exit, not at scope exit or `undef $obj` | 7 |
| NS:ns-caller-fidelity (#1360, #5101) | croak locations from eval-defined subs and from a BEGIN body | 3 |
| NS:ns-strict-refs | the compile-time half of `strict subs`: a broken module's bareword compiles, so loading it does not die | 2 |
| NS:ns-b | B::Deparse (overloaded-coderefs.t deparses a constructor) | 1 file (whole) |
| NS:ns-live-stash-hashes | `$Pkg::{name} = sub {...}` is lost | 1 |
| NS:ns-mro | always C3: a DFS-legal `extends` list dies | 1 file |
| #6300 #6303 #6304 #6307 #6308 | rare: an @INC hook cannot hide a must-win shim; `Carp::format_arg`; a BEGIN in an anonymous sub in eval text; `weaken` of an assignment; a `$^X` child given PCL's lib/ (a decision) | 5 |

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
5. *Type::Tiny / coercions*: the suite's CODE constraints and coercions pass;
   an OBJECT constraint (Type::Tiny's kind) fails on #6302.

## Bottom line

Everyday Moo -- classes, attributes, roles, modifiers, plain delegation --
runs.  The ordinary holes the suite found are #6302 (object constraints, so
Moo + Type::Tiny), #6305 (a Moo subclass of a non-Moo class with a `::` name)
and #6301 (a role or class declared inside an anonymous block); the rest are
listed divergences or rare spellings.
