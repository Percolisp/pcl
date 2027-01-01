# An error nobody catches: which ones are perl's, and the census of the runtime's raises

Task #1427, s557y.  The normative rule is `docs/ir-spec.md` §7.5 (what an
uncaught die prints, its exit status) and §6.3c (`$SIG{__DIE__}`); this page is
the census behind it and the rule for the next `error` somebody writes.

## The two kinds

- **A PERL DIE**: the program did something perl dies for, or valid Perl met
  something PCL refuses at run time (`docs/not-supported.md`).  Raise it with
  `%p-die-error` (or `p-die`, which takes perl's argument list; or a helper
  over them: `%p-not-a-ref`, `%p-deref-undef`, `%p-unsupported-value`).  It is
  trappable, calls `$SIG{__DIE__}`, and uncaught it prints ONE line with
  ` at FILE line N.` and exits `$! || $?>>8 || 255`.
- **AN INTERNAL ERROR**: a missing case over a closed set, a malformed emitted
  form, a broken installation -- a PCL bug.  Raise it with `error` (rule 12).
  SBCL prints it with a backtrace and exits 1.

The location comes from the location registers.  A fatal raised through
`%p-die-error` used to print none when nothing caught it (`$@` had it):
`%p-uncaught-die-text` adds it now, as the hook runs before anything unwinds.

**A raise is never a `warn` and a false answer** where perl dies: an unknown
`open` mode and a failing `tie` constructor were, and the program went on.

## The census (main `e6cef4d3c`; every `error` `warn` `cerror` `signal` `assert` `check-type` `ecase` `etypecase` form in `cl/*.lisp`)

177 sites.  `handler-case` clauses, condition superclasses and lambda lists
that merely contain the word `error` are not sites.

| class | sites | what they are |
|---|---|---|
| internal | 138 | 52 `ecase` / `etypecase`; 74 invariants (emitted shapes, tables, frames, wire format); 11 installation faults; 1 unreachable (`localtime_r failed`: the range test comes first) |
| perl | 14 | the table below |
| refusal | 3 | `%p-unsupported-value` (2 forms), `%p-glob-place-unsupported`: valid Perl PCL refuses |
| re-raise / the door | 14 | a handler handing a caught die on; `%p-die-error` and `p-die` themselves |
| caught | 6 | signalled to a handler in the caller (socket errno, `kill`, a stream read error, a regex compile error, `eval STRING`'s compile refusal) |
| unsure | 2 | see below |

`pcl-pack`, `pcl-mro`, `pcl-warnings`, `pcl-uniprops` and the skip registry
have none.

| family | perl sites | the one-line program | perl | before |
|---|---|---|---|---|
| dereference | 3 | `sub u { undef } ${ u() } = 5;` | dies, 255 | backtrace, 1 |
| overload | 2 | `use overload "+" => 5; $o + 1;` | dies, 255 | backtrace, 1 |
| open mode | 2 | `open(my $f, "zz", "x");`, and on `\$s` | dies, 255 | a warning, the program went ON |
| tie | 1 | `tie my $x, "NoSuchClass";` | dies, 255 | a warning, the program went ON |
| require | 2 | `require "syntax-error.pl";` | dies, 255 | backtrace, 1 |
| Carp stubs | 2 | `Carp::croak("bad")` with no `use Carp` | dies, 255 | backtrace, 1 |
| sysopen | 1 | `sysopen(F, "x", 3)` | LIVES (open(2) decides) | backtrace, 1 |
| substr | 1 | `substr($s,0,1,"x") = 1` | compile error | NOT CONVERTED: invalid Perl, seen only through `eval STRING`, which traps it; the raise sits in a macro's expansion |

Two of the three dereference sites are in `(setf p-$)`, which nothing emits.

The probes also met perl fatals that were raised by SBCL ITSELF, with no
`error` form to count: `$#{$hashref} = 3`, `local $aref->{k}`, `local
$hashref->[0]`, `require undef` and `require ""` are converted with their
families.  Still SBCL's own text: `use integer` with a zero divisor and a NaN
subscript (#9300), `next LABEL` with no such loop (#1746), `local $undef->{k}`
(#8873; perl lives).

**Unsure**: `refaliasing target not supported` (raised while a macro expands;
no probe reached it; a `\`-target that the compiler accepts and the macro has
no arm for decides it) and `p-=~`'s `Unknown regex operation type` (a WARNING
and false, against rule 12; matching against a reference, a code ref, undef or
a call all answer as perl, so no probe reached it).

## The internal half: measured, not decided

The owner's rule of s494 (`docs/not-supported.md` ns-error-text) says
an uncaught error of ANY kind is one line and the backtrace sits behind
`PCL_BACKTRACE=1`.  Who would notice:

- **Nothing keys on exit status 1.**  The samples compare with the WANTED
  status (`PCLRosetta::class_of`), the sweep asks "non-zero and not TAP's".
- **Two readers key on the TEXT** `Unhandled ...` / `debugger invoked`, to name
  a crash: `tools/sweep-perl-tests.pl` and `tools/run-perl-suite.pl`.  Neither
  decides a verdict by it.
- **How many rows show it**: the sweep 0 rows of 108 files (no CRASH; 9 PARTIAL files); the companion's blessed run 1 of 528
  files (a stack exhaustion, which has its own path); Rosetta 0 of 650; the
  eleven other samples of round s556z 14 programs, 5 of them sites converted
  here, which leaves 9 (4 unbound variables, 2 type errors, 2 argument counts,
  1 form compiled with errors).
