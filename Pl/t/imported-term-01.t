#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# imported-term-01.t — task #365: an IMPORTED `()`-prototype sub is a TERM.
#
# `sub pi () {…}` makes the bareword `pi` a term in perl, so `2 * pi` is
# 2 * pi(), `print pi, "\n"` prints the number, and `pi + 1` is pi() + 1.
# PCL printed the STRING "pi" after an operator or a comma (`2 * pi` was 0)
# and read the head of an expression as a LIST OPERATOR (`pi + 1` parsed as
# pi(+1)) — the #266 classifier answering from an ABSENCE of knowledge.
#
# THE CAUSE WAS THE `use` SEAM, NOT THE TERM READING (measured s438c, and it
# is the opposite of where the task pointed).  `Parser::_merge_module_
# prototypes` imported a module's prototype only when it affected code
# generation — a block arg, or a parameter SLOT (`$`, `\X`, `@`, `%`) — or
# when `export_names` listed it.  A `()` prototype has no slots, and
# `export_names` reads literal `qw()` out of `@EXPORT`/`@EXPORT_OK`, which real
# modules build from variables:
#
#     my @trig = qw( pi tan … );                       # Math::Complex
#     our @EXPORT = (qw( i Re Im … atan2 ), @trig);
#
# so `pi` reached @EXPORT through @trig and the scan never saw it (and
# Math::Trig re-exports it from there, which is the reported case).  Following
# that would mean interpreting the module's own code; the fix keys on the
# PROTOTYPE instead — an empty one is a PARSE fact, so it crosses a `use` on
# the same footing as a block prototype.
#
# ONE PREDICATE, `Pl::Environment::proto_is_zero_arg`: Pl::Bareword's fact `term'
# (does this bareword parse as a term?) and the merge (must this prototype
# cross a `use`?) had drifted into two copies of the record test, which is what
# let this through.
#
# Emission is IDENTICAL across the four populations with the fix in (951 files
# A/B'd, 0 DIFF, plus corpus-diff over the 111), so no corpus guards it: these
# rows are the guard.  The fixture builds its @EXPORT the way Math::Complex
# does, so the row tests the MECHANISM and not one CPAN module's spelling.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use File::Path qw(make_path);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 32;

# A module whose @EXPORT is built from a VARIABLE, like Math::Complex's.
my $libdir = tempdir(CLEANUP => 1);
make_path("$libdir/T438");
open(my $mfh, '>', "$libdir/T438/Konst.pm") or die "fixture: $!";
print $mfh <<'PM';
package T438::Konst;
use strict; use warnings;
require Exporter;
our @ISA = qw(Exporter);
my @consts = qw( kpi khalf );
our @EXPORT = (qw( kname ), @consts);
sub kpi   () { 3.25 }
sub khalf () { 0.5 }
sub kname { "T438" }
1;
PM
close $mfh;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh "use lib '$libdir';\n$code";
    close $fh;
    return $pl_file;
}

# Transpile (PCLCore::transpile FAILS the row on a dropped statement) and run.
sub run_cl {
    my ($code) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl " . write_pl($code));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub both_agree {
    my ($code, $desc) = @_;
    my $perl = `perl @{[ write_pl($code) ]} 2>&1`;
    my $pcl  = run_cl($code);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

# ---- the bug: a term after an operator or a separator ---------------------

both_agree('use T438::Konst; print kpi, "\n";',
           'a `()` sub after a COMMA is the term, not the string "kpi"');

both_agree('use T438::Konst; my $w = 2 * kpi; print "$w\n";',
           '... and after a binary operator (was 0: "kpi" numified)');

both_agree('use T438::Konst; my $z = kpi + 1; print "$z\n";',
           '... and at the HEAD of one: kpi() + 1, not kpi(+1)');

both_agree('use T438::Konst; my @l = (kpi, 1); print "@l\n";',
           '... and inside a list');

# ---- the inverses, which were already right and must stay right ----------

both_agree('use T438::Konst; my $y = kpi; print "$y\n";',
           'a lone term is unchanged');

both_agree('use T438::Konst; print kname(), "\n";',
           'a plain (non-prototyped) exported sub still calls');

# ---- the negative: an unknown bareword is still a STRING -----------------

both_agree('use T438::Konst; print "x=", nosuchword, "\n";',
           'an UNKNOWN bareword stays the string (no strict subs)');

# ---- task #484: the TOKEN REPAIRS ask the same question -------------------
#
# perl reads `/` after a bareword as DIVISION only when the word is a TERM, and
# `_repair_word_match` (the #351 `WORD /` repair) already asked exactly that —
# but through `_word_is_term`, which scanned only THIS DOCUMENT's `use
# constant`s and `sub NAME ()`.  An imported term is in neither: its prototype
# crossed the `use` into the shared Environment, and the pre-merge that fills
# that table ran AFTER the repair block.  So `kpi / 2 + kpi / 4` was repaired
# into `kpi m/ 2 + kpi /` and the statement DROPPED (announced, and fatal when
# reached since s435) where perl computes 2.4375.
#
# The fix runs the pre-merge before the repairs as well (it is idempotent —
# extraction memoizes by module name) and lets the term predicate read the
# Environment.  `_repair_word_x_call` asks the same predicate, so the last row
# below is the same fact in the other repair: `kpi x 2` is REPETITION in perl
# because kpi is a term, and the repair must not turn it into a call to `x`.
both_agree('use T438::Konst; my $q = kpi / 2 + kpi / 4; print "$q\n";',
           'an IMPORTED term keeps DIVISION: the statement is not repaired away (#484)');

both_agree('use T438::Konst; my $x = kpi / 2; print "$x\n";',
           '... one slash: no closing delimiter, the repair declined already');

both_agree('use T438::Konst; $_ = "foobar"; print "r=", (kname /foo/), "\n";',
           'the NEGATIVE: a non-term imported sub still gets the match repair');

both_agree('use T438::Konst; sub x { "X" } print kpi x 2, "\n";',
           'the x repair asks the same predicate: `kpi x 2` stays repetition');

# ---- task #711: the file's OWN `use constant`, seen from a SUB BODY -------
#
# Same fact, other seam.  A named sub's BODY is lowered before the in-stream
# `use constant` statement reaches the emitter that registers the name, so
# inside a sub the constant was not known to be zero-arg and swallowed the
# rest of the expression as ARGUMENTS:
#
#     use constant K => 4;
#     sub p { substr($_[0], $_[1] - K + 1, K) }
#
# emitted `(p-substr $s (p-- $start (pl-K 1 (pl-K))))` — K(+1, K) — so substr
# got TWO arguments and answered 5 characters where perl gives 4.  That is
# what made `File::Temp::tempfile(OPEN => 0)` die "The template must end with
# at least 4 'X' characters" on a template ending in ten X.  The registration
# now happens in a PRE-PASS (Parser2::_premerge_use_constant_prototypes),
# beside the one that does it for the `*NAME = sub () {…}` idiom.
#
# Rows 3 and 4 are the inverses: at TOP LEVEL this was always right (the
# statement had already lowered), and a plain sub of the same shape must keep
# swallowing its arguments — the fix keys on the constant, not on the shape.

both_agree('use constant K => 4;' . "\n"
         . 'sub p { my ($s,$i)=@_; return substr($s, $i - K + 1, K) }' . "\n"
         . 'print "[", p("/tmp/XXXXXXXXXX", 14), "]\n";',
           '#711 a `use constant` name inside a SUB BODY is a term, not a list op');

both_agree('use constant { KA => 4, KB => 2 };' . "\n"
         . 'sub q2 { my ($s,$i)=@_; return substr($s, $i - KA + 1, KB) }' . "\n"
         . 'print "[", q2("/tmp/XXXXXXXXXX", 14), "]\n";',
           '#711 ... and the HASH form declares them the same way');

both_agree('use constant K => 4;' . "\n"
         . 'my $s = "/tmp/XXXXXXXXXX";' . "\n"
         . 'print "[", substr($s, 14 - K + 1, K), "]\n";',
           '#711 inverse: at TOP LEVEL it was already right and stays right');

both_agree('sub K { 4 }' . "\n"
         . 'sub p3 { my ($s,$i)=@_; return substr($s, $i - K + 1, K) }' . "\n"
         . 'print "[", p3("/tmp/XXXXXXXXXX", 14), "]\n";',
           '#711 inverse: a PLAIN sub of the same shape still takes arguments');

# ---- task #733: the UNPARENTHESISED single-quote import list ---------------
#
# `use Perl::OSType 'os_type';` — PPI hands the quote over as a DIRECT CHILD
# of the Include statement, so `_parse_use_import_list` returned an EMPTY
# list, the merge took its import-everything branch, and that branch imports a
# plain sub only when the `@EXPORT` scan lists it.  Real modules build their
# export list from a variable (Perl::OSType: `our @EXPORT_OK = @{ $EXPORT_TAGS
# {all} }`), so the scan sees nothing and the bareword `os_type` was emitted as
# the STRING "os_type" (t/op/filetest.t:112).
#
# THE ONE-LINE FIX IS WRONG, MEASURED (s451z): `use Test::More 'no_plan'` is
# the identical shape and 'no_plan' is an ARGUMENT, and a non-empty import
# list makes the merge import ONLY those names — so Test::More's `is($$;$)`
# stopped arriving and every `is(...)` argument lost scalar context (three
# cpan-tests/Test-Simple files moved).
#
# So the reading comes from the MODULE (does it declare a sub of that name?),
# and — this is what makes it safe — it NEVER RESTRICTS: it runs as a SECOND,
# restricted merge on top of the ordinary one, so a name the module does not
# declare adds nothing and takes nothing away.  Rows 2 and 3 are that inverse.

my $vlib = tempdir(CLEANUP => 1);
make_path("$vlib/T733");
open(my $vfh, '>', "$vlib/T733/Var.pm") or die "fixture: $!";
print $vfh <<'PM';
package T733::Var;
use strict; use warnings;
require Exporter;
our @ISA = qw(Exporter);
my @names = qw( vfun );
our @EXPORT_OK = @names;
sub vfun { "VFUN" }
1;
PM
close $vfh;

# A module whose import ALSO accepts option words that are not subs — the
# Test::More 'no_plan' shape — and whose exported sub carries a ($$)
# prototype, which is the thing the s451z damage lost.
open(my $ofh, '>', "$vlib/T733/Opt.pm") or die "fixture: $!";
print $ofh <<'PM';
package T733::Opt;
use strict; use warnings;
require Exporter;
our @EXPORT = qw( oshow );
sub import { my $c = shift; local @_ = ($c); goto &Exporter::import }
our @ISA = qw(Exporter);
sub oshow ($$) { print "$_[0]|$_[1]\n" }
1;
PM
close $ofh;

sub both_agree_v {
    my ($code, $desc) = @_;
    my ($fh, $pl) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh "use lib '$vlib';\n$code";
    close $fh;
    my $perl = `perl $pl 2>&1`;
    my $cl_code = PCLCore::transpile("$pl2cl $pl");
    my ($cfh, $cl) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl_code;
    close $cfh;
    my $pcl = `sbcl @sbcl_rt --load $cl 2>&1`;
    $pcl =~ s/^;.*\n//gm;
    $pcl =~ s/^PCL Runtime loaded\n//gm;
    $pcl =~ s/^\s*\n//gm;
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

both_agree_v(q{use T733::Var 'vfun'; print "[", vfun, "]\n";},
             '#733 an unparenthesised import NAME makes the bareword a call');

both_agree_v(q{use T733::Opt 'quiet'; sub cx { wantarray ? "LIST" : "SCALAR" } oshow(cx(), "x");},
             '#733 inverse: an option WORD does not restrict the prototype merge');

both_agree_v(q{use T733::Var qw(vfun); print "[", vfun, "]\n";},
             '#733 inverse: the qw() spelling is unchanged');

# #2960: an IMPORTED sub followed by `$var` is a function call, never an
# indirect-object method call (the import makes the name callable).
both_agree_v(q{use Scalar::Util qw(reftype blessed); my $o = bless {}, "K"; my @m = (reftype $o, 5); my @n = (blessed $o, 6); print scalar(@m), " $m[0] ", scalar(@n), " $n[0]\n";},
             "#2960 an imported `(\$)` sub before `\$o`: reftype(\$o), 5");

both_agree(q{use T438::Konst; my $o = bless {}, "K"; my @m = (kname $o, 5); print scalar(@m), " $m[0]\n";},
           "#2960 an imported prototype-less sub before `\$o`: kname(\$o, 5)");

# ---- task #3143: the prototype record is keyed by its DECLARING package -----
#
# lib/Encode.pm exports `sub decode($$;$)` and ALSO defines a prototype-less
# `sub decode` in its encoding-object packages; the module scan keyed records
# by the BARE name, so the later definition shadowed the exported one and
# `decode(...)` parsed without the prototype (the detector then announced every
# call).  Second half: the import pre-pass registered a module unit's
# `use M qw(f)` under `main`, so a later `require` (re-merging f under the
# unit's real package) became the package's FIRST record and every call ABOVE
# that require parsed as an unknown word (Math::BigInt's `blessed`).
make_path("$libdir/T3143");
open(my $pfh, '>', "$libdir/T3143/PA.pm") or die "fixture: $!";
print $pfh <<'PM';
package T3143::PA;
use Exporter 'import'; our @EXPORT_OK = qw(f g);
sub f($$) { return "f(" . scalar(@_) . ")" }
sub g($;$) { return "g(" . scalar(@_) . ")" }
package T3143::PA::Obj;
sub f { return "obj-f" }
sub g { return "obj-g" }
1;
PM
close $pfh;
open(my $ufh, '>', "$libdir/T3143/User.pm") or die "fixture: $!";
print $ufh <<'PM';
package T3143::User;
use T3143::PA qw(f);
sub u { my @l = (1, 2, 3); return f @l, 5 }
sub w { require T3143::Other; 1 }
sub v { my @l = (1, 2, 3); return f @l, 5 }
1;
PM
close $ufh;
open(my $tfh, '>', "$libdir/T3143/Other.pm") or die "fixture: $!";
print $tfh "package T3143::Other;\nuse T3143::PA qw(f);\n1;\n";
close $tfh;

both_agree(q{use T3143::PA qw(f g); my @l = (1, 2, 3); print f(@l, 5), " ", (f @l, 5), " ", g(@l), "\n";},
           '#3143 an exported ($$) sub keeps its prototype past a same-named sub in another package');
# The module UNIT is transpiled by a child the runtime spawns as `perl -I
# <program @INC> pl2cl --module`; the gate's shared transpile server serves it
# with that -I since task #4041 (#3180 was the same hole; this row ran on the
# spawn-per-call path until then).
both_agree(q{use T3143::User; T3143::User::w(); print T3143::User::u(), " ", T3143::User::v(), "\n";},
           '#3143 a module unit\'s imported ($$) sub keeps its prototype around a `require` of a module importing the same name');
both_agree(q{use Encode qw(decode encode);
my $x = "caf\xC3\xA9"; my $s = decode "UTF-8", $x; print length($s), " ", length(encode("UTF-8", $s)), "\n";},
           '#3143 `decode "UTF-8", $x` parses with the shim\'s ($$;$) -- and no detector line');
# The pre-pass half: Math::BigInt imports `blessed` at line 25 and `require`s
# Math::BigFloat (which imports it too) inside later subs; registered under
# `main`, the require's re-merge became Math::BigInt's first record and its
# `defined(blessed($x))` calls above it announced (14 sites).
both_agree(q{use Math::BigInt;
print Math::BigInt->new(5) + 1, "\n";},
           '#3143 a module unit pre-pass imports into the package the `use` is in (no detector line)');
# The `use M 'name';` spelling (no parens, a quote: #733's bare-quote arm) is
# the same lookup -- it asked the bare key and so imported nothing for Encode's
# shadowed `decode` (Mojo-DOM58 t/entities.t, 4 detector sites; s514f).
both_agree(q{use Encode 'decode';
my $x = "caf\xC3\xA9"; my $s = decode 'UTF-8', $x; print length($s), "\n";},
           '#3143 `use Encode \'decode\'` (bare quote) carries the shim\'s ($$;$) -- no detector line');
# #3521: a SECOND package of a module whose facts come from its OVERLAY (the
# scan skips IO:: by name) -- `package U64;` in IO::Compress::Base::Common.
# Under an import list the qualified constant was unknown: `U64::MAX32 + $lo`
# was a call swallowing `+ $lo` (every Zip64 read computed 0), and `:Status`
# expanded to nothing, so `print STATUS_OK + 7` printed to a FILEHANDLE.
both_agree(q{use IO::Compress::Base::Common qw(isaFilename); my ($lo, $hi) = (44, 0);
print $hi * U64::MAX32 + $lo, " ", U64::HI_1 - 1, "\n";},
           q{#3521 an overlay's second-package `()` constant is a TERM under an import list});
both_agree(q{use IO::Compress::Base::Common qw(:Status); print STATUS_OK + 7, "\n";},
           q{#3521 an overlay's %EXPORT_TAGS expands `:Status`});
# #5509 (s543w): after a word that is a term by DECLARATION a `*`, `%` or `&`
# is the binary operator -- PPI, which cannot know the word, lexes `K*$z` as
# the glob CAST `*$z` and the statement DROPPED; `K * $z` and `K*2` were
# right.  A glob after a list operator (`print *STDOUT`, `f *$x`) stays one.
both_agree(q{use constant K => 7; sub kd () { 2 } my ($z, $n, $m) = (2, 4, 3); my @a = (1, 2);
print K*$z, " ", K%$n, " ", K&$m, " ", kd*$z**2, " ", 2*K*$z, " ", -K*$z, " ", K*@a, "\n";
sub g { ref \$_[0] } my $x = \*STDOUT; print g(*$x), "\n";},
           q{#5509 `*` `%` `&` after a declared constant are operators, not a glob / hash / code cast});
# #6147 (s548d): a COMPUTED `use constant` list defined NOTHING and said
# nothing -- the one static walk found no NAME => VALUE pair and the statement
# was dropped (ZMQ-Constants: `use constant \%constants` of a hash filled in
# BEGIN), or it read `map` / `reverse` as constant NAMES (it defined
# `main::map`).  Now constant->import runs on the evaluated list at the use, in
# BEGIN (the general `use MODULE LIST` path), so every call form works; and the
# keys of `map { ($_ => ...) } qw(...)` and of `+{ ... }` are known to the
# parse, so the bareword is a term there too -- `print KA;`, `KA - 1`, `-KA`
# and a sub body above the statement.  A name built from data stays unknown to
# the parse (not-supported.md ns-computed-constant-names).  INVERSE: all three
# fail on 04fea0c4.
both_agree(q{use strict; my %c; BEGIN { %c = (ZA => 2, ZB => 3) } use constant \%c;
BEGIN { print defined &ZA ? "def" : "undef", "\n" }
print ZA(), " ", &ZB, " ", __PACKAGE__->ZA, " ", main::ZB(), " ", (main->can('ZB') ? "can" : "cannot"), " ", ZA * ZB, "\n";},
           q{#6147 `use constant \%c` of a hash filled in BEGIN defines its constants at the use});
both_agree(q{use strict; sub f { 7 }
use constant { map { ($_ => 6) } qw(KA KB) }; use constant +{ KC => 2 }; use constant (KD => f());
sub s1 { KB - 1 }
print KA; print "\n"; my $x = KA - 1; my $n = -KA; my $y = KC -1; print "$x $n $y ", s1(), " ", KD - 1, "\n";},
           q{#6147 the keys of `map {...} qw(...)`, `+{...}` and `(NAME => ...)` are terms to the parse});
both_agree(q{my %h; BEGIN { %h = (4 => 'RA', 5 => 'RB') } use constant { reverse %h };
use constant { map { ("P_$_" => 1) } qw(X) };
print RA() + RB(), " ", P_X(), " ", (defined &main::reverse ? "reverse" : "-"), " ", (defined &main::map ? "map" : "-"), "\n";},
           q{#6147 `{ reverse %h }` / a computed key: the evaluated list's names, never `reverse` or `map`});
# #6147's follow-up (s548d): a constant NAME with a PACKAGE part, `::` or the
# old `'`, quoted or bare (perl's constant.pm splits it off).  The static walk
# took a quoted name only as a plain identifier, so `{ "tahi" => 1, "rua::rua"
# => 2 }` defined tahi and STOPPED without a word (perl's dist/constant
# t/constant.t:420); a computed list reached the shim lib/constant.pm, whose
# name rule had no package part ("Constant name 'rua::rua' is invalid").  The
# bareword is a term (`rua::rua + 1`), and a literal's fold belongs to the
# name's OWN package (a bare `rua` inside package rua).  INVERSE: fails on
# 4b29da03 (Undefined subroutine &rua::rua).
both_agree(q{sub show { join ",", @_ }
use constant { "tahi" => 1, "rua::rua" => 2, "toru'toru" => 3 }; use constant "wha::wha" => 4;
my %c; BEGIN { %c = ("Q::K" => 7) } use constant \%c; sub rua { "main-rua" }
print show(tahi, rua::rua, toru::toru, wha::wha + 1, Q::K(), rua()), "\n";
package rua; print rua + 1, "\n";},
           q{#6147 a qualified constant name (`::` or `'`, quoted, or computed) defines that package's constant});
