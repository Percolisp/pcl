#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# goto-sub-phase-01.t — the four blockers behind Capture-Tiny (task #199),
# every one of them a SILENT wrong answer before s328:
#
#   1. `goto \&NAME` / `goto $coderef` lowered to p-goto-computed, which was
#      documented as "silently ignore" — the sub returned undef, no error, no
#      output.  Capture::Tiny's whole public API is `goto \&_capture_tee`.
#   2. a `local(...)` inside a BEGIN/END/CHECK/INIT/UNITCHECK block opened a
#      (let …) nobody closed, so v1 emitted one paren too few and the block's
#      (push (lambda …) *end-blocks*) swallowed every later top-level form.
#   3. require_ok/use_ok reported ok WITHOUT LOADING ANYTHING.
#   4. an `open my $fh, …` was vetoed out of its own let-binding by any
#      sibling sub that merely DECLARED the same name — leaving both sides
#      referring to a package global that is never emitted.
#
# Inverse guards included where the inverse is the interesting half (the
# embedded-my veto must still fire for a sub that only REFERENCES the name).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 22;

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# ---------------------------------------------------------------- 1. goto EXPR

my $impl = q{sub impl { return "impl(" . join(",", @_) . ")" }};

is(run_cl(qq{$impl
sub g { unshift \@_, 5, 6; goto \\&impl; }
print g(9), "\\n";
}), "impl(5,6,9)\n", 'goto \\&NAME tail-calls with the current \@_');

is(run_cl(qq{$impl
my \$cr = \\&impl;
sub g { goto \$cr; }
print g(1,2), "\\n";
}), "impl(1,2)\n", 'goto $coderef tail-calls');

is(run_cl(qq{sub g { my \$c = sub { "anon(" . join(",",\@_) . ")" }; goto \$c; }
print g(7), "\\n";
}), "anon(7)\n", 'goto $anon_coderef tail-calls');

# The half `goto &NAME` always handled — kept so a regression in the shared
# p-goto-sub mechanism shows up on both spellings.
is(run_cl(qq{$impl
sub g { goto &impl; }
print g(1,2), "\\n";
}), "impl(1,2)\n", 'goto &NAME still tail-calls');

# INVERSE: a non-coderef operand is a computed LABEL goto, which CL cannot
# express.  It must SAY SO by name on stderr — announced, not silent (the #155
# tie shape; a die would abort whole files over one rare construct, measured:
# state.t 157/166 rows with the warning vs 69 with a die).
like(run_cl(q{my $target = "SOMEWHERE";
sub g { goto $target; return "fellthrough"; }
print g(), "\n";
}), qr/goto to the computed LABEL "SOMEWHERE" is not supported/,
   'goto to a computed LABEL names itself on stderr instead of doing nothing');

# The shape Capture::Tiny actually uses: the sub is DEFINED BY STRING EVAL and
# its body is nothing but `unshift @_, …; goto \&_real`.
is(run_cl(q{sub impl { return "impl(" . join(",", map { ref($_) ? "CODE" : $_ } @_) . ")" }
eval "sub g { unshift \@_, 5; goto \\&impl; }";
die $@ if $@;
print g(sub {1}, 9), "\n";
}), "impl(5,CODE,9)\n",
   'a string-eval-defined sub whose body is goto \\&NAME runs (Capture::Tiny shape)');

# goto replaces the FRAME, so the target inherits the ORIGINAL caller's
# context — not the goto statement's own (void) statement context.  Before
# s329 both spellings ran the target as if in scalar context: p-goto-sub
# restored the caller's package/subname stacks but never *wantarray*
# (found by the s329 review probe; fix mirrors p-return's restore).
is(run_cl(q{sub t { return wantarray ? "L" : "S" }
sub g { goto &t }
my @r = g(); my $s = g();
print "@r $s\n";
}), "L S\n", 'goto &NAME target sees the original caller wantarray');

is(run_cl(q{sub t { return wantarray ? "L" : "S" }
sub g { goto \&t }
my @r = g(); my $s = g();
print "@r $s\n";
}), "L S\n", 'goto \&NAME target sees the original caller wantarray');

# #1045 — the CALL SITE half of the same rule.  p-goto-sub restores the
# caller's *wantarray*, but the Kind-A `insensitive-call` gate
# (Parser2::_sub_return_facts) had classified a `goto &NAME`-bodied sub as
# never observing it, so the site omitted the bind and the target saw the
# AMBIENT context: `@{[ rgoto() ]}` answered the COUNT (perl: the list) and
# `scalar(gw())` answered "L" inside a list-context statement (perl: "S").
# Both spellings, both directions; correct under PCL_OPT=-insensitive-call
# even before the fix, which is what made it a silent wrong.
is(run_cl(q{our @a = (7,8,9);
sub ra    { return @a }
sub rgoto { my $t = 0; goto &ra }
print "@{[ rgoto() ]} / ", scalar(rgoto()), "\n";
}), "7 8 9 / 3\n",
   'a goto &NAME sub keeps its caller-context bind: list call gets the LIST (#1045)');

is(run_cl(q{sub wa { return wantarray ? "L" : (defined wantarray ? "S" : "V") }
sub gw { my $t = 0; goto &wa }
print join(",", gw()), " ", scalar(gw()), "\n";
}), "L S\n",
   'scalar(gw()) is SCALAR context inside a list-context statement (#1045)');

# #6600 -- `goto &f` from an ANONYMOUS sub.  p-goto-sub replaces the goer's
# FRAME, but an anonymous sub pushed one only when its body read caller, so
# the goto popped the CALLER's frame (or none at depth 0): caller / caller(1)
# named main where perl names the anonymous sub's caller, and Exporter's
# import reached by `*import = sub { goto \&Exporter::import }` exported into
# the wrong package.  Probed against perl 5.40.3; both rows fail on c23e4115.
my $anon_goto = q{package A; sub imp { my @c = caller; my @c0 = caller(0); my @c1 = caller(1); return join(":", $c[0], $c[2], $c0[3], $c1[3] // 'u', wantarray ? 'L' : defined(wantarray) ? 'S' : 'V') }
package B; *anon = sub { goto &A::imp };
*chain = sub { goto &B::anon };
package C; sub callit { B::anon() } sub callchain { my $s = B::chain(); $s }
package main;
my @l = C::callit(); print "@l\n"; print scalar(C::callchain()), "\n";
};
is(run_cl($anon_goto), "C:4:A::imp:C::callit:L\nC:4:A::imp:C::callchain:S\n",
   'goto &f from an anonymous sub: caller, caller(1) and wantarray are the goer\'s (#6600)');
{
    local $ENV{PCL_OPT} = 'none';
    is(run_cl($anon_goto), "C:4:A::imp:C::callit:L\nC:4:A::imp:C::callchain:S\n",
       'goto &f from an anonymous sub, PCL_OPT=none (#6600)');
}
is(run_cl(q{package Mid; our @EXPORT; BEGIN { @EXPORT = ("midf") } sub midf { "midf" }
BEGIN { *import = sub { require Exporter; goto \&Exporter::import } }
package main;
BEGIN { Mid->import }
print defined &main::midf ? "midf in main" : "midf NOT in main", " ", defined &Mid::midf ? "kept" : "lost", "\n";
}), "midf in main kept\n",
   'an anonymous import that does goto \&Exporter::import exports into its caller (#6600)');

# ------------------------------------------------- 2. local in a phase block

is(run_cl(q{our $g = "outer";
sub show { print "in $_[0]: g=$g\n" }
END   { local($g); $g = "e"; show("END"); }
show("main");
}), "in main: g=outer\nin END: g=e\n",
   'END { local(...) } closes its let — later top-level forms are not swallowed');

is(run_cl(q{our $g = "outer";
sub show { print "$_[0]:$g " }
BEGIN { local($g); $g = "b"; show("BEGIN"); }
INIT  { local($g); $g = "i"; show("INIT"); }
CHECK { local($g); $g = "c"; show("CHECK"); }
UNITCHECK { local($g); $g = "u"; show("UNITCHECK"); }
show("main");
print "\n";
}), "BEGIN:b UNITCHECK:u CHECK:c INIT:i main:outer \n",
   'BEGIN/UNITCHECK/CHECK/INIT with local() run in perl order and restore');

# INVERSE: a phase block WITHOUT local must not gain a stray closing paren.
is(run_cl(q{our $g = "outer";
END { print "end:$g\n"; }
print "main:$g\n";
}), "main:outer\nend:outer\n", 'END without local still emits balanced');

# ------------------------------------------------ 3. require_ok / use_ok load

is(run_cl(q{use Test::More tests => 2;
require_ok('File::Basename');
ok(defined &File::Basename::basename, 'require_ok actually loaded the module');
}), "1..2\nok 1 - require File::Basename;\nok 2 - require_ok actually loaded the module\n",
   'require_ok loads the module (it used to report ok and load nothing)');

is(run_cl(q{use Test::More tests => 2;
use_ok('File::Basename');
ok(defined &main::basename, 'use_ok imported into the caller');
}), "1..2\nok 1 - use File::Basename;\nok 2 - use_ok imported into the caller\n",
   'use_ok loads AND imports into the calling package');

# INVERSE: a module that cannot be found must FAIL the row, not pass it.
like(run_cl(q{use Test::More tests => 1;
require_ok('No::Such::Module::Here');
}), qr/^not ok 1 - require No::Such::Module::Here;/m,
   'require_ok of a missing module is not ok');

# ------------------------------------------- Test::More->builder output handles

is(run_cl(q{use Test::More tests => 1;
my $builder = Test::More->builder;
binmode($builder->failure_output, ':utf8');
binmode($builder->todo_output, ':utf8');
ok(ref($builder) eq 'Test::Builder', 'builder is a Test::Builder');
}), "1..1\nok 1 - builder is a Test::Builder\n",
   'Test::More->builder returns handles binmode accepts');

# ------------------------------------------------- 4. embedded-my veto scoping

is(run_cl(q{sub other { my $fh; return defined($fh) ? "d" : "u"; }
sub nf { open my $fh, ">", "/dev/null" or die; my $n = fileno $fh; close $fh; return defined($n); }
print nf() ? "ok\n" : "no\n";
}), "ok\n",
   'open my $fh keeps its lexical when a sibling sub DECLARES the same name');

# INVERSE: a sibling sub that only REFERENCES the name still vetoes, so the
# shared-cell shape that relied on the forward-declared global keeps working.
like(run_cl(q{sub reader { return defined($fh) ? "d" : "u"; }
sub emb { open my $fh, ">", "/dev/null" or die; my $r = reader(); close $fh; return $r; }
print emb(), "\n";
}), qr/^\w$/m,
   'a sibling sub that only references the name still resolves (veto path intact)');
