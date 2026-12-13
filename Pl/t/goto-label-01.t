#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Intra-sub `goto LABEL` (forward error gotos and backward retry gotos), plus
# `goto LABEL` nested inside an if/while at the top level.  CL `go` needs a
# lexically-enclosing tagbody; the parser wraps the minimal run of complete
# forms that span each label and its reachable goto in a (tagbody …).

use strict;
use warnings;
use Test::More;
use FindBin qw($RealBin);
use lib "$RealBin/../..";

use Pl::Parser2;
use lib "$FindBin::Bin";
use PCLCore;

# The sbcl command line comes from the ONE builder every runner shares
# (tools/lib/PCLSbcl.pm via PCLCore::sbcl_prefix, task #344): the saved core
# with the runtime already compiled in, and the 512 MB control stack.  This
# file used to spell `sbcl --noinform --non-interactive --load
# cl/pcl-runtime.lisp` itself, which recompiles the whole runtime on EVERY row
# -- 2.89 CPU-s a row against 0.007 s from the core (measured s473u, #1544) --
# and ran on the default 2 MB stack, which is exactly the drift #344 exists to
# stop.
my @sbcl_rt = PCLCore::sbcl_prefix("$FindBin::Bin/../../cl/pcl-runtime.lisp");

sub run_perl {
    my ($code) = @_;
    my $result = `perl -e '$code' 2>&1`;
    chomp $result;
    return $result;
}

sub run_cl {
    my ($lisp_code) = @_;
    my $lisp_file = "/tmp/pcl-goto-$$.lisp";
    open my $fh, '>', $lisp_file or die;
    print $fh $lisp_code;
    close $fh;
    my $result = `sbcl @sbcl_rt --load "$lisp_file" 2>&1`;
    unlink $lisp_file;
    my @output;
    for my $line (split /\n/, $result) {
        next if $line =~ /^;|caught WARNING|undefined variable|compilation unit|file:/;
        next if $line =~ /^\s*$/;
        next if $line eq 'PCL Runtime loaded';
        push @output, $line;
    }
    return join("\n", @output);
}

sub test_transpile {
    my ($name, $code) = @_;
    # #255: through the production v2 pipeline (v1's file-level entry is
    # being retired) — same behavioural assertion, real compiler.
    my $cl = Pl::Parser2->parse_code($code);
    is(run_cl($cl), run_perl($code), $name);
}

plan tests => 30;

# Forward error-goto inside a sub, jumped to from inside an if branch.
test_transpile('forward goto to error label inside sub',
    'sub f { my $x = shift; if ($x < 0) { goto FAIL; } print "ok:$x\n"; return; FAIL: print "fail\n"; }'
  . ' f(5); f(-1);');

# Backward goto (retry loop) inside a sub.
test_transpile('backward goto retry loop',
    'sub retry { my $n = 0; AGAIN: $n++; goto AGAIN if $n < 3; return $n; } print retry();');

# Implicit return of the last expression after a label (value preserved because
# the post-label form stays outside the tagbody).
test_transpile('implicit return after label',
    'sub g { my $x = shift; goto SKIP if $x; $x = 99; SKIP: "r=$x"; } print g(0), "|", g(1);');

# Two labels with explicit returns.
test_transpile('two labels, explicit returns',
    'sub h { my $x = shift; goto A if $x == 1; goto B if $x == 2; return "none"; A: return "A"; B: return "B"; }'
  . ' print h(1), h(2), h(3);');

# goto from inside a while loop to a sub-body label.
test_transpile('goto out of while loop',
    'sub m2 { my $s = shift; my $i = 0; while ($i < length($s)) { if (substr($s,$i,1) eq "X") { goto HIT; } $i++; } return "none"; HIT: return "hit:$i"; }'
  . ' print m2("abXc"), "|", m2("abc");');

# Top-level goto nested inside an if (the goto is inside a multi-line form).
test_transpile('top-level goto inside if',
    'my $x = -1; if ($x < 0) { goto FAIL; } print "ok\n"; FAIL: print "fail\n";');

# A `use` pragma inside the block that contains the goto must not break wrapping.
test_transpile('goto with use pragma in same block',
    'sub u { my $x = shift; unless ($x) { use warnings; goto FAIL; } return "ok"; FAIL: return "fail"; }'
  . ' print u(1), "|", u(0);');

# ── #63 (s295b) top-level forward/backward gotos.  (Until #255 this file
# drove Pl::Parser (v1) directly; it now runs the v2 pipeline like
# transpile-test-01b.t, which guards the map/grep-lambda catch-wrap shapes.)

# Plain top-level forward goto (no lambda).
test_transpile('top-level forward goto skips statements',
    'my $x = 1; goto SKIP; $x = 99; SKIP: print "x=$x\n";');

# Backward goto through the same label machinery still re-executes.
test_transpile('backward goto at top level still lexical',
    'my $n = 0; AGAIN: $n++; goto AGAIN if $n < 3; print "n=$n\n";');

# ── #2287 (s500a): core File::Copy's `copy` -- an `or goto LABEL` inside an
# if/else that precedes a later `my` at the same block level, several labels.
# The catches used to open one `my`-level down, AFTER the first goto, which
# then lowered to a BARE (go :fail_open1): SBCL "attempt to GO to nonexistent
# tag" at every compile, and a Lisp backtrace when the branch ran.
test_transpile('#2287 goto before a later my, several labels (File::Copy shape)',
    'sub cp1 { my ($f1, $f2) = @_; my $closefrom = 0; local($\) = ""; my $from_h;'
  . ' if (0) { $from_h = 1 } else { $f1 and goto fail_open1; $closefrom = 1; }'
  . ' my $to_h; if (0) { $to_h = 1 } else { $f2 and goto fail_open2; }'
  . ' for (my $i = 0; $i < 2; $i++) { my $t = $i; $t == 5 and goto fail_inner; }'
  . ' return "ok:$closefrom"; fail_inner: return "inner"; fail_open2: return "open2:$closefrom";'
  . ' fail_open1: return "open1:" . (defined $to_h ? "d" : "u"); }'
  . ' print join(" ", cp1(0,0), cp1(1,0), cp1(0,1)), "\n";');

# The general wrap with declarations between the gotos and the labels (was the
# "forward goto to a standalone label" refusal).
test_transpile('#2287 crossing gotos with hoisted my decls',
    'sub s3 { my $v = shift; my $a1 = 1; $v == 1 and goto L2; my $b1 = 2; $v == 2 and goto L1;'
  . ' return "n$a1$b1"; L1: return "L1" . ($b1 // "u"); L2: return "L2" . ($b1 // "u"); }'
  . ' print join(" ", s3(0), s3(1), s3(2)), "\n";');

# A statement BEFORE the hoisted `my $q` reads the OUTER $q: the hoisted
# binding must not shadow it (was silently "" -- the #126 selection had no
# such check).
test_transpile('#2287 hoist never shadows an earlier outer read',
    'our $q = "outer"; sub s4 { my $v = shift; my $r = "$q"; if ($v) { goto E; }'
  . ' my $q = "inner"; return "$r/$q"; E: return "E$r"; } print join(" ", s4(0), s4(1)), "\n";');

# The second cause of the everyday row: `my $a` (an exception-partition name,
# renamed to $a__excl__N) read AFTER an embedded `my` in the same statement --
# `open(my $o, ">", $a)` -- was left on the special $a (the file went to "").
test_transpile('#2287 renamed my $a read after an embedded my',
    'my $a = "/tmp/pcl-goto-label-01-$$"; open(my $o, ">", $a) or die; print $o "x"; close $o;'
  . ' print -e $a ? "exists" : "missing", "\n"; unlink $a;');

# #1747: `goto LABEL` whose label sits in a NESTED block (an if/elsif/else/
# unless branch or a bare block below the lowest block holding both) -- perl
# finds it dynamically; PCL used to emit a `(go :LABEL)` with no tag in
# scope, an SBCL compile-time error that lost the whole top-level form.
# (`no warnings`: perl 5.40 warns "deprecated" on stderr, which run_perl reads.)
test_transpile('#1747 goto into a labelled bare block inside a false if',
    'no warnings; { goto HERE; if (undef) { HERE: { print "works\n"; } } } print "done\n";');
test_transpile('#1747 goto between sibling elsif branches inside a loop (Text::CSV_PP EOLX)',
    'no warnings; my @in = (1, 2, 3, 4); my $i = 0; LOOP: while ($i < @in) { my $c = $in[$i++];'
  . ' if ($c == 1) { print "one\n"; goto EOLX if $i == 1; print "no\n"; }'
  . ' elsif ($c == 2) { EOLX: print "eolx $c\n"; next LOOP if $c == 2; print "fell $c\n"; }'
  . ' elsif ($c == 3) { goto EOLX; } else { print "else $c\n"; } print "after $c\n"; } print "end\n";');
test_transpile('#1747 two levels deep into an else branch, the jump returns a value',
    'no warnings; sub f { my $n = shift; goto M if $n; if (!$n) { return "a" } else { { M: return "m$n" } } }'
  . ' print f(0), f(3), "\n";');
test_transpile('#1747 backward goto into an earlier branch, outer lexicals kept',
    'no warnings; my $k = 0; my $x = 5; { my $y = 7; if ($k) { N: print "N $k $x $y\n"; } $k++; goto N if $k < 3; } print "k=$k\n";');
test_transpile('#1747 forward goto past skipped statements into an unless whose test is true',
    'no warnings; my $t = 1; { goto U; print "skip\n"; unless ($t) { print "u0\n"; U: print "in unless\n"; print "more\n" } print "after\n" }');
test_transpile('#1747 goto into the middle of a foreach dies with perl text',
    'no warnings; eval { goto F; foreach my $q (1) { F: print "in\n" } }; (my $e = $@) =~ s/ at .*//s; print "E: $e\n";');
test_transpile('#1747 goto into a nested block from a map block (a pseudo-block it may leave)',
    'no warnings; my $z = 0; { my @r; @r = map { goto L if $_ == 2; $_ } 1 .. 3; print "r=@r\n"; if ($z) { L: print "landed\n" } } print "end\n";');
# Review s517a (g6.pl): a goto at file level whose label exists only inside a
# SUB body cannot find it -- perl's run-time "Can't find label", never the raw
# CL compile error that lost the whole form.
test_transpile("#1747 goto into a named sub body dies: Can't find label",
    'no warnings; my $r = eval { goto H6; sub s6 { H6: print "insub\n" } 1 }; (my $e = $@) =~ s/ at .*//s; print defined $r ? "ok\n" : "die: $e\n";');

# #2013 (s550f): ONE lowering per forward goto.  The decl-hoist took only
# single scalars, so a list or container declaration between the first goto
# and the label made the wrap decline at that level and open one level down,
# past the declaration -- the first goto stayed a bare (go) with no tag beside
# the catch/throw of the later ones (SBCL "attempt to GO to nonexistent tag"
# when the first goto was taken).  Every `my` shape is hoisted now.
test_transpile('#2013 goto before a list and a container decl, another after them',
    'sub f { my ($s) = @_; my $v; if ($s eq "") { $v = 0; goto DONE; } my @l = (1, 2);'
  . ' if ($s eq "x") { $v = 9; goto DONE; } $v = $l[1]; DONE: return "v=$v"; }'
  . ' print join(",", f("3"), f("x"), f("")), "\n";');
test_transpile('#2013 a goto before my @limbs inside an if block, two after it (Data-Float shape)',
    'sub g { my $str = shift; if ($str =~ /^(\d+)(?:\.(\d+))?$/) { my ($int, $frac) = ($1, $2); my $value;'
  . ' if ($int == 0) { $value = "zero"; goto GOT; } my @limbs; push @limbs, $_ for split //, $int;'
  . ' my $n = @limbs; if ($n > 3) { $value = "big"; goto GOT; } elsif ($n > 9) { $value = "huge"; goto GOT; }'
  . ' $value = "n$n"; GOT: return "$value/" . ($frac // "-"); } return "nomatch"; }'
  . ' print join(",", g("0"), g("12.5"), g("12345"), g("x")), "\n";');
test_transpile('#2013 a goto out of a map block inside a container declaration',
    'sub h { my @r = map { goto L8 if $_ == 2; $_ } @_; my %seen = map { $_ => 1 } @r;'
  . ' return join ",", sort keys %seen; L8: return "jumped"; } print h(1, 3), " ", h(1, 2), "\n";');
test_transpile('#2013 a hoisted container is fresh at each entry of its block',
    'my @keep; for my $i (1 .. 3) { my $t = $i; if ($i == 2) { goto N6 } my @l = ($i); push @keep, \@l; N6: }'
  . ' print scalar(@keep), " ", ($keep[0] == $keep[1] ? "same" : "distinct"), " ", join(",", map { @$_ } @keep), "\n";');
test_transpile('#2013 a forward goto to a label glued onto a loop',
    'my $x = 1; my $n = 0; goto L if $x; print "skipped\n"; L: for my $i (1 .. 2) { $n++; print "loop $i\n" } print "n=$n\n";');
# What the hoist cannot take (a `local` between the goto and its label): the
# goto ANNOUNCES itself and falls through -- rule 12's effect-only boundary,
# never a Lisp-level error (before: the whole file refused, "Parser2 TODO:
# forward goto to a standalone label"; one level down: the bare (go)).
{
    my $code = 'our $h = 0; sub f { my $k = shift; if ($k) { goto OUT } local $h = 1; my @l = (1);'
             . ' OUT: return "k=$k"; } print f(0), " ", f(1), "\n";';
    my $out = eval { run_cl(Pl::Parser2->parse_code($code)) } // "transpile died: $@";
    ok($out =~ /^PCL: goto OUT is a jump PCL cannot lower here -- execution falls through/m
       && $out =~ /^k=0 k=1$/m && $out !~ /nonexistent tag|compiled-program-error|died/,
       '#2013 a goto past a local is announced and falls through') or diag $out;
}
# The other shape the wraps decline (s550f, perl's t/op/goto.t `goto moretests`):
# a forward goto across a label that a LATER goto jumps back to -- the forward
# catch would cut that label's tagbody.  Announced, falls through (perl: a b
# end); the base refused the whole file.
{
    my $code = 'print "a\n"; goto M; print "fall\n"; B: print "x\n"; M: print "b\n";'
             . ' goto B if 0; print "end\n";';
    my $out = eval { run_cl(Pl::Parser2->parse_code($code)) } // "transpile died: $@";
    ok($out =~ /^PCL: goto M is a jump PCL cannot lower here -- execution falls through/m
       && $out =~ /^end$/m && $out !~ /nonexistent tag|compiled-program-error|died/,
       '#2013 a forward goto across a label reached backward is announced and falls through') or diag $out;
}
# And two shapes where the goto's label is outside every list the wraps see
# (s550f; before: a bare `(go)` and SBCL's compiled-program-error backtrace;
# the base refused the whole file): the label in ANOTHER package section of
# the file (each section is its own top-level form), and a forward goto in
# the statements before a goto into a nested block of the same list.
{
    my $code = 'print "a\n"; goto M; print "fall\n"; { package Foo; print "in Foo\n"; } M: print "b\n";'
             . ' goto N; package Bar; print "in Bar\n"; package main; N: print "end\n";';
    # the whole pl2cl pipeline: a program of several package sections needs
    # its package preamble, which run_cl's bare parse_code text has not
    require File::Temp;
    my ($ph, $pf) = File::Temp::tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $ph $code; close $ph;
    my $cl = PCLCore::transpile("$FindBin::Bin/../../pl2cl --no-cache $pf");
    my $out = run_cl($cl);
    ok($out =~ /^PCL: goto M is a jump PCL cannot lower here/m && $out =~ /^PCL: goto N is a jump PCL cannot lower here/m
       && $out =~ /^in Bar$/m && $out =~ /^end$/m && $out !~ /nonexistent tag|compiled-program-error|died/,
       '#2013 a goto to a label of another package section is announced and falls through') or diag $out;
}
{
    my $code = '$n = 0; print "a\n"; goto M; print "fall\n"; goto L if $n; if ($n) { L: print "in L\n"; }'
             . ' M: print "end\n";';
    my $out = eval { run_cl(Pl::Parser2->parse_code($code)) } // "transpile died: $@";
    ok($out =~ /^PCL: goto M is a jump PCL cannot lower here/m
       && $out =~ /^end$/m && $out !~ /nonexistent tag|compiled-program-error|died/,
       '#2013 a forward goto before a goto into a nested block is announced and falls through') or diag $out;
}
