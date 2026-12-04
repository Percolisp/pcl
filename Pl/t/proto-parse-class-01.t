#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# proto-parse-class-01.t — task #259 (Option B phase 2, Track B3.2): how a
# call to a DECLARED sub parses is decided by its PROTOTYPE's shape, never by
# its minimum arity.  Design: docs/b3-operand-collapse-s428.md §B3.2.
#
# perl (toke.c, just_a_word): an empty prototype makes a TERM; a prototype that
# is, after its leading `;`s, exactly one of `$ _ * +` or one `\X`/`\[…]` group
# makes a NAMED UNARY operator (operand optional when a `;` led); everything
# else — `($$)`, `(@)`, `(%)`, and `($;)` / `(;$;)` whose TRAILING `;` keeps
# them list operators — is a LIST operator.  A signature is not a prototype and
# does not affect parsing.
#
# PCL's Pl::PExpr::no_params_of_sub returned a declared sub's min_params — an
# ARITY fact — and its callers read 0 as "takes no arguments", so every
# `min 0` prototype (`(;$)`, `(;$;)`, `(@)`, `(%)`, `(;@)`) and every
# all-defaulted signature was called with ZERO arguments, its real arguments
# left dangling, and the whole statement DROPPED ("Bug. Fell through. Missing
# case: [" — t/comp/proto.t ×3, t/op/utftaint.t, t/op/taint.t).  `(*)` was read
# as a list operator (perl: named unary) and a 1-param / slurpy signature as a
# named unary (perl: list operator).  The fix is ONE reading of the prototype's
# shape, Pl::PExpr::_proto_parse_spec, in known_no_of_params' convention.
#
# Every expectation is the live `perl` answer (probed s429, the 16×10 matrix in
# the session log).  NOT asserted here (separate findings filed s429): a user
# named unary's operand through `.`/`+` (`f "a" . "b"` — task #453), the `(_)`
# `$_` default (#260).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use lib "$RealBin/../..";
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 8;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

# Transpile (a DROPPED statement fails the row, via PCLCore) and run.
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

# ── 1. The census shapes: list-operator prototypes with min arity 0 ──────────
# t/comp/proto.t:387/390/847 and t/op/utftaint.t:17 — every one dropped whole.
is(run_cl(<<'PL'), "A:1\nB:1\nC:6\nD:6\nE:any(7)\n",
sub a_hash (%) { scalar(@_) }
print "A:", (1 == a_hash 'a'), "\n";            # proto.t:387  (% = list op)
print "B:", (2 == a_hash 'a','b'), "\n";        # proto.t:390
sub unilist3 (;$;) { $_[0] + 1 }
print "C:", (unilist3 0 || 5), "\n";            # proto.t:847  trailing `;` = list op
sub u3 (;$;) { $_[0] + 1 }
print "D:", (u3 0 || 5), "\n";                  # the #259 reproducer
sub any_tainted (@) { "any(@_)" }
sub tainted ($) { any_tainted @_ }              # utftaint.t:17 — `(@)` inside `($)`
print "E:", tainted(7), "\n";
PL
   'min-0 list-operator prototypes: (%) (;$;) (@) take their arguments');

# ── 2. Named unary with an OPTIONAL operand: `(;$)` is f(0) || 5, not f(0||5) ─
is(run_cl(<<'PL'), "F:f(0)\nG:f(a) b\nH:f()\nI:f\n",
sub f (;$) { "f(" . join(",", @_) . ")" }
print "F:", (f 0 || 5), "\n";                   # named unary: f(0) || 5
my @x = (f 'a', 'b'); print "G:@x\n";           # one operand, `'b'` is the list's
print "H:", (f || 5), "\n";                     # no operand: f()
print "I:", (f == 1 ? "t" : "f"), "\n";         # binary op after: zero-arg call
PL
   '(;$) is a named unary with an optional operand');

# ── 3. `(*)` is a NAMED UNARY (was read as a list operator) ──────────────────
is(run_cl(<<'PL'), "J:f(0)\nK:f(a) b\n",
sub f (*) { "f(" . join(",", @_) . ")" }
print "J:", (f 0 || 5), "\n";
my @x = (f 'a', 'b'); print "K:@x\n";
PL
   '(*) alone is a named unary');

# ── 4. A SIGNATURE does not affect parsing: the sub is a list operator ────────
is(run_cl(<<'PL'), "L:f(5)\nM:f(5)\nN:f(a;b)\n",
use feature 'signatures'; no warnings;
sub f ($v = 1) { "f($v)" }
print "L:", (f 0 || 5), "\n";                   # list op: f(0 || 5)
sub g ($v) { "f($v)" }
print "M:", (g 0 || 5), "\n";
sub h ($v, @r) { "f($v;@r)" }
my @x = (h 'a', 'b'); print "N:@x\n";           # slurpy gets 'b'
PL
   'signature subs (all-defaulted, 1-param, slurpy) parse as list operators');

# ── 5. The guards: ($) / ($;$) / () keep their readings ──────────────────────
is(run_cl(<<'PL'), "O:f(0)\nP:f(a) b\nQ:f(a,b)\nR:f(x,y)\nS:4\n",
sub f ($) { "f(" . join(",", @_) . ")" }
print "O:", (f 0 || 5), "\n";                   # named unary: f(0) || 5
my @x = (f 'a', 'b'); print "P:@x\n";
sub g ($;$) { "f(" . join(",", @_) . ")" }
print "Q:", (g 'a', 'b'), "\n";                 # s361: `($;$)` takes both
my ($p, $q) = ('x', 'y'); print "R:", g($p, $q), "\n";
sub PI () { 3 }
print "S:", PI + 1, "\n";                       # `()` is a TERM: PI() + 1
PL
   '($) named unary, ($;$) list op, () term — unchanged');

# ── 7. The `_` prototype slot defaults to $_ (#260, s546a) ───────────────────
# perl (op.c ck_entersub_args_proto): when the arguments are used up and the
# NEXT prototype character is `_`, `$_` is passed for it -- the builtin
# family`s default, asked of the sub`s own record.  `&f` / `&f()` bypass the
# prototype; `($;_)` never defaults (after one argument the next character is
# the `;`); the default ALIASES $_.  Base: f() g() h(1) ... and 1 2 3 4 5 6.
is(run_cl(<<'PL'), "1 f(T) f(T) f(X) f(X) f(T)\n2 g(T) g(1) g(1,2) h(1) h(1,2,T) k(1)\n3 f() f() 2\n4 f(a) f(b) f(L)\n5 2 4 6|2 4 6|fw(FW)\n",
sub f (_) { "f(" . join(",", @_) . ")" }
sub g (_;$) { "g(" . join(",", @_) . ")" }
sub h ($;$_) { "h(" . join(",", @_) . ")" }
sub k ($;_) { "k(" . join(",", @_) . ")" }
my $x = "X"; $_ = "T";
print "1 ", f, " ", f(), " ", f($x), " ", (f $x), " ", (f || 5), "\n";
print "2 ", g(), " ", g(1), " ", g(1, 2), " ", h(1), " ", h(1, 2), " ", k(1), "\n";
sub inc (_) { $_[0]++ } { local $_ = 1; inc; print "3 ", &f, " ", &f(), " $_\n" }
print "4"; for (qw(a b)) { print " ", f } { local $_ = "L"; print " ", f, "\n" }
sub is_even (_) { $_[0] % 2 == 0 }
my @o; for (1 .. 6) { next unless is_even; push @o, $_ } my @g = grep { is_even } 1 .. 6;
sub fw (_); $_ = "FW"; print "5 @o|@g|", fw, "\n"; sub fw (_) { "fw(" . join(",", @_) . ")" }
PL
   q{the `_` prototype slot passes $_ when the call supplies the slots before it});

# ... and a `$_` / `@_` after a sigil is a `_` SLOT of a prototype, never a
# signature parameter named `$_` (perl refuses that name): `($_)` was compiled
# as a one-parameter signature, and `two("a", "b")` died of an SBCL arity
# error.  `$_x` is still a name.  Base: the arity crash.
is(run_cl(<<'PL'), "two(a,D) two(a,b) sg(1,2)\n",
sub two ($_) { "two(" . join(",", @_) . ")" }
use feature "signatures"; no warnings;
sub sg ($_x, $y = 2) { "sg($_x,$y)" }
$_ = "D"; print two("a"), " ", two("a", "b"), " ", sg(1), "\n";
PL
   q{($_) is a prototype with a `_` slot; ($_x) is still a signature});

# ── 6. THE BUILTIN CLASS TABLE is perl's own (s543ag, item 1b) ──────────────
# Pl::PExpr::Config::%KEYWORD_TOKE holds, per keyword, the macro toke.c's
# yyl_word_or_keyword returns -- the `toke` column of the checked-in extract
# tools/closed-set/opcodes-5.40.3.tsv (builtins.pl extract, perl 5.40.3).
# Every CLASS row of the extract (a named unary, a list operator, a no-operand
# word, `not`) must be in the table with the extract's macro, and the table
# may hold no row the extract lacks or answers differently (`do` / `require`
# are rows with their extract value, yyl_do / yyl_require), so a pasted or
# drifted entry fails here.  Every macro has an operand rule
# (%CLASS_OF_TOKE), and PCL's own non-perl rows never shadow a keyword.
{
    no warnings 'once';
    require Pl::PExpr::Config;
    my $extract = "$project_root/tools/closed-set/opcodes-5.40.3.tsv";
    my (%x, @bad);
    if (open my $fh, '<', $extract) {
        while (my $l = <$fh>) {
            next if $l =~ /^#/;
            chomp $l;
            my ($name, $toke) = split /\t/, $l;
            $x{$name} = $toke;
        }
        close $fh;
    } else {
        push @bad, "cannot read $extract: $!";
    }
    my %t = %Pl::PExpr::Config::KEYWORD_TOKE;
    my $classy = qr/\A(?:UNI|UNIDOR|UNIBRACK|LOP|OLDLOP|FUN0|FUN0OP|FUN1)\z/;
    for my $n (sort keys %x) {
        push @bad, "missing: $n => $x{$n}"
            if $x{$n} =~ $classy && ($t{$n} // '') ne $x{$n};
    }
    for my $n (sort keys %t) {
        push @bad, "not perl's: $n => $t{$n}"
            if !exists $x{$n} || $x{$n} ne $t{$n};
        push @bad, "no operand rule: $n => $t{$n}"
            if !defined $Pl::PExpr::Config::CLASS_OF_TOKE{$t{$n}};
    }
    for my $n (sort keys %Pl::PExpr::Config::PCL_WORD_CLASS) {
        push @bad, "PCL row shadows a perl keyword: $n" if exists $x{$n};
    }
    push @bad, "the table has only " . scalar(keys %t) . " rows" if keys(%t) < 190;
    is(join("\n", @bad), '',
       'the builtin class table is the toke column of perl\'s extract, row for row');
}
