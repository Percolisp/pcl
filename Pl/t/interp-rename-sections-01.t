#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# interp-rename-sections-01.t — a rename inside an interpolating "full" quote
# must not truncate its body (task #1921, s473t6c).
#
# A PPI full-quote token (qq{} qq[] qx{} qr{} m{} s{}{} <$fh>) keeps its body
# as a SECTION RECORD — {position, size} offsets into its own content — and
# every body reader slices the content with it.  `set_content` replaces the
# text and leaves that record alone, so when Parser2's interpolation rewriter
# lengthens a name ($v -> $v__file__0, the identity promotion a sub forces)
# the body was SILENTLY CUT at the ORIGINAL length:
#
#   qq{A "q{x $v y}"}          ->  A "q{x            (tail gone)
#   s{x $v y}{got $v ok}       ->  le__0 y}{3 y      (mangled, both sections)
#   qx{echo "a{$v}b"}          ->  (empty)
#
# The rename only happens when the name actually moves, which needs BOTH an
# inner-block declaration of the same name (so there is a region to rename)
# and a sub reading the file-level one (so it is identity-promoted) — that is
# why the fixture carries both.  t/op/exec.t is where this was found: its
# `system qq{$Perl -le "print q{ok $tnum - ...}"}` line lost its tail.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" if !-x $pl2cl;
plan skip_all => "sbcl not found"  if !`which sbcl 2>/dev/null`;

plan tests => 51;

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

# ONE program, one SBCL launch: every quote class that carries a section
# record, all under the same rename.
my $prog = <<'PROG';
my $out;
{ my $v = 1; $out = qq{A "q{x $v y}"}; }
my $v = 3;
print "QQ=", qq{A "q{x $v y}"}, "\n";
print "QQBR=", qq[A [x $v y] z], "\n";
my $s = "x 3 y";
$s =~ s{x $v y}{got $v ok};
print "SUBST=$s\n";
print "M=", ("x 3 y" =~ m{x $v y} ? "yes" : "no"), "\n";
my $qr = qr{x $v y};
print "QR=", ("x 3 y" =~ $qr ? "yes" : "no"), "\n";
my $qx = qx{echo "a{$v}b"};
chomp $qx;
print "QX=$qx\n";
print "PLAIN=", "p $v q", "\n";
sub g { return $v }
print "G=", g(), "\n";
PROG

my %got = map { /^([A-Z]+)=(.*)\z/s ? ($1 => $2) : () } split /\n/, run_cl($prog);

# The three shapes that were SILENTLY WRONG before the fix.
is($got{QQ},    'A "q{x 3 y}"', 'qq{} with a nested brace keeps its tail after a rename');
is($got{QQBR},  'A [x 3 y] z',  'qq[] with a nested bracket keeps its tail after a rename');
is($got{SUBST}, 'got 3 ok',     's{}{} rewrites BOTH sections, pattern and replacement');
is($got{QX},    'a{3}b',        'qx{} keeps its command body after a rename');

# The shapes that already worked — the net that says the repair did not move
# anything else (probe the case a change would BREAK).
is($got{M},     'yes',          'm{} still matches after a rename');
is($got{QR},    'yes',          'qr{} still matches after a rename');
is($got{PLAIN}, 'p 3 q',        'a plain "…" (no section record) is unaffected');
is($got{G},     '3',            'the promoted lexical itself still reads');

# ── #1919: TWO ADJACENT occurrences of the SAME renamed name ────────────────
#
# The old `_interp_fixer`'s escape guard used to CONSUME the character to the left of
# the sigil — `((?:^|[^\\])(?:\\\\)*)` — so under /g the second of two
# adjacent occurrences had its left context eaten by the first match and was
# never seen: `"A[$v$v]"` printed `A[7]`, silently, and both sides of an s///
# lost one the same way.  Since s557m the rename splices at the scanner's own
# places (TokenUtils::interp_uses) and has no escape guard of its own.
#
# ONE program, one SBCL launch.  Rows 9-11 are the shapes that must NOT move:
# a SEPARATED pair, an ESCAPED sigil, and an escaped BACKSLASH before a real
# one.  Every expectation is perl 5.40.3's own output.
my $adj = <<'PROG';
{ my $v = 1; my @a = (9); print "inner $v @a\n"; }
my $v = 7;
my @a = (1, 2);
sub f {
    print "TWO=[$v$v]\n";
    print "THREE=[$v$v$v]\n";
    print "ARRAY=[@a@a]\n";
    print "LAST=[$#a$#a]\n";
    my $s = "xx";
    (my $r = $s) =~ s/x/[$v$v]/;
    print "REPL=$r\n";
    print "PAT=", ("7x7" =~ /$v$v/ ? "match" : "no-match"), "\n";
    print "PAT2=", ("77x" =~ /$v$v/ ? "match" : "no-match"), "\n";
    print "SEP=[$v-$v]\n";
    print "ESC=[\$v$v]\n";
    print "BSL=[\\$v]\n";
}
f();
PROG

my %adj = map { /^([A-Z0-9]+)=(.*)\z/s ? ($1 => $2) : () } split /\n/, run_cl($adj);

is($adj{TWO},   '[77]',     'two ADJACENT occurrences of a renamed name both rewrite');
is($adj{THREE}, '[777]',    'three adjacent occurrences all rewrite');
is($adj{ARRAY}, '[1 21 2]', 'adjacent @array interpolations both rewrite');
is($adj{LAST},  '[11]',     'adjacent $#array interpolations both rewrite');
is($adj{REPL},  '[77]x',    'an s/// REPLACEMENT keeps both adjacent occurrences');
is($adj{PAT},   'no-match', 'an s///-style PATTERN keeps both, so 7x7 does NOT match');
is($adj{PAT2},  'match',    '... and 77x does');
is($adj{SEP},   '[7-7]',    'a SEPARATED pair is unchanged');
is($adj{ESC},   '[$v7]',    'an ESCAPED sigil is still not interpolated');
is($adj{BSL},   '[\7]',     'a literal backslash before a real occurrence is kept');

# ── s557m (#9080 #9081 #9082 #9085): the rename writes where the binder reads ──
#
# Each line is NAME, then a block whose lexical a named sub captures, so its name
# moves (a file cell); the value is perl's, from the same text run by perl.  The
# first list is what the old rename (ten regexes over the source text) wrote
# wrong: a `\` before a variable in CODE, a bare %h in code, a here-doc's code
# over two lines, a name in a single-quoted string inside code, a gap before a
# subscript, the sigil as the quote's own delimiter.  The second list is what had to stay as it was.
my @wrote_wrong = (
  [REFHASH   => q`my %m = (a => 1); sub lk { $_[0]{$_[1]} // '-' } sub F { my $s = 'ab'; $s =~ s/(\w)/lk(\%m,$1)/ge; $s }`],
  [REFARRAY  => q`my @l = (1, 2); sub cnt { scalar @{$_[0]} } sub F { "@{[ cnt(\@l) ]}" }`],
  [REFSCALAR => q`my $c = 4; sub F { "${\$c}|@{[ ${\$c} + 1 ]}" }`],
  [WHOLEHASH => q`my %h = (b => 1, a => 2); sub F { my $s = '[X]'; $s =~ s/X/join ',', sort keys %h/e; $s }`],
  [SETHASH   => q`my %c; sub F { my $s = 'ab'; $s =~ s/(\w)/%c = (k => $1); $c{k} . $c{k}/ge; $s }`],
  [HEREDOC   => q`my %h = (b => 1, a => 2); sub F { my $t = <<E; chomp $t; $t }
k: @{[ join ',',
  sort keys %h ]}
E
`],
  [QUOTED    => q`my $n = 3; sub F { "@{[ join '$n', 1, $n ]}" }`],
  [QUOTEDE   => q`my $n = 4; sub F { my $s = 'x'; $s =~ s/x/q{$n} . $n/e; $s }`],
  [GAP       => q`my $foo = 's'; my %foo = (aap => 'hit'); sub F { "@{[ $foo {'aap'} ]} $foo" }`],
  [BRACEELEM => q`my @x = (1, 2); sub F { qq!@{[ ${x}[1], $#{x} ]}! }`],
  # the name AND its subscript in the braces (#9270, Log::Report::Util)
  [ELEMTEXT  => q`my @x = (7, 8); my %x = (k => 'K'); my $i = 1; sub F { "${x[1]}|${x[$i]}|${x{k}}|@{x[0,1]}|@{x{qw(k k)}}" }`],
  [ELEMSUBST => q`my %to = ('>' => 'gt', '<' => 'lt'); sub F { my $s = 'a<b>'; $s =~ s/([<>])/\&${to{$1}};/g; $s }`],
  [ELEMSUBE  => q`my %to = (q => 'Q'); sub F { my $s = 'q'; $s =~ s/q/${to{q}} . "${to{q}}"/e; $s }`],
  [ELEMPAT   => q`my @x = ('a', 'b'); my $x = ['c', 'd']; sub F { join ',', map { /^${x[1]}$/ ? 1 : /^${$x}[1]$/ ? 2 : 0 } 'a' .. 'd' }`],
  [ELEMHERE  => q`my @x = (7, 8); sub F { my $t = <<E; chomp $t; $t }
<${x[1]}>
E
`],
  [SIGILQUOTE => q`my $n = 5; sub F { my $v = qq$v=\$n$; $v }`],
);
my @stayed = (
  [TEXTREF   => q`my $x = 5; my @x = (1); sub F { "\$x \\\\$x \@x" }`],
  [TWICE     => q`my $x = 7; sub F { "$x$x" }`],                                   # 1919
  [PERCENT   => q`my %h = (a => 1); sub F { "100%h @{[ scalar keys %h ]}" }`],     # 4822
  [DEREF     => q`my $x = [7, 8]; sub F { "$$x[0] @$x[0,1] ${$x}[1]" }`],          # 4921
  [CLASS     => q`my $D = 'ab'; my @D = (1); sub F { (('ab/c' =~ m{^$D[\\\\/]}) ? 'y' : 'n') . "$D[0]" }`],  # 7641
  [QUALIFIED => q`our $pad; my $x = 5; sub F { no strict; $x::y = 6; "$x::y ${x}::y" }`],
  [SIBLINGS  => q`my $x = 5; my @x = (1,2); my %x = (k => 'v'); sub F { "$x $x[1] $x{k} @x @x{'k'} $#x" }`],
  [ONEOFTHEM => q`my @x = (1,2,3); sub F { my $x = 'own'; my %x = (k => 'ownk'); "$x $x[1] $x{k} @x $#x" }`],
  [COMMENT   => q`my $x = 'a'; sub F { join ',', 'abc' =~ /$x # not $x here
/x, 'abc' =~ /(?# $x )$x/ }`],
  [SHADOW    => q`my $x = 2; sub F { my $y = "$x"; my $x = "in$x"; "$x$y" }`],
  [LOOPHEAD  => q`my $x = 2; sub F { my $o = ''; for my $x ('i') { $o .= "$x@{[ uc $x ]}" } "$o $x" }`],
  [CLOSURE   => q`my $x = 3; sub F { "@{[ map { my $y = $_ * $x; $y } 1..3 ]} @{[ sub { $x + $_[0] }->(1) ]}" }`],
);

sub by_value {                            # the rows, by perl and by PCL
  my ($src, $names, $what) = @_;
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh $src;
  close $fh;
  my $rows = sub { +{ map { /^([A-Z]+)=(.*)\z/s ? ($1 => $2) : () } split /\n/, $_[0] } };
  my ($perl, $pcl) = ($rows->(scalar `$^X $pl_file 2>&1`), $rows->(run_cl($src)));
  for my $n (@$names) {
    ok(defined $perl->{$n}, "$what$n: perl prints the row") if !defined $perl->{$n};
    is($pcl->{$n}, $perl->{$n}, "$what$n");
  }
  return;
}

my $i = 0;
my $all = join '', map { $i++; "package R$i; { $_->[1]\nprint qq{$_->[0]=}, F(), qq{\\n}; }\n" } @wrote_wrong, @stayed;
by_value($all, [ map { $_->[0] } @wrote_wrong, @stayed ], 'captured: ');

# The same two families in a MODULE and with `state` (another rename: one that
# died, "cannot reach its use", before s557m).
my $moddir = tempdir(CLEANUP => 1);
{
  open my $mh, '>', "$moddir/InterpOneReader.pm" or die "$moddir: $!";
  print $mh <<'PM';
package InterpOneReader;
use strict; use warnings;
my %seen = (b => 1, a => 2);
my @list = (1, 2, 3);
sub lk { $_[0]{$_[1]} // '-' }
sub f  { my $s = 'abz'; $s =~ s/(\w)/lk(\%seen,$1)/ge; $s }
sub g  { my $s = 'X'; $s =~ s/X/join ',', sort keys %seen/e; "$s @{[ scalar(@{\@list}) ]}" }
1;
PM
  close $mh;
}
by_value(<<"PL", [qw(MODREF MODHASH STREF STHASH)], '');
use lib '$moddir';
use feature 'state';
use InterpOneReader;
print 'MODREF=', InterpOneReader::f(), "\\n", 'MODHASH=', InterpOneReader::g(), "\\n";
sub lk { \$_[0]{\$_[1]} // '-' }
sub sr { state %m = (a => 1); my \$s = 'ab'; \$s =~ s/(\\w)/lk(\\%m,\$1)/ge; \$s }
sub sh { state %h = (b => 1, a => 2); my \$s = 'X'; \$s =~ s/X/join ',', sort keys %h/e; \$s }
print 'STREF=', sr(), "\\n", 'STHASH=', sh(), "\\n";
PL

# s557w: the BRACED spelling in a sub beside an inner declaration of the name (#2014: the whole file was refused).
is(run_cl(<<'PL'), "inner 1\nC[77] 7_x\nm 7!\n8|3|8\n", '#2014 "${v}" of a renamed file lexical captured by a sub');
{ my $v = 1; print "inner $v\n"; }
my $v = 7;
sub f { print "C[${v}$v] ${v}_x\n"; } f();
sub g { print "x7z" =~ /x${v}z/ ? "m" : "n", " ${v}!\n"; $v++ } g();
print "${v}|"; { my $v = 3; print "${v}|" } print "${v}\n";
PL
