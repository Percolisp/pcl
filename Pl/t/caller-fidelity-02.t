#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# caller-fidelity-02.t -- s558a: THE LINE the register holds while a statement
# runs (ir-spec 6.3b, docs/caller-implementation.md):
#   * one expression on a later line of a literal is at its own line (#9290);
#   * after a block in argument position it is the statement's again (#9291);
#   * the line of a statement that spans lines is perl's, by its terms (#9340);
#   * an explicit die / warn names its statement's line (#9343);
#   * a named sub with a signature default writes its lines (#9341), and a
#     block in a default is at its line in the file (#9293);
#   * the emission: a literal and a block on the statement's own line are not
#     wrapped, and the classic sort survives a comparator on the next line.
#
# Every expectation is the live `perl' 5.40.3 answer (probed s558a).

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

plan tests => 13;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub transpile { my ($code, $env) = @_; PCLCore::transpile(($env // '') . "$pl2cl " . write_pl($code)) }

# PCL_OPT reaches the RUN as well as the transpile (a module the run loads is
# transpiled by a child pl2cl).  opt => SETTING is that PCL_OPT (the default
# build when absent).
sub run_cl {
    my ($code, %opt) = @_;
    my $env = defined $opt{opt} ? "PCL_OPT=$opt{opt} " : '';
    my $cl_code = transpile($code, $env);
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `$env sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# c(N) records the line it was called at, l(MESSAGE) the one a die names.
my $SUBS = <<'PL';
sub c { my @c = caller; push @o, "$_[0]:$c[2]"; "" } sub l { push @o, $_[0] =~ /line (\d+)\./ ? "l$1" : $_[0]; "" }
sub first(&@) { my $f = shift; $f->($_) for @_; "" } sub j { my @c = caller; push @o, "j:$c[2]"; "" }
PL
sub lines_are { my ($name, $want, $code) = @_; is(run_cl($SUBS . $code . qq{\nprint "\@o\\n";\n}), $want, $name) }

lines_are('one expression on a later line of a literal is at its own line, what follows the literal at the statement\'s (#9290)',
  <<'OUT', <<'PL');
1:4 2:5 A:3 3:8 4:6 5:11 B:6 6:13 7:14 C:13 8:15 9:17 D:15 l20 E:18 10:23 11:23 F:21 12:4 G:3 13:101 H:100
OUT
$x = "a
@{[ c(1) ]} $y
${\ c(2) }" . c('A');
$x = <<E . <<~"F" . c('B');
t
@{[ c(3) ]} $h{c(4)} @{$r}
E
  u
  @{[ c(5) ]}
  F
$x = ("abc" =~ m{a $h{c(6)}
  @{[ c(7) ]} b}x) . c('C');
$x = "@{[ c(8) ]}
   \u@{[
     c(9) ]}" . c('D');
$x = "

  @{[ eval { 1 % $zero }, l($@) ]}" . c('E');
$x = `:
  : @{[
    c(10), c(11) ]}` . c('F');
eval "\n\n\$x = \"\n\@{[ c(12) ]}\" . c('G');";
# line 100 "foo.pl"
$x = "
@{[ c(13) ]}" . c('H');
PL

lines_are('... but in a replacement, and in a literal that is an s///e\'s one statement, at the statement\'s',
  <<'OUT', <<'PL');
1:3 A:3 2:5 3:5 B:5 4:10 5:12 C:9 6:14 7:16 D:14 8:19 E:18
OUT
$_ = "abc"; $x = s{b}
  {<@{[ c(1) ]}>} . c('A');
$_ = "abc"; $x = s{b}{
  "u
@{[ c(2) ]}" . c(3)
}e . c('B');
$_ = "abc"; $x = s{b}{
  join "", map { c(4);
   "u
@{[ c(5) ]}" } 1
}e . c('C');
$_ = "abc"; $x = s{b}{ c(6);
   "u
@{[ c(7) ]}"
}e . c('D');
$_ = "abc"; $x = s{b
@{[ c(8) ]} | x}{}x . c('E');
PL

lines_are('after a block in argument position the line is the statement\'s again (#9291)',
  <<'OUT', <<'PL');
A:3 1:3 2:4 1:3 2:4 j:3 3:5 4:6 B:5 j:5 S:6 5:7 6:8 C:7 F:9 7:9 8:10 D:9 9:11 10:12 11:12 12:12 E:11 j:11 G:14 13:13 14:14 13:13 14:14 j:14 15:15 16:16 H:16 I:17 17:17 18:18 19:19 20:18 17:17 18:18 19:19 20:18 j:17 21:20 22:21 J:20 23:22 24:23 j:22 K:22 L:23 M:23
OUT
j(map { c(1);
  c(2) } 1, c('A'));
j((grep { c(3);
  c(4); 1 } 1), c('B')); c('S');
$x = join("", sort { c(5);
  c(6); 0 } 1, 2) . c('C');
$x = c('F') . do { c(7);
  c(8); 1 } . c('D');
$x = 1 ? j(do { if (c(9), 1) {
    c(10); c(11) } c(12); 1 }, c('E')) : 0;
j(first { c(13);
  c(14) } 1, c('G'));
$x = sub { c(15);
  c(16) }->() . c('H');
j(map { c(17);
  join("", map { c(18);
    c(19) } 1), c(20) } 1, c('I'));
@z = (a => [map { c(21);
  c(22) } 1], b => c('J'));
if (j(map { c(23);
  c(24) } 1) . c('K') eq '') { c('L'); c('M') }
PL

lines_are('a statement that spans lines is at perl\'s line, by its terms (#9340)',
  <<'OUT', <<'PL');
1:5 j:4 2:7 j:7 3:8 j:8 4:10 j:10 5:12 j:12 j:15 j:16 7:21 j:21 j:26 8:28 j:28 j:33 j:34 9:36 10:37 11:37 13:42 14:42 16:47 17:50 18:52 19:52 20:56 21:56
OUT
j(map {
  my $v = $_;
  c(1) } 1);
j($h{a},
  c(2));
j($h{$k},
  c(3));
j($h{a}{"b"},
  c(4));
j({ a => 1,
  b => c(5) });
j($h{a}, shift,
  lc 'x');
j($h{a}, @y,
  \@y,
  undef
);
j(1, sub {
  c(6); 2 }, c(7)
);
$x = j(1,
  2) ? {
  a => $h{b} } : [
  3 ];
sub r { return j(map {
  c(8); 1
  } 1)
}
r();
main->can('j')->(sort {
  $a <=> $b } @y);
$x = "a{b}
  " . j();
$x = c(9) . "
  @{[ map { c(10); c(11) } 1 ]}";
sub q { return
  c(12) }
q();
sub p { return [
  c(13), c(14) ] }
p();
sub s2 {
  return
    @y
      ? c(15) : c(16)
}
s2();
$x = lc
  c(17);
$x
  = c(18)
  . c(19);
(
  c(20),
  c(21));
PL

lines_are('a named sub with a signature default: its lines and its default\'s (#9341 #9293)',
  <<'OUT', <<'PL');
1:4 2:5 3:6 4:7 5:8 6:9 j:8 7:10 8:11 9:13 A:18 2:5 3:6 4:7 5:8 6:9 j:8 7:10 8:11 l14 10:15 B:19 4:7 5:8 6:9 j:8 7:10 8:11
OUT
use feature 'signatures'; no warnings;
sub f($p, $q = c(1),
      $r = do { c(2);
        c(3); 1 }) {
  c(4);
  my $z = j(map { c(5);
    c(6) } 1);
  for (1) { c(7);
    c(8) }
  if ($p) {
    return c(9) if $p == 1;
    eval { $z = 1 % $zero };
    l($@); c(10)
  }
}
f(1); c('A');
f(2, 3); c('B');
f(0, 3, 4);
PL

lines_are('a die and a warning name the statement\'s line, not the word\'s (#9343)',
  <<'OUT', <<'PL');
l4 l6 1:8 l9 l10 l14 l17 l18 l21 l24 2:25 l25 3:27 l28
OUT
$SIG{__WARN__} = sub { l($_[0]) }; %h = (a => 1, k => 1);
eval { open(my $f, '<', '/nonexistent/x')
  or die "no: $!" }; l($@);
eval { $zero ? 1
  : die 'x' }; l($@);
eval { c(1); die join('', $h{a},
  'x') }; l($@);
eval { if ($zero
    || die 'x') { 1 }
}; l($@);
eval { if ($zero) { 1 }
  elsif (die 'x') { 2 }
}; l($@);
$x = "a
 @{[ warn('x') ]}
 @{[ 1,
   warn('x') ]}";
$_ = 'a'; s{a}{
  warn 'x' }e;
warn $h{k},
  'x', map {
   $_ } 3;
eval { c(2); foreach my $i (1,
  die 'x') { } }; l($@);
die_at(); sub die_at { eval { c(3); return
  die 'x' }; l($@) }
PL

# -- The emission. ------------------------------------------------------------
sub count { my ($cl, $head) = @_; my @n = $cl =~ /\($head[ )]/g; return scalar @n }
{
    my $cl = transpile("\@s = sort {\n  \$a <=> \$b } \@x;\n");
    like($cl, qr/%p-sort-classic :num-asc/, 'a classic comparator on the next line is still classic');
    $cl = transpile("\@s = map { f(\$_); g(\$_) } \@x; \$x = do { f(); g() } . \"\@{[ f() ]} \$h{k} \@{[ map { f(); g() } 1 ]}\";\n");
    is(count($cl, 'p-loc-save'), 0, 'blocks and literals on the statement\'s line are not wrapped');
    $cl = transpile("\$x = \"a\n\@{\$r} \$h{f()} \${\$r}{k} \$y->[0]\";\n");
    is(count($cl, 'p-loc-save'), 0, 'a plain dereference and a subscript on a later line write none');
    $cl = transpile("\$x = \"a\n\@{[ f() ]}\n\@{[ f() ]}\";\n");
    is(count($cl, 'p-line'), 3, 'an expression on a later line writes one line each');
    is(count($cl, 'p-loc-save'), 2, '... in the one wrapper');
}

# -- The cost (#9291): a location scope per element of a map over lines. ------
{
    my $loop = 'use Time::HiRes qw(time); my @a = (1 .. 1000); my ($t0, @r) = (time); for my $n (1 .. 300) { @r = map {'
             . "\n  my \$v = \$_ + \$n;\n  \$v * 2 } \@a; }\n"
             . ' printf "%d %.3f\n", $r[-1], time - $t0;';
    my ($perl_n, $perl_t) = split ' ', `perl @{[ write_pl($loop) ]} 2>&1`;
    my ($pcl_n, $pcl_t)   = split ' ', run_cl($loop);
    is($pcl_n, $perl_n, 'a hot map whose block spans lines: the value');
    my $bound = 8 * $perl_t + 0.5;
    ok(defined $pcl_t && $pcl_t <= $bound,
       sprintf('#9291 timed: within 8x perl + 0.5 s = %.2f s (took %s s, perl %.3f s)', $bound, $pcl_t // 'NEVER', $perl_t));
}
