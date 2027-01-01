#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# interp-one-reader-01.t -- ONE reader says which variables a literal uses and
# where each name stands (s557m; docs/interp-readers-design-s557.md section 4).
#
# The binder read a literal with Pl::InterpScan, the rename of a variable with ten
# regular expressions of its own; they disagreed on `"${\$c}"` and on a bare
# `%h` in the code of an s///e, and the program read an empty variable (#9080
# #9085).  TokenUtils::interp_uses is now what both ask.
#   part 1  interp_uses on a table of tokens: the uses, each standing where it
#           says, equal to the refs the binder holds at the token;
#   part 2  a rename that misses a use DIES (Parser2::_assert_uses_met);
#   part 3  no new reader: the lookbehind "no backslash before" is the mark of a
#           scan that decides for itself whether a sigil is escaped.  Counted per
#           file of Pl/ outside InterpScan.pm; a count may only fall.  (It does
#           not see a character walk, nor cl/.)

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Find qw(find);
use FindBin qw($RealBin);
use lib "$RealBin/../..";
use Pl::VendorPPI;
use Pl::Parser2;
use Pl::Binder;
use Pl::PExpr::TokenUtils;

# ── 1. the answers ─────────────────────────────────────────────────────────
# SOURCE of one literal => its uses `CANON:SPELLED-NAME`, in order of place
my @table = (
  [ q{"$x $x"},                      '$x:x $x:x' ],
  [ q{"\$x \\\\$x"},                 '$x:x' ],
  [ q{"$x[0] $x{k} @x @x{1} $#x"},   '@x:x %x:x @x:x %x:x @x:x' ],
  [ q{"$$x[0] @$x ${$x}[1]"},        '$x:x $x:x $x:x' ],
  [ q{"${x}[0] @{x}"},               '$x:x @x:x' ],
  [ q{"100%h"},                      '' ],
  [ q{"$x::y ${x}::y"},              '$x::y:x::y $x:x' ],
  [ q{"${\$c} @{[ f(\@l) ]}"},       '$c:c @l:l' ],
  [ q{"@{[ '$n', $n, %h ]}"},        '$n:n %h:h' ],
  [ q{"@{[ $foo {'a'} ]}"},          '%foo:foo' ],
  [ q{"$a[$i + 1]"},                 '@a:a $i:i' ],
  [ q{s/$x(\w)/lk(\%m, $1, $y)/e},   '$x:x %m:m $1:1 $y:y' ],
  [ q{s/$x/\$y $z/},                 '$x:x $z:z' ],
  [ q{m{^$D[\\\\/]}},                '$D:D' ],
  [ q{m/$x # $y}. "\n/x",            '$x:x' ],
  [ q{m/(?# $x )$y/},                '$y:y' ],
  [ q{m'$x'},                        '' ],
  [ q{qq$v=\$n$},                    '$n:n' ],
  [ q{<<E} . "\n\$x \@{[ keys\n  %h ]}\nE\n", '$x:x %h:h' ],
  [ q{<<'E'} . "\n\$x\nE\n",         '' ],
);
for my $row (@table) {
  my ($lit, $want) = @$row;
  my $code = $lit =~ /^<</ ? "f($lit" =~ s/\n/);\n/r : "f($lit);\n";
  my $doc  = PPI::Document->new(\$code) or die "no document for $code";
  my ($t)  = grep { $_->isa('PPI::Token::Quote') || $_->isa('PPI::Token::HereDoc') || $_->isa('PPI::Token::Regexp') } $doc->tokens;
  my ($uses, $unread) = Pl::PExpr::TokenUtils::interp_uses($t);
  my $src  = Pl::PExpr::TokenUtils::interp_source($t) // '';
  my @at   = sort { $a->[0] <=> $b->[0] } @$uses;
  (my $name = $lit) =~ s/\n/\\n/g;
  is(join(' ', map { "$_->[2]:" . substr($src, $_->[0], $_->[1]) } @at), $want, "uses of $name");
  ok(!defined $unread, '... all of it read');
  my $b = Pl::Binder->new($doc)->bind;
  is(join(' ', sort map { $_->{canon} } @{ $b->{refs}{ Scalar::Util::refaddr($t) } || [] }),
     join(' ', sort map { $_->[2] } @$uses), '... and the binder holds the same');
}

# ── 2. a use the rename misses is a compile-time death, not another variable ─
{
  my $prog = "my \$v = 1; { my \$v = 2; }\nsub f { return \"a\$v\" }\nprint f();\n";
  my $ok = eval { Pl::Parser2->parse_code($prog) };
  like($ok // $@, qr/v__file__/, 'the lexical of this program is renamed');
  no warnings 'redefine';
  local *Pl::Parser2::_fix_interp_token = sub { 0 };
  my $got = eval { Pl::Parser2->parse_code($prog) };
  like($@, qr/the rename of `\$v` to v__file__\w+ did not reach its use at line 2 /,
    'a rename that does not reach "a$v" dies naming the variable and the line');
}

# ── 3. no new reader ───────────────────────────────────────────────────────
my %allowed = ('Parser2.pm' => 1, 'Parser.pm' => 4, 'PExpr/TokenUtils.pm' => 2, 'PExpr.pm' => 1);
my %count;
(my $pl = $RealBin) =~ s{/t/*\z}{};
find({ no_chdir => 1, wanted => sub {
  return if !/\.pm\z/ || m{/t/} || m{/InterpScan\.pm\z};
  (my $rel = $_) =~ s{\A\Q$pl\E/}{};
  open my $fh, '<', $_ or die "$_: $!";
  while (my $l = <$fh>) { $count{$rel}++ if $l !~ /^\s*#/ && index($l, '(?<!\\\\)') >= 0 }
} }, $pl);
for my $f (sort keys %{ { %allowed, %count } }) {
  my ($n, $max) = ($count{$f} // 0, $allowed{$f} // 0);
  cmp_ok($n, '<=', $max, "$f: $n of its own escape rules (at most $max; ask Pl::InterpScan or interp_uses)");
  diag("$f is down to $n: lower its number here") if $n < $max;
}

done_testing;
