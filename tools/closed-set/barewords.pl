#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# barewords.pl -- closed set (batch s556s1, task #7073): WHAT IS KNOWN OF A
# WORD x THE SLOT IT STANDS IN, perl against PCL.
#
#   barewords.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# perl asks one question when it meets a word (toke.c yyl_just_a_word_zero_gv,
# S_intuit_method, S_intuit_more, the `*' slots of op.c): what is known of this
# name NOW, and what does the slot allow.  The compiler's one answerer is
# Pl::Bareword; this table is its proof.  perl's answer is the output of
# running perl, never a list kept here.
#
# ROWS: nothing known (lower case, Capital, ALL CAPS, qualified); a sub
# declared above (the three spellings), with a `$' and with a `()' prototype;
# a constant; a sub declared BELOW; a sub of another package; an import; a
# builtin without an operand, with one, a list operator; a handle opened
# above; a handle that is also a sub; a package; a package that is also a sub.
# COLUMNS: the slots.  `strict-' = the same slot under `use strict'.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;

my $PRE = <<'EOP';
no strict; no warnings; use feature 'say';
$| = 1;
sub out { print STDOUT join('|', map { defined $_ ? $_ : 'U' } @_), "\n" }
sub UNIVERSAL::mm { my $c = shift; return "mm($c" . join(',', '', @_) . ')' }
sub UNIVERSAL::new { my $c = shift; return "new($c" . join(',', '', @_) . ')' }
sub UNIVERSAL::TIESCALAR { my $c = shift; my $n = $c; return bless [$n], 'TieK' }
sub TieK::FETCH { return "tied to $_[0][0]" }
sub star (*;$) { return 'star(' . (ref \$_[0]) . ' ' . join(',', @_) . ')' }
sub dol ($) { return "dol($_[0])" }
sub lst { return 'lst(' . join(',', @_) . ')' }
BEGIN { package Expo; $INC{'Expo.pm'} = 1; sub import { my $p = caller; my $c = shift; for my $n (@_) { *{"${p}::$n"} = sub { $main::T++; return "$n<" . join(',', @_) . '>' } } } }
EOP

# NAME => [ the word (W), what stands above the use, what stands below it ]
my $sub = sub { my ($n, $p) = @_; return "sub $n" . ($p // '') . " { \$main::T++; return '$n<' . join(',', \@_) . '>' }" };
my $fh  = sub { my ($n) = @_; return "{ open(my \$o, '>', 'h'); print \$o \"l1\\nl2\\n\"; close(\$o) } open($n, '+<', 'h');" };
my @X = (
  [none_lower   => 'nnw%N%',        '',                                    ''],
  [none_cap     => 'Nnw%N%',        '',                                    ''],
  [none_caps    => 'NNW%N%',        '',                                    ''],
  [none_qual    => 'Nq%N%::nnw',    '',                                    ''],
  [sub_lower    => 'sbw%N%',        $sub->('sbw%N%'),                      ''],
  [sub_cap      => 'Sbw%N%',        $sub->('Sbw%N%'),                      ''],
  [sub_caps     => 'SBW%N%',        $sub->('SBW%N%'),                      ''],
  [sub_unary    => 'SBU%N%',        $sub->('SBU%N%', ' ($)'),              ''],
  [sub_term     => 'sbt%N%',        $sub->('sbt%N%', ' ()'),               ''],
  [sub_qual     => 'Sq%N%::sbw',    $sub->('Sq%N%::sbw'),                  ''],
  [const        => 'KON%N%',        "use constant KON%N% => 'kv';",        ''],
  [below        => 'blw%N%',        '',                                    $sub->('blw%N%')],
  [below_caps   => 'BLW%N%',        '',                                    $sub->('BLW%N%')],
  [other_lower  => 'oth%N%',        'package Ot%N% { ' . $sub->('oth%N%') . ' }', ''],
  [other_caps   => 'OTH%N%',        'package Ot%N% { ' . $sub->('OTH%N%') . ' }', ''],
  [import_lower => 'imw%N%',        "BEGIN { Expo->import('imw%N%') }",    ''],
  [import_caps  => 'IMW%N%',        "BEGIN { Expo->import('IMW%N%') }",    ''],
  [handle_caps  => 'FHW%N%',        $fh->('FHW%N%'),                       ''],
  [handle_lower => 'fhw%N%',        $fh->('fhw%N%'),                       ''],
  [handle_sub   => 'FHS%N%',        $fh->('FHS%N%') . ' ' . $sub->('FHS%N%'), ''],
  [pkg_cap      => 'Pkw%N%',        'package Pkw%N% { our $v = 1 }',       ''],
  [pkg_caps     => 'PKW%N%',        'package PKW%N% { our $v = 1 }',       ''],
  [pkg_lower    => 'pkw%N%',        'package pkw%N% { our $v = 1 }',       ''],
  [pkg_sub      => 'Pks%N%',        'package Pks%N% { our $v = 1 } ' . $sub->('Pks%N%'), ''],
  [b_none       => 'wantarray',     '',                                    ''],
  [b_unary      => 'lc',            '$_ = "TT";',                          ''],
  [b_list       => 'reverse',       '',                                    ''],
);

# [ the slot, the code, is it run under strict too ]
my @P = (
  # a term
  [stmt       => 'W; out("on");', 1],
  [stmt_args  => 'my $r = W 1, 2; out($r);', 1],
  [stmt_scalar => 'my $v = 7; my $r = W $v; out($r);', 1],
  [stmt_str   => 'my $r = W "s"; out($r);'],
  [stmt_brack => 'my $r = W [1]; $r =~ s/\(0x\w+\)//; out($r);'],
  [paren      => 'my $r = W(3); out($r);', 1],
  [paren_none => 'my $r = W(); out($r);', 1],
  [assign     => 'my $r = W; out($r);', 1],
  [list_first => 'my @r = (W, 2); out(@r);', 1],
  [list_last  => 'my @r = (2, W); out(@r);', 1],
  [list_only  => 'my @r = (W); out(@r);'],
  [aref       => 'my $r = [W, 1]; out(@$r);'],
  [href       => 'my $r = { k => W }; out(%$r);', 1],
  [arg_only   => 'out(lst(W));', 1],
  [arg_bare   => 'my $r = lst W; out($r);'],
  [arg_bare2  => 'my $r = lst W, 1; out($r);', 1],
  [arg_dol    => 'my $r = dol W; out($r);'],
  [return     => 'my $f = sub { return W }; out($f->());', 1],
  [tail       => 'my $f = sub { W }; out($f->());', 1],
  [ternary    => 'out(1 ? W : 2);', 1],
  [cat_left   => 'out(W . "x");', 1],
  [cat_right  => 'out("x" . W);', 1],
  [eq_left    => 'out((W eq "q") ? 1 : 0);'],
  [plus       => 'my $r = W + 1; out($r);'],
  [minus      => 'my $r = W - 1; out($r);'],
  [repeat     => 'my $r = W x 2; out($r);'],
  [oror       => 'my $r = W || 3; out($r);', 1],
  [neg        => 'my $r = -W; out($r);', 1],
  [neg_space  => 'my $r = - W; out($r);'],
  [not        => 'my $r = !W; out($r ? 1 : 0);'],
  [interp_at  => 'my @a = (5, 6); out("$a[W]");'],
  [arr_ix     => 'my @a = (5, 6); out($a[W]);'],
  [postderef  => 'my @r = W->@*; out(scalar @r);'],
  # quoted
  [hash_key   => 'my %h = ("W" => 5, x => 6); out($h{W});', 1],
  [hash_neg   => 'my %h = ("-W" => 5); out($h{-W});'],
  [hash_plus  => 'my %h = ("W" => 5); out($h{+W});'],
  [interp_key => 'my %h = ("W" => 5); out("$h{W}");'],
  [fat        => 'my @r = (W => 1); out(@r);', 1],
  [fat_neg    => 'my @r = (-W => 1); out(@r);', 1],
  # a class
  [invocant   => 'out(W->mm(1));', 1],
  [inv_bare   => 'out(W->mm);', 1],
  [inv_colon  => 'out(W::->mm(1));', 1],
  [new        => 'my $r = new W; out($r);', 1],
  [new_paren  => 'my $r = new W(1); out($r);', 1],
  [new_args   => 'my $r = new W 1, 2; out($r);'],
  [indir      => 'my $r = mm W; out($r);'],
  [indir_paren => 'my $r = mm W(1); out($r);'],
  [indir_args => 'my $r = mm W 1; out($r);'],
  [bless      => 'out(ref(bless {}, W));', 1],
  [bless_paren => 'out(ref(bless({}, W)));', 1],
  [tie        => q{my $t; eval { tie $t, W }; out($@ =~ /via package "(.*?)"/ ? $1 : $t =~ /tied to (.*)/);}, 1],
  [tie_paren  => q{my $t; eval { tie($t, W) }; out($@ =~ /via package "(.*?)"/ ? $1 : $t =~ /tied to (.*)/);}],
  # a handle
  [print      => 'print W "a\n"; close(W); out("on");', 1],
  [print_lone => '$_ = "T"; print W; out(""); out("on");'],
  [print_comma => 'print W, "a"; out("");'],
  [print_op   => 'print W . "a"; out("");'],
  [print_minus => 'print W -1; out("");'],
  [print_list => 'print W ("a", "b"); out("");'],
  [print_paren => 'print(W "a"); out("");'],
  [print_plone => '$_ = "T"; print(W); out("");'],
  [print_pcomma => 'print(W, "a"); out("");'],
  [print_block => 'print {W} "a"; out("");'],
  [printf     => 'printf W "%s", "a"; out("");'],
  [readline   => 'my $l = <W>; out($l);', 1],
  [readline_f => 'my $l = readline(W); out($l);'],
  [eof        => 'my $r = eof(W); out($r ? 1 : 0);'],
  [close      => 'my $r = close(W); out($r ? 1 : 0);', 1],
  [close_bare => 'my $r = close W; out($r ? 1 : 0);'],
  [tell       => 'my $r = tell(W); out($r);'],
  [fileno     => 'my $r = defined(fileno(W)); out($r ? 1 : 0);'],
  [binmode    => 'my $r = binmode W; out($r ? 1 : 0);'],
  [open_new   => 'open(W, "<", $0) or out("no"); out("on");'],
  [open_dup   => 'my $r = open(my $d, ">&", W); out($r ? 1 : 0);'],
  [select     => 'my $o = select(W); select($o); out("on");'],
  [ftest      => 'my $r = -e W; out($r ? 1 : 0);', 1],
  [ftest_f    => 'my $r = (-f W) ? 1 : 0; out($r);'],
  [stat       => 'my @r = stat W; out(scalar @r);'],
  [stat_paren => 'my @r = stat(W); out(scalar @r);'],
  [star       => 'my $r = star W; out($r);', 1],
  [star_paren => 'my $r = star(W, 1); out($r);', 1],
  # a sub name
  [sort_list  => 'my @l = (3, 1, 2); my @r = sort W @l; out(scalar @r);', 1],
  [sort_plist => 'my @l = (3, 1, 2); my @r = sort(W @l); out(scalar @r);'],
  [sort_comma => 'my @r = sort(W, "b", "a"); out(@r);'],
  [sort_bcomma => 'my @r = sort W, "b", "a"; out(@r);'],
  [sort_only  => 'my @r = sort(W); out(scalar @r);'],
  [map_expr   => 'my @r = map(W, 1, 2); out(@r);'],
  [map_bare   => 'my @r = map W, 1, 2; out(@r);'],
  [map_block  => 'my @r = map { W } 1, 2; out(@r);'],
  [grep_expr  => 'my @r = grep(W, 1, 2); out(scalar @r);'],
  [amp        => 'my $r = &W(1); out($r);'],
  [amp_ref    => 'out(ref(\&W));'],
  [amp_def    => 'out(defined(&W) ? 1 : 0);'],
  # a name
  [glob       => 'my $r = *W; out($r);'],
  [defined    => 'out(defined(W) ? 1 : 0);'],
  [lc         => 'out(lc(W));'],
  [length     => 'my $r = length W; out($r > 0 ? 1 : 0);'],
  [ref        => 'out(ref(W));'],
  [scalar     => 'out(scalar(W));'],
  [push       => 'my @a; push @a, W; out(@a);', 1],
  [join       => 'out(join("-", W, 1));', 1],
  [require    => 'my $r = eval { require W; 1 }; out($r ? 1 : $@ =~ /^(Can.t locate \S+)/);'],
  [goto       => 'goto W; out("skipped"); W: out("there");'],
  [next       => 'W: for my $i (1, 2) { for my $j (1, 2) { out("$i$j"); next W } }'],
  [last       => 'W: for my $i (1, 2) { for my $j (1, 2) { out("$i$j"); last W } }'],
);

sub cells {
  my @c;
  for my $x (@X) {
    my ($xn, $w, $above, $below) = @$x;
    for my $p (@P) {
      my ($pn, $code, $strict) = @$p;
      next if $pn =~ /^(?:goto|next|last)$/ && $w =~ /::/;
      (my $use = $code) =~ s/\bW\b/$w/g;
      for my $s ('', $strict ? 'strict-' : ()) {
        push @c, ClosedSet::cell(id => "w-$xn-$s$pn", set => 'barewords', name => $xn, shape => "$s$pn",
                                 flags => 'rc01', pre => $PRE,
                                 body => ($above ? "$above\n" : '') . ($s ? "use strict;\n" : '') . "$use\nout('called', \$main::T);\n$below\n");
      }
    }
  }
  return \@c;
}

ClosedSet::cli('barewords', \&cells);
