#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# import-facts.pl -- closed set (batch s556t2, task #7300 step zero): WHAT A
# `use' LINE TELLS THE PARSE x HOW THE MODULE INSTALLS IT x WHERE THE LINE
# STANDS x HOW THE MODULE IS FOUND, each cell run twice (cold, warm).
#
#   import-facts.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#   import-facts.pl doors DIR RUN OUT [--jobs N]
#
# perl compiles a line after the `use' lines above it have RUN, so a sub, its
# prototype, a constant, a builtin's replacement and a hint decide how the
# rest of the file is read.  PCL reads the file without running it and learns
# the same facts through separate DOORS; this table shows which door knew what.
#
# A CELL is a directory: main.pl and its modules under mods/.  Its NAME is the
# FACT, its SHAPE is HOW.WHERE.FOUND.  `use strict' and `use warnings' are on;
# where perl itself knows nothing of the word (WHERE unimported, required,
# otherpkg) and for the hints, `no strict'.
#
# THE CUT (the whole product is about 50,000 cells):
#   A  FACT x HOW             top, found by `use lib DIR'
#   B  FACT x WHERE           HOW export (a text a reader can follow) and
#                             glob (an import method that assigns globs)
#   C  FACT x FOUND           the same two HOWs, at the top
#   D  HOW x WHERE, HOW x FOUND, WHERE x FOUND
#                             for three witnesses: one-comma `($)', block-list
#                             `(&@)', term-plus `()'
# So every pair of values of two dimensions is there; left out are triples
# (a rare fact, installed in a rare way, at a rare place) beyond the witnesses.
#
# `doors' runs the cells that are wrong on BOTH runs once more, cold, with
# `pcl --ask-perl-about-imports' (a cell with a row in OUT is not run again:
# delete the file, or its row, to ask anew) and prints the DOOR MAP, FACT x HOW.
use strict;
use warnings;
use Digest::MD5 qw(md5_hex);
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;

# ------------------------------------------------------------------ the FACTS
# kind    sub | const | over (a builtin's name) | hint
# proto   undef = none;  body: what the sub does;  expr: the list whose items
# are printed, %F the word;  pre: statements before it;  post: after it.
my $LIST  = q{return 'f<' . join(',', map { ref $_ || $_ // 'U' } @_) . '>'};
my $BLOCK = q{my $c = shift; return 'b<' . join(',', ref $c eq 'CODE' ? $c->(7) : 'NOT A BLOCK', @_) . '>'};
my $BLIST = q{my $c = shift; return ref $c eq 'CODE' ? map { $c->($_) } @_ : ('NOT A BLOCK', @_)};
my $PRE   = q{my $x = 2; my @a = (4, 5, 6); my %h = (k => 1);};
my @FACT = (
  # a sub exists
  { n => 'sub-args',    kind => 'sub', expr => '%F 1, 2' },
  { n => 'sub-var',     kind => 'sub', expr => '%F $x, 5' },
  { n => 'sub-bare',    kind => 'sub', expr => '%F' },
  { n => 'sub-or',      kind => 'sub', expr => '%F || 3' },
  { n => 'list-args',   kind => 'sub', proto => '@', expr => '%F 1, 2' },
  # a block without `sub'
  { n => 'block-list',  kind => 'sub', proto => '&@',  body => $BLIST, expr => '%F { $_[0] + 1 } 1, 2' },
  { n => 'block-only',  kind => 'sub', proto => '&;@', body => $BLOCK, expr => '%F { "in$_[0]" }' },
  # a named unary
  { n => 'one-comma',   kind => 'sub', proto => '$',  expr => '%F $x, 5' },
  { n => 'one-less',    kind => 'sub', proto => '$',  body => 'return $_[0]', expr => '(%F $x < 3) ? "less" : "not"' },
  { n => 'one-array',   kind => 'sub', proto => '$',  expr => '%F(@a)' },
  { n => 'topic-bare',  kind => 'sub', proto => '_',  expr => '%F', pre => q{local $_ = 'T';} },
  { n => 'topic-comma', kind => 'sub', proto => '_',  expr => '%F $x, 5' },
  { n => 'opt-comma',   kind => 'sub', proto => ';$', expr => '%F $x, 5' },
  # a term
  { n => 'term-plus',   kind => 'sub', proto => '', body => 'return 40', expr => '%F + 1, 7' },
  { n => 'term-slash',  kind => 'sub', proto => '', body => 'return 40', expr => '%F / 2, 6 / 3' },
  { n => 'term-less',   kind => 'sub', proto => '', body => 'return 40', expr => '(%F < 50) ? "less" : "not"' },
  { n => 'term-neg',    kind => 'sub', proto => '', body => 'return 40', expr => '-%F, 7' },
  { n => 'term-fat',    kind => 'sub', proto => '', body => 'return 40', expr => '%F => 1' },
  { n => 'const-plus',  kind => 'const', value => '40',      expr => '%F + 1, 7' },
  { n => 'const-neg',   kind => 'const', value => '40',      expr => '-%F, 7' },
  { n => 'const-list',  kind => 'const', value => '4, 5, 6', expr => '(%F)[1], scalar(my @l = %F)' },
  # the arguments' context, a reference taken
  { n => 'two-array',   kind => 'sub', proto => '$$',     expr => '%F(@a, 5)' },
  { n => 'aref',        kind => 'sub', proto => '\@',     expr => '%F @a' },
  { n => 'aref-more',   kind => 'sub', proto => '\@@',    expr => '%F @a, 9' },
  { n => 'anyref',      kind => 'sub', proto => '\[$@%]', expr => '%F %h' },
  { n => 'cref',        kind => 'sub', proto => '\&',     expr => '%F &main::out' },
  { n => 'star',        kind => 'sub', proto => '*;$',    expr => '%F Wrd, 5' },
  # a builtin replaced
  { n => 'over-time',   kind => 'over', word => 'time', expr => '%F', flags => 'digits' },
  { n => 'over-hex',    kind => 'over', word => 'hex',  expr => '%F 10, 5' },
  { n => 'over-open',   kind => 'over', word => 'open', expr => q{%F(my $f, '<', 'none')} },
  { n => 'over-die',    kind => 'over', word => 'die',  expr => q{%F 'x', 1} },
  # a hint (`warnings' has no row: PCL does not model it, #221, so no cell could tell
  # whether the import was read)
  { n => 'hint-strict',   kind => 'hint', set => 'strict->import;',             expr => 'eval { my $n = "nn"; my @r = @$n; 1 } ? "lax" : "strict"' },
  { n => 'hint-say',      kind => 'hint', set => q{feature->import('say');},    expr => '$x', pre => q{say 'said';} },
  { n => 'hint-sig',      kind => 'hint', set => q{feature->import('signatures');}, expr => 'sg(1)', pre => 'sub sg ($p, $q = 3) { return "$p-$q" }' },
  { n => 'hint-utf8',     kind => 'hint', set => 'utf8->import;',               expr => qq{length("\xc3\xa9")} },
);

# ------------------------------------------------------------------- the HOWS
# Each: (text pieces) -> { files, use (the words behind `use M'), begin (what
# stands in a BEGIN for it), qual (the package a qualified call names) }.
# I = { M (the module), N (its second module), F (the name), fact }.
my $EX  = q{require Exporter; our @ISA = ('Exporter');};
my $CAL = q{my $c = caller; no strict 'refs';};
sub sub_text  { my ($i) = @_; my $f = $i->{fact}; return "sub $i->{F}" . (defined $f->{proto} ? " ($f->{proto})" : '') . ' { ' . ($f->{body} // $LIST) . ' }' }
sub anon_text { my ($i) = @_; my $f = $i->{fact}; return 'sub'          . (defined $f->{proto} ? " ($f->{proto})" : '') . ' { ' . ($f->{body} // $LIST) . ' }' }
sub def_text  { my ($i) = @_; return $i->{fact}{kind} eq 'const' ? "use constant $i->{F} => ($i->{fact}{value});" : sub_text($i) }
sub file_of   { my ($m) = @_; return 'mods/' . ($m =~ s{::}{/}gr) . '.pm' }
sub module    { my ($m, @l) = @_; return (file_of($m) => join("\n", "package $m;", 'use strict; use warnings;', @l, '1;') . "\n") }
sub exporting { my ($m, $i, $def) = @_; return module($m, $EX, "our \@EXPORT = ('$i->{F}');", $def // def_text($i)) }

my %SUBS  = map { $_ => 1 } qw(sub over);
my %NAMED = (%SUBS, const => 1);
my @HOW = (
  [export    => \%NAMED, sub { my $i = shift; return { files => { exporting($i->{M}, $i) } } }],
  [useexp    => \%NAMED, sub { my $i = shift; return { files => { module($i->{M}, q{use Exporter 'import';}, "our \@EXPORT = ('$i->{F}');", def_text($i)) } } }],
  [named     => \%NAMED, sub { my $i = shift; return { files => { module($i->{M}, q{use Exporter 'import';}, "our \@EXPORT_OK = ('$i->{F}');", def_text($i)) }, args => "'$i->{F}'" } }],
  [tag       => \%NAMED, sub { my $i = shift; return { files => { module($i->{M}, q{use Exporter 'import';}, "our \@EXPORT_OK = ('$i->{F}');", 'our %EXPORT_TAGS = (all => \@EXPORT_OK);', def_text($i)) }, args => "':all'" } }],
  [glob      => \%NAMED, sub { my $i = shift; return { files => { module($i->{M}, def_text($i), "sub import { $CAL *{\"\${c}::$i->{F}\"} = \\&$i->{F}; return }") } } }],
  [globload  => \%NAMED, sub { my $i = shift; return { files => { module($i->{M}, def_text($i), "{ $CAL *{\"\${c}::$i->{F}\"} = \\&$i->{F}; }") } } }],
  [begin     => \%NAMED, sub { my $i = shift; return { files => { exporting($i->{M}, $i, $i->{fact}{kind} eq 'const' ? "BEGIN { require constant; constant->import($i->{F} => ($i->{fact}{value})) }"
                                    : "BEGIN { no strict 'refs'; *{'$i->{M}::$i->{F}'} = " . anon_text($i) . ' }') } } }],
  [loop      => \%NAMED, sub { my $i = shift; return { files => { exporting($i->{M}, $i, $i->{fact}{kind} eq 'const' ? "require constant; for my \$n ('$i->{F}') { constant->import(\$n => ($i->{fact}{value})) }"
                                    : "for my \$n ('$i->{F}') { no strict 'refs'; *{\$n} = " . anon_text($i) . ' }') } } }],
  [streval   => \%NAMED, sub { my $i = shift; my $t = def_text($i); return { files => { exporting($i->{M}, $i, "eval q\x01$t 1\x01 or die \$@;") } } }],
  [setproto  => { sub => 1 }, sub { my $i = shift; return undef if !defined $i->{fact}{proto};
                                    return { files => { exporting($i->{M}, $i, "use Scalar::Util ();\nsub $i->{F} { " . ($i->{fact}{body} // $LIST) . " }\n&Scalar::Util::set_prototype(\\&$i->{F}, '$i->{fact}{proto}');") } } }],
  [subproto  => { sub => 1 }, sub { my $i = shift; return undef if !defined $i->{fact}{proto};
                                    return { files => { exporting($i->{M}, $i, "use Sub::Util ();\nsub $i->{F} { " . ($i->{fact}{body} // $LIST) . " }\nSub::Util::set_prototype('$i->{fact}{proto}', \\&$i->{F});") } } }],
  [reexport  => \%NAMED, sub { my $i = shift; return { files => { exporting($i->{N}, $i), module($i->{M}, "use $i->{N};", $EX, "our \@EXPORT = \@$i->{N}::EXPORT;") } } }],
  [tolevel   => \%NAMED, sub { my $i = shift; return { files => { exporting($i->{N}, $i), module($i->{M}, "use $i->{N} ();", "sub import { $i->{N}->export_to_level(1, '$i->{N}'); return }") }, qual => $i->{N} } }],
  [evalinto  => \%NAMED, sub { my $i = shift; return { files => { exporting($i->{N}, $i), module($i->{M}, "use $i->{N} ();", "sub import { my \$c = caller; eval \"package \$c; $i->{N}->import; 1\" or die \$@; return }") }, qual => $i->{N} } }],
  [autoload  => { sub => 1 }, sub { my $i = shift; my $p = $i->{fact}{proto};
                                    return { files => { exporting($i->{M}, $i, "sub $i->{F}" . (defined $p ? " ($p)" : '') . ";\nour \$AUTOLOAD;\nsub AUTOLOAD { no strict 'refs'; no warnings; my \$n = \$AUTOLOAD; return if \$n =~ /DESTROY/; *{\$n} = " . anon_text($i) . "; goto &\$n }") } } }],
  [second    => \%NAMED, sub { my $i = shift; my $in = "$i->{M}::In"; my %t = exporting($in, $i); my ($t) = values %t; $t =~ s/^1;$//m;
                                    return { files => { file_of($i->{M}) => "package $i->{M};\nour \$V = 1;\n${t}1;\n" }, use => "use $i->{M} (); BEGIN { $in->import }", begin => "require $i->{M}; $in->import", qual => $in } }],
  # a user's module under a name the module scan skips or PCL ships
  (map { my $ns = $_; [ 'ns-' . lc($ns), { %NAMED, hint => 1 }, sub { my $i = shift; my $m = "${ns}::$i->{M}";
      return { M => $m, files => { $i->{fact}{kind} eq 'hint' ? hint_module($m, "sub import { $i->{fact}{set} return }") : exporting($m, $i) } } } ] }
    qw(IO File List POSIX Carp Exporter)),
  [global    => { over => 1 }, sub { my $i = shift; return { files => { module($i->{M}, def_text($i), "BEGIN { no warnings; *CORE::GLOBAL::$i->{F} = \\&$i->{F} }") } } }],
  [usesubs   => { over => 1 }, sub { my $i = shift; return { files => { module($i->{M}) }, use => "use subs '$i->{F}'; " . sub_text($i), only => qr/^(?:top|package|block|streval)$/ } }],
  [shim      => { sub => 1, const => 1 }, \&shim_how],
  # the hints: how the import method switches them on
  [method    => { hint => 1 }, sub { my $i = shift; return { files => { hint_module($i->{M}, "sub import { $i->{fact}{set} return }") } } }],
  [hintloop  => { hint => 1 }, sub { my $i = shift; my ($m, $a) = $i->{fact}{set} =~ /^(\w+)->import(.*);$/;
                                     return { files => { hint_module($i->{M}, "sub import { \$_->import$a for qw($m); return }") } } }],
  [hintnest  => { hint => 1 }, sub { my $i = shift; return { files => { hint_module($i->{N}, "sub import { $i->{fact}{set} return }"), module($i->{M}, "use $i->{N} ();", "sub import { $i->{N}->import; return }") } } }],
  [hintexp   => { hint => 1 }, sub { my $i = shift; return { files => { hint_module($i->{M}, $EX, "our \@EXPORT = ('zzz'); sub zzz { 1 }", "sub import { $i->{fact}{set} goto &Exporter::import }") } } }],
);
sub hint_module { my ($m, @l) = @_; return module($m, 'use utf8 (); use feature ();', @l) }

# PCL's own lib/: a shipped module that gives the fact -- FACT => [module, word]
my %SHIM = (
  'sub-args'  => [ 'List::Util', 'sum' ],            'sub-var'   => [ 'List::Util', 'sum' ],
  'list-args' => [ 'List::Util', 'max' ],            'block-list' => [ 'List::Util', 'first', '%F { $_ > 1 } 1, 2' ],
  'one-comma' => [ 'Scalar::Util', 'readonly' ],     'one-less'  => [ 'Scalar::Util', 'looks_like_number' ],
  'one-array' => [ 'Scalar::Util', 'looks_like_number' ],
  'term-plus' => [ 'POSIX', 'DBL_DIG' ],  'term-slash' => [ 'POSIX', 'DBL_DIG' ],  'term-less' => [ 'POSIX', 'DBL_DIG' ],
  'term-neg'  => [ 'POSIX', 'DBL_DIG' ],  'term-fat'   => [ 'POSIX', 'DBL_DIG' ],
  'const-plus' => [ 'Fcntl', 'LOCK_EX' ], 'const-neg'  => [ 'Fcntl', 'LOCK_EX' ],
);
sub shim_how {
  my ($i) = @_;
  my $s = $SHIM{ $i->{fact}{n} } or return undef;
  return { M => $s->[0], F => $s->[1], expr => $s->[2], files => { module($i->{M}) }, args => "'$s->[1]'", found => 'pcl' };
}

# ----------------------------------------------------------------- the WHERES
# (use line, begin text, statements that hold the call) -> the program
my @WHERE = (
  [top        => sub { my $o = shift; return "$o->{use}\n$o->{call}" }],
  [package    => sub { my $o = shift; return "package Pk;\n$o->{use}\n$o->{call}" }],
  # the fact is package main's; package Ot has a sub of the same name, no
  # prototype, from an import that no text shows (#8652)
  [otherpkg   => sub { my $o = shift; return undef if $o->{kind} eq 'hint' || $o->{word} =~ /^(?:time|die|open)$/;
                       return "$o->{use}\npackage Ot;\nuse $o->{Q};\n$o->{call}" }],
  [block      => sub { my $o = shift; return "{\n$o->{use}\n$o->{call}\n}" }],
  [begin      => sub { my $o = shift; return "BEGIN { $o->{begin} }\n$o->{call}" }],
  [useargs    => sub { my $o = shift; return "use constant RR => do { $o->{use} $o->{pre} join('~', $o->{expr}) };\nout(RR);" }],
  [streval    => sub { my $o = shift; return "eval q\x02$o->{use}\n$o->{call}\n1\x02 or out('eval failed');" }],
  [laterstr   => sub { my $o = shift; return "$o->{use}\neval q\x02$o->{call}\n1\x02 or out('eval failed');" }],
  [unimported => sub { my $o = shift; return "use $o->{M} ();\n$o->{call}" }],
  [no         => sub { my $o = shift; return "$o->{use}\nno $o->{M};\n$o->{call}" }],
  [required   => sub { my $o = shift; return undef if $o->{kind} eq 'hint'; return "require $o->{M};\n$o->{qcall}" }],
  [qualified  => sub { my $o = shift; return undef if $o->{kind} eq 'hint'; return "use $o->{M} ();\n$o->{qcall}" }],
);
my %LAX = map { $_ => 1 } qw(otherpkg unimported required);

# ----------------------------------------------------------------- the FOUNDS
my @FOUND = (
  [lib     => "use lib 'mods';\n",                              ''],
  [findbin => qq{use FindBin;\nuse lib "\$FindBin::Bin/mods";\n}, ''],
  [switch  => '',                                               'inc-switch'],
  [env     => '',                                               'inc-env'],
);

# ------------------------------------------------------------------- the cells
sub one_cell {
  my ($fact, $how, $where, $found) = @_;
  return () if !$how->[1]{ $fact->{kind} };
  my $shape = "$how->[0].$where->[0].$found->[0]";
  my $id    = "i-$fact->{n}-" . ($shape =~ s/\./-/gr);
  # a module name of this cell alone, and of no module anywhere
  my $h = substr(md5_hex($id), 0, 7);
  my %i = (M => "Zq$h", N => "Zr$h", fact => $fact,
           F => $fact->{word} // ($fact->{kind} eq 'const' || $fact->{n} =~ /^term/ ? 'ZKN' : 'zfn'));
  my $r = $how->[2]->(\%i) or return ();
  return () if $r->{only} && $where->[0] !~ $r->{only};
  return () if $r->{found} && $found->[0] ne 'lib';
  $shape = "$how->[0].$where->[0].$r->{found}" if $r->{found};
  my $m = $r->{M} // $i{M};
  my $f = $r->{F} // $i{F};
  my $args = $r->{args} // '';
  my $expr = $r->{expr} // $fact->{expr};
  my $pre  = $PRE . ($fact->{pre} ? " $fact->{pre}" : '');
  my %o = (M => $m, Q => "Zs$h", kind => $fact->{kind}, word => $f, pre => $pre,
           use   => $r->{use}   // "use $m" . ($args ? " $args" : '') . ';',
           begin => $r->{begin} // "require $m; $m->import($args)");
  my $q = ($r->{qual} // $m) . "::$f";
  $o{expr}  = $expr =~ s/%F/$f/gr;
  $o{call}  = "$pre\nmain::out($o{expr});";
  $o{qcall} = "$pre\nmain::out(" . ($expr =~ s/%F/$q/gr) . ');';
  my $body = $where->[1]->(\%o) // return ();
  my %files = %{ $r->{files} };
  if ($where->[0] eq 'otherpkg') {
    %files = (%files, module($o{Q}, "my \$s = sub { return 'q<' . join(',', map { ref \$_ || \$_ // 'U' } \@_) . '>' };",
                             "sub import { $CAL no warnings; *{\$c . '::' . '$f'} = \$s; return }"));
  }
  my $strict = $LAX{ $where->[0] } || $fact->{kind} eq 'hint' ? "no strict; no warnings;\n" : "use strict; use warnings;\n";
  # the hint table's own subject must not be on already
  my $src = "# closed-set cell: import-facts $fact->{n} $shape\n$found->[1]$strict"
          . "sub out { print join('~', map { \$_ // 'U' } \@_), \"\\n\"; return }\n$body\nprint \"end\\n\";\n";
  tr/\x01/~/, tr/\x02/~/ for $src, values %files;
  return { id => $id, set => 'import-facts', name => $fact->{n}, shape => $shape,
                             flags => join(',', grep { length } 'rc01', $fact->{flags} // '', $found->[2]), src => $src, files => \%files };
}

sub cells {
  my %f = map { $_->{n} => $_ } @FACT;
  my %h = map { $_->[0] => $_ } @HOW;
  my %w = map { $_->[0] => $_ } @WHERE;
  my ($top, $lib) = ($w{top}, $FOUND[0]);
  my (%c, @c);
  my $add = sub { for my $c (one_cell(@_)) { push @c, $c if !$c{ $c->{id} }++ } };
  for my $f (@FACT) {
    my @two = @h{ $f->{kind} eq 'hint' ? qw(method hintexp) : qw(export glob) };
    $add->($f, $_, $top, $lib) for @HOW;                                                # A
    for my $h (@two) { $add->($f, $h, $_, $lib) for @WHERE }                            # B
    for my $h (@two) { $add->($f, $h, $top, $_) for @FOUND }                            # C
  }
  for my $f (@f{qw(one-comma block-list term-plus)}) {                                  # D
    for my $h (@HOW) {
      $add->($f, $h, $_, $lib) for @WHERE;
      $add->($f, $h, $top, $_) for @FOUND;
    }
    for my $w (@WHERE) { $add->($f, $h{export}, $w, $_) for @FOUND }
  }
  return \@c;
}

# ------------------------------------------------------------------- the doors
# Of a differing cell, what each run says; of an equal one, its first run.
sub doors {
  my ($dir, $run, $out, @rest) = @_;
  die "usage: import-facts.pl doors DIR RUN OUT [--jobs N]\n" if !defined $out;
  my %o = @rest;
  my (%v, @both, @kept);
  open my $in, '<', $run or die "$run: $!";
  while (<$in>) {
    next if /^#/;
    chomp;
    my (undef, $n, $s, undef, $k, $id) = split /\t/;
    next if $k eq 'PERL-REFUSES';
    my ($cold, $warm) = $k =~ /^(.*?)>(.*)$/ ? ($1, $2) : ($k, $k);
    my $ok = qr/^(?:SAME|STDERR-ONLY)$/;
    my $d = $cold =~ $ok && $warm =~ $ok ? 'cold' : $warm =~ $ok ? 'warm' : $cold =~ $ok ? 'lost' : 'both';
    $v{$id} = [ $n, $s, $d, $cold ];
    push @both, $id if $d eq 'both';
  }
  my %ask = map { $_ => 1 } @both;
  if (open my $old, '<', $out) {
    @kept = grep { !/^#/ && delete $ask{ (split /\t|\n/)[6] } } <$old>;
  }
  my $rows = [ @kept, @{ ClosedSet::ask_cells(dir => $dir, jobs => $o{'--jobs'} // 1, only => \%ask) } ];
  my %said;
  open my $o, '>', $out or die "$out: $!";
  print $o "# name\tshape\tcold\twarm\task\tthe detector on the first run\tid\n", @$rows;
  close $o or die "$out: $!";
  for (@$rows) {
    chomp(my $r = $_);
    my (undef, undef, undef, undef, $ask, $det, $id) = split /\t/, $r;
    $v{$id}[2] = $ask =~ /^(?:SAME|STDERR-ONLY)$/ ? 'ask' : 'never';
    $said{$id} = $det;
  }
  my (%n, %map, %how, %fact);
  for my $id (keys %v) {
    my ($n, $s, $d) = @{ $v{$id} };
    $n{$d}++;
    my ($h, $w, $f) = split /\./, $s;
    $how{$h}{$d}++;
    $fact{$n}{$d}++;
    $map{$n}{$h} = $d if $w eq 'top' && $f =~ /^(?:lib|pcl)$/;
  }
  my %letter = (cold => 'c', warm => 'W', lost => 'L', ask => 'A', never => '-');
  print join(' ', map { "$_=" . ($n{$_} // 0) } qw(cold warm lost ask never)),
        '; of ask + never the detector announced ', scalar(grep { $_ eq 'announced' } values %said), "\n";
  my @h = map { $_->[0] } @HOW;
  print "FACT x HOW at the top, `use lib DIR': c equal on the first run, W only on the second, L only on the first, A only with ask-perl, - never, . no such cell\n";
  printf "%2d %s\n", $_ + 1, $h[$_] for 0 .. $#h;
  printf "%-14s%s\n", '', join '', map { sprintf '%3d', $_ + 1 } 0 .. $#h;
  for my $f (@FACT) {
    printf "%-14s%s\n", $f->{n}, join '', map { '  ' . (defined $map{ $f->{n} }{$_} ? $letter{ $map{ $f->{n} }{$_} } : '.') } @h;
  }
  for my $t ([ 'HOW', \%how ], [ 'FACT', \%fact ]) {
    print "$t->[0]: cold warm lost ask never (every cell)\n";
    printf "  %-14s %4d %4d %4d %4d %4d\n", $_, map { $_ // 0 } @{ $t->[1]{$_} }{qw(cold warm lost ask never)} for sort keys %{ $t->[1] };
  }
  return;
}

ClosedSet::cli('import-facts', \&cells, doors => \&doors);
