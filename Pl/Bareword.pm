# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later
package Pl::Bareword;

# WHAT IS THIS WORD?  The compiler's ONE answerer (task #7073, s556s1;
# docs/ir-spec.md "Barewords").
#
#   my $kind = Pl::Bareword::kind($name, $slot, $site);
#
# perl asks one question when it meets a word: what is known of this name NOW,
# in this package -- and the SLOT it stands in says which answers are open
# (toke.c yyl_just_a_word and S_intuit_method; op.c's `*' slots).  So the slots
# are DATA (%SLOT below), the knowledge is one set of questions (%FACT), and
# nothing else in Pl/ reads the tables behind them to decide a word's kind
# (guard: Pl/t/bareword-one-answerer-01.t).
#
# THE ANSWERS, a closed set:
#   call       the sub or builtin of that name is called
#   string     the word is its own text
#   class      it names a package
#   handle     it names a filehandle
#   label      it names a loop
#   not-known  nothing the compiler can see decides.  An ABSENCE of knowledge,
#              never evidence: an import past the export scan, a sub a glob
#              installs, a file `require'd later.  The caller asks the IMAGE
#              where the slot allows it (p-bareword-value, p-class-invocant,
#              %p-fh-arg's :expr-slot arm) or keeps the call, which fails
#              loudly -- never a silent guess.
#
# A SITE is a hash, every key optional:
#   env      the Pl::Environment (absent: an analysis of bare tokens)
#   at       where the word stands (Pl::PExpr::TokenUtils::decl_site)
#   tok      the word's source token
#   terms    names a whole-document token scan found to be terms (the repair
#            passes, which run before any statement has a position)
#   in_eval  true in a string eval's unit: the enclosing program's subs are in
#            no table here, only in the image
use v5.20;
use strict;
use warnings;
use Pl::PExpr::Config ();

our %ANSWER = map { $_ => 1 } qw(call string class handle label not-known);

# THE SLOTS.  Each row is asked in order: [question, answer]; the first
# question that says yes decides, and a slot nothing decides answers
# `not-known'.  Capitals (`caps', `capital') are a GUESS and stand behind every
# question about knowledge (checked at load).
our %SLOT = (
  # an operand, an operator's side, a list element, a whole statement
  value     => [ [builtin => 'call'], [sub => 'call'], [below => 'string'], [run_glob => 'string'] ],
  # left of `=>', the lone word of a hash subscript: an IDENTIFIER is quoted, a
  # qualified name is a word like any other
  quoted    => [ [plain => 'string'], [builtin => 'call'], [sub => 'call'], [any => 'string'] ],
  # a word ALONE: a whole statement, the whole of an array subscript.  A keyword
  # the arity table lacks (`study') is the language's too
  alone     => [ [keyword => 'call'], [builtin => 'call'], [sub => 'call'], [below => 'string'], [run_glob => 'string'] ],
  # the operand of goto / last / next / redo / dump
  label     => [ [any => 'label'] ],
  # the word after print / printf / say, before a term: "If not a declared
  # subroutine, it's an indirect object" (toke.c)
  print     => [ [weak_handle => 'handle'], [builtin => 'call'], [sub => 'call'], [handle => 'handle'], [below => 'handle'], [caps => 'handle'] ],
  # ... and with nothing behind it (`print WORD;', `print(WORD)'): the handle too,
  # but a word nothing here knows may be a constant an import installed out of
  # the compiler's sight, so the image is asked (p-print-word, #5701)
  print_lone => [ [weak_handle => 'handle'], [keyword => 'call'], [builtin => 'call'], [sub => 'call'], [handle => 'handle'],
                  [below => 'handle'], [run_glob => 'handle'] ],
  # the handle operand of a builtin
  star      => [ [parens => 'call'], [weak_handle => 'handle'], [builtin => 'call'], [sub => 'call'], [handle => 'handle'], [below => 'handle'], [caps => 'handle'] ],
  # print's `{WORD}': capitals are no guess there, the image is asked
  block     => [ [weak_handle => 'handle'], [parens => 'call'], [builtin => 'call'], [sub => 'call'], [handle => 'handle'], [below => 'handle'] ],
  # the `*' slot of a user's prototype: a word nothing here knows is asked of
  # the image, where an import may have put a sub
  user_star => [ [parens => 'call'], [builtin => 'call'], [sub => 'call'], [handle => 'string'], [below => 'string'] ],
  # the operand of a filetest, stat, lstat; in an eval string the image holds
  # the subs the unit cannot see
  file      => [ [parens => 'call'], [builtin => 'call'], [sub => 'call'], [unseen => 'not-known'], [handle => 'handle'],
                 [below => 'handle'], [caps => 'handle'] ],
  # the source of a dup open
  dup       => [ [parens => 'call'], [builtin => 'call'], [sub => 'call'], [any => 'handle'] ],
  # the class operand of bless / tie (positive knowledge: no word is asked of
  # the image here, Pl/t/parser2-01.t)
  class     => [ [parens => 'call'], [builtin => 'call'], [sub => 'call'], [any => 'class'] ],
  # left of `->'.  A sub only an import's record names is left to the image
  # (p-class-invocant: is the sub there when the site is loaded?).
  invocant  => [ [builtin => 'call'], [stated => 'call'], [below => 'class'], [imported => 'not-known'], [handle => 'handle'] ],
  # the head of an argument run, where a builtin has rules of its own: is it
  # the program's sub?  (`WORD {', `WORD $x', `WORD Class')
  head      => [ [keyword => 'not-known'], [builtin => 'not-known'], [sub => 'call'],
                 [handle => 'handle'], [caps => 'handle'] ],
  # the word after such a head: does it name a class?  (A handle takes a
  # method as well: `m FH LIST' is FH->m(LIST), S_intuit_method's GvIO test.)
  after     => [ [keyword => 'call'], [builtin => 'call'], [sub => 'call'], [handle => 'handle'], [package => 'class'] ],
  # ... and with a class's capital for one the compiler never saw
  after_new => [ [keyword => 'call'], [builtin => 'call'], [sub => 'call'], [handle => 'handle'], [package => 'class'],
                 [caps => 'not-known'], [capital => 'class'] ],
  # ... and behind an ALL-CAPS head, a handle's likely name: the LAST part of a
  # qualified name must have the capital
  after_caps => [ [keyword => 'call'], [builtin => 'call'], [sub => 'call'], [handle => 'handle'], [package => 'class'],
                  [capital_last => 'class'] ],
  # a keyword only a feature turns on, where nothing says whether it is on: a
  # sub of that name, above or below, is what the program means
  gated     => [ [sub => 'call'], [below => 'call'] ],
  # the word after sort: its text names the comparator
  sort      => [ [keyword => 'call'], [builtin => 'call'], [any => 'string'] ],
  # is the word a whole TERM, so that an operator follows it (`/ % < x *')?
  term      => [ [term => 'call'] ],
  term_caps => [ [term => 'call'], [caps => 'call'] ],
  # a Word a parse left as a leaf: a handle's designator, or its text (the name
  # of the sub, for a call's head)
  leaf      => [ [sub => 'string'], [handle => 'handle'], [any => 'string'] ],
);

# The slots whose question the run-time detector records (Pl::Environment
# _detect_note): the ones where the parse goes on to build a call or a term of
# the word, or takes it for print's handle.  In any other slot the prototype
# table is read silently.
my %NOTED = map { $_ => 1 } qw(value term print print_lone);

# THE QUESTIONS.  ($name, $site) -> true / false.
my %FACT = (
  any      => sub { 1 },
  parens   => \&_parens,
  plain    => sub { $_[0] !~ /::|'/ },
  builtin  => sub { !$_[1]{no_keyword} && _builtin($_[0]) },
  keyword  => sub { !$_[1]{no_keyword} && Pl::PExpr::Config::is_core_keyword($_[0]) },
  sub      => sub { (_declared(@_))[0] eq 'above' },
  below    => sub { (_declared(@_))[0] eq 'below' },
  stated   => sub { (_declared(@_))[0] eq 'above' && !(_declared(@_))[1] },
  imported => sub { (_declared(@_))[1] },
  term     => \&_term,
  handle   => sub { $_[1]{env} && $_[1]{env}->is_filehandle($_[0]) },
  # a word only a feature makes a keyword (`try'), opened as a handle here
  weak_handle => sub { defined Pl::PExpr::Config::keyword_feature($_[0]) && $_[1]{env} && $_[1]{env}->is_filehandle($_[0]) },
  package  => \&_package,
  run_glob => \&_run_glob,
  unseen   => sub { $_[1]{in_eval} },
  caps     => sub { _caps($_[0]) },
  capital  => sub { $_[0] =~ /\A[\p{Lu}\p{Lt}\p{Lo}]/ },
  capital_last => sub { $_[0] =~ /\A(?:.*::)?[\p{Lu}\p{Lt}\p{Lo}][^:]*\z/ },
);
my %GUESS = map { $_ => 1 } qw(caps capital capital_last);

# The tables are checked once, at load: a row naming no question or no answer,
# or a guess asked before knowledge, is a bug of this file.
for my $slot (sort keys %SLOT) {
  my $guessed;
  for my $row (@{ $SLOT{$slot} }) {
    my ($q, $ans) = @$row;
    die "Pl::Bareword: slot '$slot' asks an unknown question '$q'\n"  if !$FACT{$q};
    die "Pl::Bareword: slot '$slot' gives an unknown answer '$ans'\n" if !$ANSWER{$ans};
    die "Pl::Bareword: slot '$slot' asks '$q' behind a guess\n"       if $guessed && !$GUESS{$q};
    $guessed ||= $GUESS{$q};
  }
}

# The site of the token TOK in the environment ENV.  A token a parse MADE for a
# source token carries that one as `_src': the word stands where it stood.
sub site {
  my ($env, $tok, %more) = @_;
  my $src = ref($tok) ? $tok->{_src} // $tok : undef;
  return { env => $env, tok => $src, at => Pl::PExpr::TokenUtils::decl_site($src), %more };
}

sub kind {
  my ($name, $slot, $site) = @_;
  my $rows = $SLOT{$slot // ''}
    or die "PCL: Pl::Bareword: no slot '" . ($slot // 'undef') . "' for the word '$name'\n";
  my $env = $site->{env};
  # The detector's table is written by the asking (see %NOTED).
  my $noting = $env && $env->{detect_calls};
  $env->get_prototype($name) if $noting && $NOTED{$slot};
  local $env->{detect_calls} = undef if $noting;
  for my $row (@$rows) {
    return $row->[1] if $FACT{ $row->[0] }->($name, $site);
  }
  return 'not-known';
}

# Does operand number IDX of the core word NAME stand in a handle's slot?  The
# `*' of its prototype, and the words whose operand may also be a path or a
# number (asked of the running perl, as Config::is_core_keyword does).
my %HANDLE_FIRST = map { $_ => 1 } qw(select chdir truncate);
sub handle_operand {
  my ($name, $idx) = @_;
  $name =~ s/^CORE:://;
  return $idx == 0 ? 1 : 0 if $HANDLE_FIRST{$name};
  my $p = Pl::PExpr::Config::is_core_keyword($name) ? prototype("CORE::$name") : undef;
  return 0 if !defined $p;
  my @slot = grep { $_ ne ';' } $p =~ /\\\[.*?\]|\\?./g;
  return ($slot[$idx] // '') eq '*' ? 1 : 0;
}

# A core word that is callable everywhere: the arity table's functions, the
# control-flow words, either under an explicit CORE::.
sub _builtin {
  my ($name) = @_;
  state $config = Pl::PExpr::Config->new;
  state $arity  = $config->known_no_of_params;
  state $flow   = $config->control_flow_ops;
  return 1 if exists $arity->{$name} || $flow->{$name};
  (my $core = $name) =~ s/^CORE::(?:GLOBAL::)?// or return 0;
  return exists $arity->{$core} ? 1 : 0;
}

# The package and last part a word names from the current package: `::f' is
# main's, `A'f' is A::f, a forced-main name is main's from everywhere.
sub _resolve {
  my ($name, $env) = @_;
  (my $n = $name) =~ s/'/::/g;
  my $cur = ($env && $env->current_package) // 'main';
  return ($cur, $n) if $n !~ /\A(.*)::([^:]+)\z/;
  my ($pkg, $base) = ($1, $2);
  $pkg =~ s/\A:://;
  return ($pkg eq '' ? 'main' : $pkg, $base);
}

# Is a sub of this name declared ABOVE the word, only BELOW it, or not at all
# (''), in the package the word resolves in?  A declaration whose own body the
# word stands in is not made yet (#7624), unless a forward one stands above.
# Two documents have no order: the declaration counts as above.  In a list the
# second value says that only an import's record names it.
sub _declared {
  my ($name, $site) = @_;
  my $env = $site->{env} or return '';
  my ($pkg, $base) = _resolve($name, $env);
  my $below = 0;
  for my $d (@{ $env->get_declared_subs || [] }) {
    next if ($d->{name} // '') ne $base;
    next if defined $d->{package} && $d->{package} ne $pkg;
    my $before = Pl::PExpr::TokenUtils::site_precedes($d, $site->{at});
    $below = 1, next if defined $before && !$before;
    $below = 1, next if $before && $d->{end} && _pos_lt($site->{at}{pos}, $d->{end});
    return 'above';
  }
  return 'below' if $below;
  # No `sub' statement: an import, a constant, a glob assignment BEGIN runs.
  my $per = $env->pkg_prototypes->{$base};
  return '' if $per && !exists $per->{$pkg};         # another package's sub
  my $lookup = "${pkg}::$base";
  $lookup = $name if $name !~ /::|'/;
  my $rec = $env->get_prototype($lookup);
  return '' if ref($rec) eq 'HASH' && $rec->{over_import};
  return '' if ref($rec) eq 'HASH' && $env->is_builtin_seed_record($base, $rec);
  return wantarray ? ('above', ref($rec) eq 'HASH' && $rec->{from_module} ? 1 : 0) : 'above' if defined $rec;
  return defined $env->raw_prototype($lookup) ? 'below' : '';
}

sub _pos_lt {
  my ($p, $q) = @_;
  return $p->[0] < $q->[0] || ($p->[0] == $q->[0] && ($p->[1] // 0) < ($q->[1] // 0));
}

# A word that takes no argument: a FUNC0 keyword (toke.c), a constant, a `()' sub.
sub _term {
  my ($name, $site) = @_;
  return 1 if (Pl::PExpr::Config::keyword_class($name) // q()) eq "FUNC0"
           || ($site->{terms} && $site->{terms}{$name});
  my $env = $site->{env} or return 0;
  my $rec = $env->get_prototype($name);
  return defined $rec && $env->proto_is_zero_arg($rec) ? 1 : 0;
}

# A package perl knows where the word stands: a `package' statement or a loaded
# module's, one a sub was declared in above, a `use' / `require' of the name
# above (perl makes the stash as it READS that line, toke.c yyl_require).
sub _package {
  my ($name, $site) = @_;
  my $env = $site->{env} or return 0;
  return 1 if $env->is_package($name);
  my $at = $site->{at};
  if (exists $env->loaded_packages->{$name}) {
    my $use = $env->loaded_packages->{$name};
    return 1 if !$use || (Pl::PExpr::TokenUtils::site_precedes($use, $at) // 1);
  }
  return 1 if grep { ($_->{package} // '') eq $name
                     && (Pl::PExpr::TokenUtils::site_precedes($_, $at) // 1) }
                   @{ $env->get_declared_subs || [] };
  my $doc = $at && $site->{tok} ? $site->{tok}->top : undef;
  return 0 if !$doc || !$doc->isa('PPI::Document');
  for my $inc (@{ $doc->find('PPI::Statement::Include') || [] }) {
    next if ($inc->module // '') ne $name;
    return Pl::PExpr::TokenUtils::site_precedes(Pl::PExpr::TokenUtils::decl_site($inc), $at) ? 1 : 0;
  }
  return 0;
}

# Is the word written with parentheses, `NAME()'?  That is a call, known or not.
sub _parens {
  my ($name, $site) = @_;
  my $next = $site->{tok} ? $site->{tok}->snext_sibling : undef;
  return $next && $next->isa('PPI::Structure::List') ? 1 : 0;
}

# Does the unit assign the word's glob in a statement that runs at RUN time
# (Pl::Parser::run_time_glob_names)?  The image answers when the word RUNS,
# perl answered when it compiled it: `*rt = \&f; print rt . "!"' is "rt!".
# The set is computed once per document and kept on it.  A qualified word is
# asked of the image whatever the unit assigns.
sub _run_glob {
  my ($name, $site) = @_;
  return 0 if $name =~ /::|'/ || !$site->{tok} || !$site->{env};
  my $top = $site->{tok}->top;
  return 0 if !$top || !$top->isa('PPI::Document');
  # an expression parsed without a program (no Pl::Parser): nothing is assigned
  return 0 if !defined &Pl::Parser::run_time_glob_names;
  # A BEGIN block runs when all of it is compiled, so a glob it assigns is
  # unknown to the words INSIDE it (#7012); a word below the block knows it.
  my $up = $site->{tok}->parent;
  while ($up && $up != $top) {
    if ($up->isa('PPI::Statement::Scheduled') && ($up->type // '') eq 'BEGIN') {
      $up->{_pcl_run_time_globs} //= Pl::Parser::run_time_glob_names($up);
      return 1 if $up->{_pcl_run_time_globs}{$name};
    }
    $up = $up->parent;
  }
  $top->{_pcl_run_time_globs} //= Pl::Parser::run_time_glob_names($top);
  return $top->{_pcl_run_time_globs}{$name} ? 1 : 0;
}

# The ALL-CAPS convention, asked of the NAME and never of its qualifier
# (#491).  UNICODE: under `use utf8' `Ạ' is a capital as `A' is (#820).
sub _caps { return $_[0] =~ /\A(?:.*::)?\p{Lu}[\p{Lu}\p{Nd}_]*\z/ ? 1 : 0 }

1;
