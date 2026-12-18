# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::AskPerl;

use v5.20;
use strict;
use warnings;

use Cwd ();
use File::Basename qw(dirname);
use File::Spec ();
use Digest::MD5 qw(md5_hex);

=head1 NAME

Pl::AskPerl - ask the host perl what a `use` line imports (task #2610, s552a)

=head1 DESCRIPTION

THE OPT-IN SECOND SOURCE OF PARSE FACTS (the owner's ruling on #2610).  perl
parses a statement after the one before it has RUN, so the subs a C<use> line
installs -- and their prototypes -- decide how every later line parses.  PCL
reads a module's source statically (C<Pl::Parser::_extract_module_prototypes>)
and that reading cannot see a constant a module GENERATES through a helper
(Data::Float), nor what a module's OWN C<import> installs (List::Gen).

Under C<PCL_ASK_PERL_ABOUT_IMPORTS> (C<pcl --ask-perl-about-imports>), for each
C<use> line the static reading leaves UNRESOLVED (the predicate is
C<Pl::Parser::use_unresolved_reason>) the transpiler starts a child of C<$^X>
that compiles

    package PCL::AskPerl::Scratch;
    use MODULE [VERSION] [LIST];        # the line exactly as written

with the program's library directories (never PCL's shim directory, #6308)
and reports every CODE slot the line left in the scratch package with its
C<prototype()>.  The answer feeds the prototype table the way a C<sub NAME
(PROTO)> seen in the module would.

B<WITHOUT THE SETTING NOTHING HERE RUNS>: the transpiler executes no user code
(the owner's guarantee).  With it, the child runs the module's top level --
which is what perl itself does at that line.

When perl cannot answer (the module is absent, dies at load, or takes longer
than C<$TIMEOUT> seconds) the static reading stands and ONE line on STDERR
says which line and why -- never a die.

=head2 The answer cache

C<E<lt>cacheE<gt>/ask/E<lt>hash16E<gt>.json> (C<E<lt>cacheE<gt>> is
C<PCLPaths::cache_root()>).  Keyed on the line's text, the library directories,
the module name and the perl binary; an entry records the content hash of
EVERY file the line loaded (the child's C<%INC> difference), and a lookup
whose files no longer hash the same asks again.  A failed ask is never
stored.  C<pcl --clear-cache> removes the directory.

=cut

# The seconds one child may take, a named constant (the brief: 10 s).
# PCL_ASK_PERL_TIMEOUT overrides it -- a test's short bound; it decides only
# WHETHER an answer arrives, never what an answer says.
our $TIMEOUT = 10;

# The environment spelling of the setting: unset or empty = off, `1` = every
# unresolved line, `Module::A,Module::B` = only those modules' lines.
our $ENV_NAME = 'PCL_ASK_PERL_ABOUT_IMPORTS';

# The scratch package the child imports into.
our $SCRATCH = 'PCL::AskPerl::Scratch';

my $PL_DIR = Cwd::abs_path(dirname(__FILE__)) // dirname(__FILE__);

# ---------------------------------------------------------------- the setting

# parse_setting(TEXT) -> (SETTING, undef) or (undef, WHY).  SETTING is undef
# (off), 'all', or a hash of module names.  THE ONE READING: pl2cl reads the
# environment through setting(), pcl validates its flag's value here.
sub parse_setting {
  my ($v) = @_;
  return (undef, undef) if !defined $v || $v eq '';
  return ('all', undef) if $v eq '1';
  my @m = split /,/, $v, -1;
  for my $m (@m) {
    return (undef, "expected 1 or a comma-separated list of module names, not '$v'")
      if $m !~ /\A[A-Za-z_]\w*(?:::\w+)*\z/;
  }
  return ({ map { $_ => 1 } @m }, undef);
}

sub setting {
  my ($s, $why) = parse_setting($ENV{$ENV_NAME});
  die "PCL: $ENV_NAME: $why\n" if defined $why;
  return $s;
}

# Does the setting ask about MODULE's `use` lines?
sub asks_about {
  my ($module) = @_;
  my $s = setting() // return 0;
  return 1 if !ref $s;
  return $s->{$module} ? 1 : 0;
}

# ------------------------------------------------------------------- caches

my $PATHS_LOADED;
sub cache_dir {
  if (!$PATHS_LOADED) {
    local @INC = (@INC, dirname($PL_DIR) . '/tools/lib');
    require PCLPaths;
    $PATHS_LOADED = 1;
  }
  return PCLPaths::cache_root() . '/ask';
}

# clear() -> the count of entries removed (pcl --clear-cache).
sub clear {
  my $dir = cache_dir();
  return 0 if !-d $dir;
  opendir my $dh, $dir or return 0;
  my @f = map { "$dir/$_" } grep { /\.json\z/ } readdir $dh;
  closedir $dh;
  return @f ? unlink(@f) : 0;
}

sub _json {
  require JSON::PP;
  return JSON::PP->new->utf8->canonical;
}

sub _file_md5 {
  my ($path) = @_;
  open my $fh, '<:raw', $path or return undef;
  my $ctx = Digest::MD5->new;
  my $ok = eval { $ctx->addfile($fh); 1 };
  close $fh;
  return $ok ? $ctx->hexdigest : undef;
}

# The perl the child runs: this transpile's own, as an absolute path.
sub _perl {
  my $x = $^X;
  return Cwd::abs_path($x) // $x if $x =~ m{/};
  for my $dir (split /:/, ($ENV{PATH} // '')) {
    next if !length $dir;
    return "$dir/$x" if -x "$dir/$x";
  }
  return $x;
}

sub _key {
  my (%a) = @_;
  my $perl = _perl();
  my @s = stat $perl;
  my $abs = sub { File::Spec->file_name_is_absolute($_[0]) ? $_[0] : File::Spec->rel2abs($_[0]) };
  return md5_hex(join "\0", 'ask-v1', $perl, ($s[9] // 0), ($s[7] // 0), $],
                 $a{module}, $a{line},
                 'inc', (map { $abs->($_) } @{ $a{inc} }),
                 'lib', (map { join "\1", map { $abs->($_) } @$_ } @{ $a{use_lib} }));
}

sub _entry_path { my ($key) = @_; return cache_dir() . '/' . substr($key, 0, 16) . '.json' }

sub _cache_load {
  my ($key) = @_;
  my $path = _entry_path($key);
  open my $fh, '<:raw', $path or return undef;
  local $/;
  my $text = <$fh>;
  close $fh;
  my $rec = eval { _json()->decode($text) } or return undef;
  return undef if ref $rec ne 'HASH' || ($rec->{key} // '') ne $key
                  || ref $rec->{names} ne 'HASH' || ref $rec->{files} ne 'HASH';
  for my $f (sort keys %{ $rec->{files} }) {
    my $h = _file_md5($f);
    return undef if !defined $h || $h ne $rec->{files}{$f};
  }
  return $rec;
}

sub _cache_store {
  my ($key, $rec) = @_;
  my $dir = cache_dir();
  if (!-d $dir) {
    PCLPaths::ensure_cache_root();
    require File::Path;
    eval { File::Path::make_path($dir, { mode => 0700 }) };
    return if !-d $dir;
  }
  my $file = _entry_path($key);
  my $tmp  = "$file.$$." . int(rand 1_000_000);
  my $json = eval { _json()->encode({ %$rec, key => $key }) } // return;
  open my $o, '>:raw', $tmp or return;
  my $ok = print {$o} $json;
  $ok &&= close $o;
  if (!$ok) { unlink $tmp; return }
  rename($tmp, $file) or unlink $tmp;
  return;
}

# ------------------------------------------------------------------ the child

sub _q {
  my ($s) = @_;
  $s =~ s/([\\'])/\\$1/g;
  return "'$s'";
}

# The child's program text (see the POD): @INC set to INC, each `use lib`
# list of USE_LIB in order, the line itself in the scratch package, and a
# BEGIN that writes the answer to ANSWER -- one `S NAME PROTO` line per CODE
# slot of the scratch package (PROTO `-` for none), one `I KEY PATH` line per
# file the line loaded, then `END` (an answer without it is no answer).
sub child_program {
  my (%a) = @_;
  my $p = 'BEGIN { @INC = (' . join(', ', map { _q($_) } @{ $a{inc} }) . ") }\n";
  $p .= 'use lib (' . join(', ', map { _q($_) } @$_) . ");\n" for @{ $a{use_lib} };
  $p .= "BEGIN { %PCL::AskPerl::BEFORE = %INC }\n";
  my $line = $a{line} =~ /;\s*\z/ ? $a{line} : "$a{line};";
  $p .= "package $SCRATCH;\n$line\n";
  $p .= <<"PL";
package main;
BEGIN {
  no strict 'refs';
  my \@out;
  for my \$n (sort keys %{"${SCRATCH}::"}) {
    next if \$n !~ /\\A[A-Za-z_]\\w*\\z/ || !exists &{"${SCRATCH}::\$n"};
    my \$p = prototype \\&{"${SCRATCH}::\$n"};
    push \@out, "S\\t\$n\\t" . (defined \$p ? "(\$p)" : '-');
  }
  for my \$k (sort keys %INC) {
    next if exists \$PCL::AskPerl::BEFORE{\$k};
    my \$v = \$INC{\$k};
    push \@out, "I\\t\$k\\t" . (defined \$v && !ref \$v ? \$v : '');
  }
  open my \$fh, '>', @{[ _q($a{answer}) ]} or die "answer file: \$!";
  print \$fh map { "\$_\\n" } \@out, 'END';
  close \$fh or die "answer file: \$!";
}
PL
  return $p;
}

# run_child(TIMEOUT, child_program's ARGS) -> (ANSWER-TEXT, undef) or (undef,
# WHY).  The child's STDIN is /dev/null, its STDOUT goes nowhere (the transpile's own
# stdout is the emitted code), its STDERR is kept to name a failure; it runs
# in its own process group, killed whole at the timeout.
sub run_child {
  my ($timeout, %a) = @_;
  require File::Temp;
  require POSIX;
  require Time::HiRes;
  # Removed here, not at exit: a pl2cl request child ends in POSIX::_exit.
  my $dir = File::Temp::tempdir('pcl-ask-XXXXXX', TMPDIR => 1);
  my ($answer, $err) = ("$dir/answer", "$dir/stderr");
  my @r = _run_child_in($timeout, $answer, $err, %a);
  unlink $answer, $err;
  rmdir $dir;
  return @r;
}

sub _run_child_in {
  my ($timeout, $answer, $err, %a) = @_;
  my $program = child_program(%a, answer => $answer);
  my %env = %ENV;
  delete @env{qw(PERL5LIB PERLLIB PERL5OPT PERL5DB PERL_UNICODE)};
  my $pid = fork;
  return (undef, "fork failed: $!") if !defined $pid;
  if (!$pid) {
    POSIX::setpgid(0, 0);
    %ENV = %env;
    open STDIN,  '<', '/dev/null';
    open STDOUT, '>', '/dev/null';
    open STDERR, '>', $err;
    { no warnings 'exec'; exec { _perl() } _perl(), '-e', $program; }
    POSIX::_exit(127);
  }
  my $deadline = Time::HiRes::time() + $timeout;
  my $status;
  while (1) {
    my $w = waitpid($pid, POSIX::WNOHANG());
    if ($w == $pid) { $status = $?; last }
    if (Time::HiRes::time() >= $deadline) {
      kill 'KILL', -$pid;
      kill 'KILL', $pid;
      waitpid($pid, 0);
      return (undef, "perl did not answer within $timeout s");
    }
    Time::HiRes::sleep(0.005);
  }
  my $text = '';
  if (open my $fh, '<', $answer) { local $/; $text = <$fh> // ''; close $fh }
  return ($text, undef) if $text =~ /^END\n\z/m;
  my $why = 'perl stopped before it reached the end of the line';
  my $l = _death_line($err);
  $why = "perl died: $l" if defined $l;
  $why .= sprintf(' (exit status %d)', $status >> 8) if $status && $why !~ /^perl died/;
  return (undef, $why);
}

# The line of the child's STDERR file that says why the `use` failed: the
# line before perl's "Compilation failed in require" / "BEGIN failed" (a
# warning printed earlier is not the reason), else the last line; without
# the list of @INC directories, and at most 200 characters.
sub _death_line {
  my ($err) = @_;
  open my $fh, '<', $err or return undef;
  my @l = grep { /\S/ } <$fh>;
  close $fh;
  chomp @l;
  return undef if !@l;
  my ($i) = grep { $l[$_] =~ /\A(?:Compilation failed in require|BEGIN failed--compilation aborted)/ } 0 .. $#l;
  my $l = (defined $i && $i > 0) ? $l[$i - 1] : $l[-1];
  $l =~ s/\s+\(\@INC (?:contains|entries checked):.*//;
  # the child program's own location says nothing to the user (its line is ours)
  $l =~ s/ at -e line \d+\.\z//;
  $l = substr($l, 0, 200) . '...' if length $l > 200;
  return $l;
}

sub _parse_answer {
  my ($text) = @_;
  my (%names, %files);
  for my $l (split /\n/, $text) {
    if ($l =~ /\AS\t(\w+)\t(?:\((.*)\)|-)\z/s) {
      $names{$1} = $2;
    } elsif ($l =~ /\AI\t[^\t]*\t(.+)\z/) {
      my $f = File::Spec->rel2abs($1);
      my $h = _file_md5($f);
      $files{$f} = $h if defined $h;
    }
  }
  return { names => \%names, files => \%files };
}

# --------------------------------------------------------------------- ask

# ask(line => TEXT, module => NAME, inc => [DIRS], use_lib => [[DIRS]...])
#   -> ({ names => { NAME => PROTO-or-undef }, files => {...}, cached => 0|1,
#         seconds => S }, undef)
#   or (undef, WHY)
sub ask {
  my (%a) = @_;
  my $key = _key(%a);
  my $t0  = _now();
  if (my $hit = _cache_load($key)) {
    return ({ %$hit, cached => 1, seconds => _now() - $t0 }, undef);
  }
  my $timeout = $ENV{PCL_ASK_PERL_TIMEOUT} // $TIMEOUT;
  my ($text, $why) = run_child($timeout, %a);
  return (undef, $why) if !defined $text;
  my $rec = _parse_answer($text);
  _cache_store($key, $rec);
  return ({ %$rec, cached => 0, seconds => _now() - $t0 }, undef);
}

sub _now { require Time::HiRes; return Time::HiRes::time() }

# PCL_ASK_PERL_LOG=FILE appends one line per asked `use` line -- the
# measurement side channel (the counts of docs/static-parse-limits-review-s512.md
# "Asking perl"): OUTCOME FILE LINE MODULE SECONDS NAMES DISAGREEING WHY,
# and for a line perl and the static reading disagree on, each such name with
# both prototypes, `NAME:(STATIC)>(PERL)` (`(-)` = no prototype).
sub log_line {
  my (@f) = @_;
  my $path = $ENV{PCL_ASK_PERL_LOG} or return;
  open my $o, '>>', $path or return;
  print {$o} join("\t", map { my $x = $_ // ''; $x =~ s/[\t\n]/ /g; $x } @f), "\n";
  close $o;
}

1;
