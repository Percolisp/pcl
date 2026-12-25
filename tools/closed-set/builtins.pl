#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# builtins.pl -- closed set A of batch s543ad (task #5740): EVERY named
# operator of perlfunc, in the shapes that decide how a word and its operands
# PARSE, perl against PCL, one program per cell.
#
#   builtins.pl extract            write tools/closed-set/opcodes-5.40.3.tsv from
#                                  perl's build tree (toke.c, regen/opcodes,
#                                  regen/keywords.pl)
#   builtins.pl static [OUT]       the static diff: perl's table (kind, arity,
#                                  the $_ default) against PCL's
#                                  (Pl/PExpr/Config.pm); default OUT
#                                  results/builtins-static.tsv
#   builtins.pl gen DIR            write the cells into DIR
#   builtins.pl run DIR [--jobs N] [--out F] [--only ID,...]
#                                  run them (perl -c, perl, PCL; each through the
#                                  probe fence); default F results/builtins-run.tsv
#   builtins.pl report RUN CAUSES OUT
#                                  apply the cause rules, write the final TSV
#   builtins.pl returns-check      perl's own answers against builtins-returns.tsv (what each operator
#                                  answers on failure / on nothing, read from the pp_ functions; s555e)
#
# THE SET is read at run time, never pasted: the names are Pod::Functions'
# %Type (perlfunc), the arity is prototype("CORE::NAME"), the parse class is
# the macro toke.c's yyl_word_or_keyword returns for the keyword (UNI / UNIDOR
# / UNIBRACK = named unary, LOP = list operator, FUN0 = no operand, ...), the
# $_ default is regen/opcodes' `u` flag, the override rule is the keyword's
# strength in regen/keywords.pl (`-` = weak: an IMPORTED sub overrides it,
# toke.c yyl_secondclass_keyword).  The build-tree facts come from the tree
# when it is there and from the checked-in extract when it is not.
#
# What IS written down here is the FIXTURE table: one small argument per name
# (and the handle / setup it needs).  A name of the set without a fixture is
# reported NO-FIXTURE by `static` (it is not silently left out), and the
# EXCLUSION list (names that are not run: processes, sockets, IPC, the
# get*ent families, ...) is printed by `static` too.  Every argument is a
# small literal: a generated program must be BOUNDED under real perl (no
# index, count or size from an unbounded builtin -- the s543 OOM stop).
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin";
use lib "$FindBin::Bin/../lib";
use ClosedSet;
use Pod::Functions ();

my $HERE    = $FindBin::Bin;
my $EXTRACT = "$HERE/opcodes-5.40.3.tsv";

# ------------------------------------------------------------ perl's tables

# toke.c: the macro each keyword's case returns, within yyl_word_or_keyword.
sub _toke_kinds {
  my ($tree) = @_;
  open my $fh, '<', "$tree/toke.c" or die "toke.c: $!";
  my ($in, @keys, %kind, $block);
  my $flush = sub {
    return if !@keys;
    my ($m, $a1, $a2) = ('?', '', '');
    if ($block =~ /\b(UNIDOR|UNIBRACK|UNIPROTO|UNI|OLDLOP|LOP|FUN0OP|FUN0|FUN1|FTST|LOOPX|PREBLOCK|OPERATOR|TERM|TOKEN|NCRop|NCEop|ChEop|ChRop|Eop|Rop|PREREF)\s*\(/) {
      $m = $1;
      # the macro's arguments: balanced parentheses, split at the top-level comma
      my ($depth, $cur, @args) = (1, '');
      for my $ch (split //, substr($block, $+[0])) {
        $depth++ if $ch eq '(';
        $depth-- if $ch eq ')';
        last if $depth == 0;
        if ($ch eq ',' && $depth == 1) { push @args, $cur; $cur = ''; next }
        $cur .= $ch;
      }
      push @args, $cur;
      ($a1, $a2) = ($args[0] // '', $args[1] // '');
      $a2 =~ s/\s+//g;
      # `LOP( orig_keyword==KEY_glob ? -OP_GLOB : OP_GLOB, XTERM )`: the op is the OP_ name
      $a1 = $1 if $a1 =~ /.*\b(OP_\w+)/s;
    }
    if ($block =~ /^\s*return\s+(yyl_\w+)/m && ($m eq '?' || $-[0] < index($block, $m))) {
      ($m, $a1, $a2) = ($1, '', '');
    }
    $m = 'goto:' . $1 if $m eq '?' && $block =~ /goto\s+(\w+)/;
    my $cc = $block =~ /checkcomma\s*\(/ ? 1 : 0;
    $a1 =~ s/\s+//g;
    for my $k (@keys) { $kind{$k} //= [$m, $a1, $a2, $cc] }
    @keys = ();
  };
  while (my $l = <$fh>) {
    $in = 1, next if $l =~ /^yyl_word_or_keyword\(/;
    next if !$in;
    last if $l =~ /^static\s/;
    if ($l =~ /^\s*case KEY_(\w+):/) {
      $flush->() if defined $block && length $block;
      push @keys, $1;
      $block = '';
      next;
    }
    $block .= $l if @keys;
  }
  $flush->();
  return \%kind;
}

# regen/opcodes: name -> [flags, operands]
sub _opcodes {
  my ($tree) = @_;
  open my $fh, '<', "$tree/regen/opcodes" or die "regen/opcodes: $!";
  my %op;
  while (<$fh>) {
    chomp;
    next if /^#/ || !/\S/;
    my @f = split /\t+/;
    next if @f < 4;
    $op{$f[0]} = [$f[3], $f[4] // ''];
  }
  return \%op;
}

# regen/keywords.pl: keyword -> '+' (strong) / '-' (weak)
sub _strength {
  my ($tree) = @_;
  open my $fh, '<', "$tree/regen/keywords.pl" or die "keywords.pl: $!";
  my (%s, $data);
  while (<$fh>) {
    $data = 1, next if /^__END__/;
    next if !$data;
    $s{$2} = $1 if /^([-+ ])(\w+)/;
  }
  return \%s;
}

# The table: keyword -> { toke, top, targ, checkcomma, strength, opflags, operands }
sub perl_table {
  my $tree = ClosedSet::build_tree();
  my %t;
  if ($tree) {
    my ($k, $o, $s) = (_toke_kinds($tree), _opcodes($tree), _strength($tree));
    for my $name (sort keys %$s) {
      my $kd = $k->{$name} // ['-', '', '', 0];
      my $opn = $kd->[1];
      $opn =~ s/^-//;
      $opn = lc($opn =~ s/^OP_//r);
      my $oe = $o->{$opn} // ['', ''];
      $t{$name} = { toke => $kd->[0], top => $opn, targ => $kd->[2], checkcomma => $kd->[3],
                    strength => $s->{$name}, opflags => $oe->[0], operands => $oe->[1],
                    source => 'tree' };
    }
    return \%t;
  }
  open my $fh, '<', $EXTRACT or die "no perl build tree and no $EXTRACT\n";
  while (<$fh>) {
    chomp;
    next if /^#/;
    my ($name, $toke, $top, $targ, $cc, $st, $fl, $ops) = split /\t/, $_, -1;
    $t{$name} = { toke => $toke, top => $top, targ => $targ, checkcomma => $cc, strength => $st,
                  opflags => $fl, operands => $ops, source => 'extract' };
  }
  return \%t;
}

sub cmd_extract {
  my $tree = ClosedSet::build_tree() or die "no perl build tree found (PCL_PERL_SUITE_T)\n";
  my $t = perl_table();
  open my $fh, '>', $EXTRACT or die "$EXTRACT: $!";
  print $fh "# extract of perl $^V's keyword table (builtins.pl extract): toke.c yyl_word_or_keyword's macro per KEY_ case, regen/opcodes' flags + operands of that op, regen/keywords.pl's strength\n";
  print $fh "# keyword\ttoke\top\ttoke-arg\tcheckcomma\tstrength\top-flags\top-operands\n";
  for my $n (sort keys %$t) {
    my $r = $t->{$n};
    print $fh join("\t", $n, @{$r}{qw(toke top targ checkcomma strength opflags operands)}), "\n";
  }
  close $fh;
  print "wrote $EXTRACT (", scalar(keys %$t), " keywords)\n";
}

# perl's parse class of a keyword, from the toke macro.
sub perl_kind {
  my ($r) = @_;
  return 'nokeyword' if !$r;
  my $m = $r->{toke};
  return 'unary'   if $m =~ /^(UNI|UNIDOR|UNIBRACK|UNIPROTO|FTST)$/;
  return 'list'    if $m =~ /^(LOP|OLDLOP)$/;
  return 'nullary' if $m =~ /^(FUN0|FUN0OP)$/;
  return 'func1'   if $m eq 'FUN1';
  return 'loopx'   if $m eq 'LOOPX';
  return 'syntax';
}

# min / max operand count and the $_ default, from the prototype.
sub proto_arity {
  my ($p) = @_;
  return (undef, undef, 0) if !defined $p;
  my ($min, $max, $opt, $defsv) = (0, 0, 0, 0);
  my $s = $p;
  while (length $s) {
    if ($s =~ s/^;//) { $opt = 1; next }
    if ($s =~ s/^\\\[[^\]]*\]// || $s =~ s/^\\.//) { $max++; $min++ if !$opt; next }
    if ($s =~ s/^[\@%]//) { $max = 'inf'; next }
    if ($s =~ s/^_//) { $defsv = 1; $max++ if $max ne 'inf'; $opt = 1; next }
    $s =~ s/^.//;
    $max++ if $max ne 'inf';
    $min++ if !$opt;
  }
  return ($min, $max, $defsv);
}

# ------------------------------------------------------------- the fixtures
# a    the operand text (one operand, or the minimal list); %H% %O% %D% = the
#      read handle / write handle / dir handle slot
# bin  the probe at the additive / multiplicative level for shape s06a / s07
# d    the value $_ holds (shape s01 / s08b reads the default)
# opt  the operand may be left out (when the prototype cannot say)
# pre  setup lines; show = code that maps @r before it is printed (a value
#      that differs run to run: a time, a pid, an inode)
# v    extra cells: { shape => EXPR }
# feat a feature the keyword needs
my $STATSHOW = '@r = (scalar(@r), (map { defined $_ ? $_ : "U" } @r[2,7]));';
my %FIX = (
  '__FILE__'    => { a => '', null => 1, show => '@r = map { defined $_ ? s{.*/}{}r : $_ } @r;' },
  '__LINE__'    => { a => '', null => 1 },
  '__PACKAGE__' => { a => '', null => 1 },
  abs       => { a => '-3', bin => '+ 1', d => '-3' },
  atan2     => { a => '1, 1', bin => '+ 1' },
  binmode   => { a => '%H%', h => 'r' },
  bless     => { a => '{}', bin => '. "Z"' },
  caller    => { a => '0', bin => '+ 1' },
  chdir     => { a => '"d1"', bin => '. ""' },
  chmod     => { a => '0644, "in.txt"' },
  chomp     => { a => '$s', d => '"Ab1\n"', bin => '. "Z"' },
  chop      => { a => '$s', d => '"Ab1\n"', bin => '. "Z"' },
  chown     => { a => '-1, -1, "in.txt"' },
  chr       => { a => '65', bin => '+ 1', d => '66' },
  close     => { a => '%H%', h => 'r', opt => 1 },
  closedir  => { a => '%D%', h => 'd' },
  cos       => { a => '0', bin => '+ 1', d => '0' },
  crypt     => { a => '"ab", "cd"' },
  defined   => { a => '$u', bin => '. "Z"', d => '"x"', opt => 1 },
  delete    => { a => '$h{k}', bin => '. "Z"' },
  die       => { a => '"dx\n"' },
  each      => { a => '%h' },
  eof       => { a => '%H%', h => 'r', opt => 1 },
  eval      => { a => '"1+1"', bin => '. "+1"', d => '"2*3"', opt => 1 },
  evalbytes => { a => '"1+1"', bin => '. "+1"', d => '"2*3"', feat => 'evalbytes' },
  exists    => { a => '$h{k}', bin => '. "Z"' },
  exp       => { a => '0', bin => '+ 1', d => '0' },
  fc        => { a => '"AB"', bin => '. "Z"', d => '"CD"', feat => 'fc' },
  fileno    => { a => '%H%', h => 'r', bin => '+ 1' },
  getc      => { a => '%H%', h => 'r', opt => 1 },
  getgrgid  => { a => '0' },
  getgrnam  => { a => '"root"' },
  getlogin  => { a => '', null => 1, show => '@r = map { defined $_ ? "L" : "U" } @r;' },
  getpgrp   => { a => '0', show => '@r = map { defined $_ && /^\d+$/ && $_ > 9 ? "PID" : $_ } @r;' },
  getppid   => { a => '', null => 1, show => '@r = map { defined $_ && /^\d+$/ && $_ > 9 ? "PID" : $_ } @r;' },
  getpriority => { a => '0, 0' },
  getprotobyname   => { a => '"tcp"' },
  getprotobynumber => { a => '6' },
  getpwnam  => { a => '"root"', show => '@r = map { defined $_ ? $_ : "U" } @r[0..3];' },
  getpwuid  => { a => '0', show => '@r = map { defined $_ ? $_ : "U" } @r[0..3];' },
  getservbyname => { a => '"http", "tcp"' },
  getservbyport => { a => '80, "tcp"' },
  glob      => { a => '"*.txt"', d => '"*.txt"', bin => '. "x"' },
  gmtime    => { a => '0', bin => '+ 86400' },
  grep      => { a => '$_, 0, 1', v => { s13a => 'grep { $_ } 0, 1, 2', s13b => 'grep /1/, 0, 1, 2' } },
  hex       => { a => '"1f"', bin => '+ 1', d => '"ff"' },
  index     => { a => '"abc", "c"', bin => '. "x"' },
  int       => { a => '3.7', bin => '* 2', d => '4.5' },
  join      => { a => '":", 1, 2' },
  keys      => { a => '%h' },
  lc        => { a => '"AB"', bin => '. "Z"', d => '"CD"' },
  lcfirst   => { a => '"AB"', bin => 'x 2', d => '"CD"' },
  length    => { a => '"ab"', bin => '. "cd"', d => '"xyz"' },
  link      => { a => '"in.txt", "ln2"' },
  localtime => { a => '0', bin => '+ 86400' },
  lock      => { a => '$s' },
  log       => { a => '1', bin => '+ 1', d => '1' },
  lstat     => { a => '"in.txt"', d => '"in.txt"', show => $STATSHOW },
  map       => { a => '$_ * 2, 1, 2', v => { s13a => 'map { $_ * 2 } 1, 2', s13b => 'map { ($_ => 1) } 1, 2', s13c => 'map +($_ => 1), 1, 2' } },
  mkdir     => { a => '"d3"', d => '"d4"' },
  oct       => { a => '"17"', bin => '+ 1', d => '"0x1f"' },
  open      => { a => 'NF, "<", "in.txt"' },
  opendir   => { a => 'NDH, "d1"' },
  ord       => { a => '"a"', bin => '. "Z"', d => '"b"' },
  pack      => { a => '"A2", "x"' },
  pipe      => { a => 'PR, PW' },
  pop       => { a => '@a', opt => 1 },
  pos       => { a => '$s', pre => '$s =~ /b/g;', d => '"xyz"' },
  print     => { a => '"px\n"', ih => 1 },
  printf    => { a => '"%s\n", "px"', ih => 1 },
  prototype => { a => '"CORE::length"', bin => '. ""', d => '"CORE::push"' },
  push      => { a => '@a, 1' },
  quotemeta => { a => '"a.b"', bin => '. "."', d => '"c.d"' },
  rand      => { a => '1', bin => '+ 9', opt => 1 },
  read      => { a => '%H%, $buf, 2', h => 'r' },
  readdir   => { a => '%D%', h => 'd', show => '@r = sort map { defined $_ ? $_ : "U" } @r;' },
  readline  => { a => '%H%', h => 'r' },
  readlink  => { a => '"lnk"', pre => 'symlink "tgt", "lnk";', d => '"lnk"', bin => '. "x"' },
  readpipe  => { a => '"echo rp"', bin => '. " x"', d => '"echo dp"' },
  ref       => { a => '[]', bin => '. "Z"', d => '[]' },
  rename    => { a => '"in.txt", "r2"' },
  reset     => { a => '"x"' },
  reverse   => { a => '"ab", "c"', d => '"xyz"' },
  rewinddir => { a => '%D%', h => 'd' },
  rindex    => { a => '"abc", "b"', bin => '. "x"' },
  rmdir     => { a => '"d2"', pre => 'mkdir "d2"; mkdir "d5";', d => '"d5"' },
  say       => { a => '"sx"', ih => 1, feat => 'say' },
  scalar    => { a => '@a', bin => '. "Z"' },
  seek      => { a => '%H%, 0, 0', h => 'r' },
  seekdir   => { a => '%D%, 0', h => 'd' },
  select    => { a => 'STDOUT', v => { s13a => 'select(undef, undef, undef, 0)', s13b => 'select($so)' } },
  shift     => { a => '@a', opt => 1 },
  sin       => { a => '0', bin => '+ 1', d => '0' },
  sort      => { a => '3, 1, 2', pre => 'sub byn { $a <=> $b } my $cmp = sub { $b <=> $a };',
                 v => { s13a => 'sort { $b <=> $a } 3, 1, 2', s13b => 'sort byn 3, 1, 2', s13c => 'sort $cmp 3, 1, 2', s13d => 'sort(byn 3, 1, 2)' } },
  splice    => { a => '@a, 1' },
  split     => { a => '/1/, "a1b"', d => '" a b "', opt => 1 },
  sprintf   => { a => '"%s", "x"' },
  sqrt      => { a => '16', bin => '+ 9', d => '9' },
  srand     => { a => '5', bin => '+ 1', show => '@r = map { defined $_ && /^\d+$/ && $_ > 999 ? "SEED" : $_ } @r;' },
  stat      => { a => '"in.txt"', d => '"in.txt"', show => $STATSHOW },
  study     => { a => '$s', d => '"xyz"' },
  substr    => { a => '"abc", 1' },
  symlink   => { a => '"in.txt", "sl2"' },
  sysopen   => { a => 'NSF, "in.txt", 0' },
  sysread   => { a => '%H%, $buf, 2', h => 'r' },
  sysseek   => { a => '%H%, 0, 0', h => 'r' },
  syswrite  => { a => '%O%, "sw"', h => 'w' },
  tell      => { a => '%H%', h => 'r', opt => 1 },
  telldir   => { a => '%D%', h => 'd', show => '@r = map { defined $_ ? "D" : "U" } @r;' },
  tie       => { a => 'my $tv, "TS"' },
  tied      => { a => '$ts', show => '@r = map { ref($_) || $_ } @r;' },
  time      => { a => '', null => 1, noidx => 1, show => '@r = map { defined $_ && /^\d+$/ && $_ > 1e9 ? $_ - $T0 : $_ } @r;' },
  times     => { a => '', null => 1, noidx => 1, show => '@r = (scalar @r);' },
  truncate  => { a => '"in.txt", 1' },
  uc        => { a => '"ab"', bin => '. "z"', d => '"cd"' },
  ucfirst   => { a => '"ab"', bin => 'x 2', d => '"cd"' },
  umask     => { a => '022' },
  undef     => { a => '$s' },
  unlink    => { a => '"in.txt"', d => '"o9.txt"' },
  unpack    => { a => '"A1", "xy"', d => '"z"' },
  unshift   => { a => '@a, 1' },
  untie     => { a => '$ts' },
  utime     => { a => 'undef, undef, "in.txt"' },
  values    => { a => '%h' },
  vec       => { a => '"abc", 0, 8' },
  wantarray => { a => '', null => 1 },
  warn      => { a => '"wx\n"' },
  '-X'      => { alias => [qw(-e -s -f -d -z -r)], a => '"in.txt"', bin => '. ""', d => '"in.txt"' },
);

# Not run (the static diff still covers them), each with its reason.
my %EXCLUDE = (
  (map { $_ => 'process: ends / replaces / signals / waits for the process' } qw(exit fork exec system kill wait waitpid dump)),
  (map { $_ => 'time: sleeps or arms a signal' } qw(sleep alarm)),
  (map { $_ => 'system state: needs root / a raw syscall / a lock' } qw(chroot syscall flock fcntl ioctl setpgrp setpriority)),
  (map { $_ => 'sockets' } qw(accept bind connect listen recv send setsockopt getsockopt shutdown socket socketpair getpeername getsockname)),
  (map { $_ => 'SysV IPC' } qw(msgctl msgget msgrcv msgsnd semctl semget semop shmctl shmget shmread shmwrite)),
  (map { $_ => 'the get*ent / set*ent / end*ent families' } grep { /^(get|set|end)\w*ent$/ } keys %Pod::Functions::Type),
  (map { $_ => 'network name service' } qw(gethostbyname gethostbyaddr getnetbyname getnetbyaddr)),
  (map { $_ => 'DBM files' } qw(dbmopen dbmclose)),
  (map { $_ => 'format / write: not supported (docs/not-supported.md, format)' } qw(format write formline)),
);

# Words of perlfunc that are syntax, not operators with operands (statement
# keywords, declarators, quote-likes, control flow): their parse is a grammar
# rule of its own, not a row of this matrix.
sub is_syntax {
  my ($name, $pk) = @_;
  return 1 if $name =~ m{/};                     # q/STRING/ m// s/// tr/// y///
  return 1 if $pk eq 'syntax' || $pk eq 'loopx' || $pk eq 'nokeyword';
  return 0;
}

# ------------------------------------------------------------------ static

sub pcl_tables {
  my $root = ClosedSet::pcl_root();
  unshift @INC, $root;
  require Pl::PExpr::Config;
  require Pl::Environment;
  my $c = Pl::PExpr::Config->new;
  # PCL's named unaries: Config's class table since s543ag (item 1b) -- the
  # names whose keyword class is UNIOP; a tree before it has the hand table.
  no warnings 'once';
  my $nu = defined &Pl::PExpr::Config::keyword_class
    ? { map { $_ => 1 } grep { (Pl::PExpr::Config::keyword_class($_) // '') eq 'UNIOP' }
                        keys %Pl::PExpr::Config::KEYWORD_TOKE }
    : $c->named_unary;
  return ($c->known_no_of_params, $nu, Pl::Environment::_builtin_prototypes());
}

sub _spec_str {
  my ($s) = @_;
  return '-' if !defined $s;
  return ref $s ? '[' . join(',', @$s) . ']' : "$s";
}

# PCL's reading of a known_no_of_params spec: (kind, min, max, defsv)
sub pcl_kind {
  my ($name, $spec, $nu, $bp) = @_;
  # Since s543ag the parse class is Config's class table (the operand extent
  # is _operand_extent's rule per class); the spec below is then ARITY only.
  my $cls = defined &Pl::PExpr::Config::keyword_class
    ? Pl::PExpr::Config::keyword_class($name) : undef;
  if (defined $cls) {
    my $k = { UNIOP => 'unary', FUNC1 => 'unary', LSTOP => 'list', FUNC0 => 'nullary' }->{$cls}
      // die "builtins.pl: no kind for the class '$cls' of '$name'\n";
    my (undef, @arity) = pcl_kind_by_spec($name, $spec, {}, $bp);
    return ($k, @arity);
  }
  return pcl_kind_by_spec($name, $spec, $nu, $bp);
}

# The reading of a known_no_of_params spec alone (the parse class before
# s543ag; the arity since).
sub pcl_kind_by_spec {
  my ($name, $spec, $nu, $bp) = @_;
  return ('unary', undef, undef, 0) if $nu->{$name} && !defined $spec;
  return ('none', undef, undef, 0) if !defined $spec;
  my @v = ref $spec ? @$spec : ($spec);
  my @pos = grep { $_ >= 0 } @v;
  my $list = grep { $_ == -1 || $_ <= -11 } @v;
  my $defsv = (grep { $_ == -2 } @v) ? 1 : 0;
  my $defav = (grep { $_ == -3 } @v) ? 1 : 0;   # @_ / @ARGV, not $_
  my ($min, $max) = (@pos ? (sort { $a <=> $b } @pos)[0] : 0, @pos ? (sort { $b <=> $a } @pos)[0] : 0);
  $min = 0 if $defsv || $defav;
  if ($list) {
    my ($lead) = grep { $_ <= -11 } @v;
    $min = defined $lead ? -$lead - 10 : 0 if !@pos;
    return ('list', $min, 'inf', $defsv);
  }
  return ('nullary', 0, 0, 0) if $max == 0 && !$defsv && !$defav;
  return ($nu->{$name} ? "unary" : ($max <= 1 ? "single" : "list"), $min, $max, $defsv);
}

# The keyword CLASS (docs/parser-review-s525.md Option 1b), three readings:
#   perl-class   toke.c's macro: UNI (UNI UNIDOR UNIBRACK FTST) / LOP (LOP OLDLOP) /
#                FUN0 (FUN0 FUN0OP) / FUN1 (`not`) / SYNTAX (everything else)
#   proto-class  Option 1b's derivation from prototype("CORE::NAME"): undef = SYNTAX (the
#                hand table), () = FUN0, a slurpy @ / % = LOP, one slot = UNI, more = LOP
#   pcl-class    PCL's table: named_unary = UNI, a known_no_of_params entry of at most one
#                operand that is NOT a named unary = SINGLE (the strictly-single operand
#                site: one term, no extension), a list / several operands = LOP, 0 = FUN0,
#                no entry = NONE
sub class_cols {
  my ($r, $pk, $p, $nokw, $qk, $count) = @_;
  my $m = $r ? $r->{toke} : '';
  my $pc = $m =~ /^(UNI|UNIDOR|UNIBRACK|UNIPROTO|FTST)$/ ? 'UNI'
         : $m =~ /^(LOP|OLDLOP)$/ ? 'LOP' : $m =~ /^(FUN0|FUN0OP)$/ ? 'FUN0'
         : $m eq 'FUN1' ? 'FUN1' : 'SYNTAX';
  my $xc;
  if ($nokw || !defined $p) { $xc = 'SYNTAX' }
  elsif ($p eq '') { $xc = 'FUN0' }
  elsif ($p =~ /[\@%]/ && $p !~ /\\[\@%]|\\\[[^\]]*\]/ || $p =~ /[^\\][\@%]$|^[\@%]/) { $xc = 'LOP' }
  else {
    (my $q = $p) =~ s/\\\[[^\]]*\]/R/g;
    $q =~ s/\\.|[^;]/R/g;
    $q =~ s/;//g;
    $xc = length($q) <= 1 ? 'UNI' : 'LOP';
  }
  my $qc = { unary => 'UNI', single => 'SINGLE', list => 'LOP', nullary => 'FUN0', none => 'NONE' }->{$qk} // $qk;
  my $agree = $pc eq 'SYNTAX' ? '-' : ($pc eq $qc || ($pc eq 'FUN1' && $qc eq 'UNI')) ? 'yes' : "no:$pc/$qc";
  my $pagree = $pc eq 'SYNTAX' && $xc eq 'SYNTAX' ? '-' : $pc eq $xc ? 'yes' : "no:$pc/$xc";
  $count->{"class-disagree"}++ if $agree =~ /^no/;
  $count->{"proto-class-disagree"}++ if $pagree =~ /^no/;
  return ($pc, $xc, $qc, $agree, $pagree);
}

sub cmd_static {
  my ($out) = @_;
  $out //= "$HERE/results/builtins-static.tsv";
  my $t = perl_table();
  my ($known, $nu, $bp) = pcl_tables();
  my ($head, $code, $gen) = ClosedSet::tree_ids();
  open my $fh, '>', $out or die "$out: $!";
  print $fh "# closed-set A static diff: tree $head, code $code, generation $gen, perl $^V, ", scalar(localtime), "\n";
  print $fh "# perl's side: Pod::Functions %Type (the set), prototype(\"CORE::NAME\"), toke.c's macro (source: ",
            (values %$t)[0]{source}, "), regen/opcodes' u flag; PCL's side: Pl/PExpr/Config.pm known_no_of_params + named_unary\n";
  print $fh join("\t", qw(name perl-kind toke proto perl-min perl-max perl-defsv strength pcl-spec pcl-named-unary pcl-kind pcl-min pcl-max pcl-defsv run diff perl-class proto-class pcl-class class-agree proto-agree)), "\n";
  my %count;
  for my $name (sort keys %Pod::Functions::Type) {
    my $r = $t->{$name};
    my $pk = perl_kind($r);
    my $p = eval { prototype("CORE::$name") };
    my $pstr = $@ ? 'NOKW' : defined $p ? "($p)" : 'undef';
    my $nokw = $@ ? 1 : 0;
    my ($min, $max, $defsv) = proto_arity($@ ? undef : $p);
    $defsv = 1 if $r && $r->{opflags} =~ /u/;
    my $spec = $known->{$name};
    my ($qk, $qmin, $qmax, $qdef) = pcl_kind($name, $spec, $nu, $bp);
    my $run = $EXCLUDE{$name} ? 'EXCLUDED' : is_syntax($name, $pk) ? 'SYNTAX'
            : $FIX{$name} ? 'RUN' : 'NO-FIXTURE';
    my @d;
    if (!is_syntax($name, $pk)) {
      my $pkk = $pk eq 'func1' ? 'unary' : $pk;
      if ($qk eq 'none') { push @d, 'pcl-no-entry' }
      elsif (!defined $qmax) { push @d, 'pcl-no-arity' }   # a class row, no arity row
      else {
        my $qkk = $qk eq 'single' ? 'unary' : $qk;
        push @d, "kind:$pk/$qk" if $pkk ne $qkk;
        push @d, "unary-table" if $pkk eq 'unary' && !$nu->{$name};
        push @d, "max:" . ($max // '?') . "/$qmax" if defined $max && $max ne $qmax && $pkk ne 'list';
        push @d, "min:$min/$qmin" if defined $min && defined $qmin && $min != $qmin && $pkk ne "list" && $qk ne "list";
        push @d, "defsv:$defsv/$qdef" if $defsv != $qdef;
      }
    }
    $count{$_ =~ s/:.*//r}++ for @d;
    $count{'names-differing'}++ if @d;
    print $fh join("\t", $name, $pk, ($r ? $r->{toke} : '-'), $pstr, $min // '?', $max // '?', $defsv,
                   ($r ? $r->{strength} : '-'), _spec_str($spec), ($nu->{$name} ? 1 : 0), $qk,
                   $qmin // '?', $qmax // '?', $qdef, $run, join(',', @d) || 'same',
                   class_cols($r, $pk, $p, $nokw, $qk, \%count)), "\n";
    $count{"run:$run"}++;
  }
  print $fh "# counts: ", join(' ', map { "$_=$count{$_}" } sort keys %count), "\n";
  print $fh "# excluded: ", join('; ', map { "$_ ($EXCLUDE{$_})" } sort keys %EXCLUDE), "\n";
  close $fh;
  print "wrote $out\n", join("\n", map { "  $_ = $count{$_}" } sort keys %count), "\n";
}

# ------------------------------------------------------------------- cells

my $PRELUDE = <<'EOP';
no warnings;
srand(7);
our $T0 = time;
my @a = (10, 11, 12, 13, 14, 15);
my %h = (k => 7);
my $s = "Ab1\n";
my ($u, $buf);
@ARGV = ("x1", "x2");
{ open my $o, ">", "in.txt" or die "in.txt: $!"; print $o "L1\nL2\n"; close $o; }
mkdir "d1"; { open my $o, ">", "d1/f"; close $o; }
open(FH, "<", "in.txt") or die "FH: $!"; open(my $fh, "<", "in.txt") or die "fh: $!";
open(OFH, ">", "o1.txt") or die "OFH: $!"; open(my $ofh, ">", "o2.txt") or die "ofh: $!";
opendir(DH, "d1") or die "DH: $!"; opendir(my $dh, "d1") or die "dh: $!";
my $so = \*STDOUT;
sub hf { $fh } sub of { $ofh } sub df { $dh } sub sof { $so }
package TS { sub TIESCALAR { bless [], shift } sub FETCH { 42 } sub STORE { } }
tie my $ts, "TS";
EOP

my $POST = <<'EOP';
close(OFH); close($ofh);
print "A=", join(",", @a), " U=", (defined $_ ? $_ : "U"), " S=", (defined $s ? $s : "U"), " H=", join(",", map { "$_:$h{$_}" } sort keys %h), "\n";
for my $f ("o1.txt", "o2.txt") { if (open(my $c, "<", $f)) { local $/; my $t = <$c>; print "$f=", (defined $t ? $t : ""), "\n" } }
EOP

# The prelude's two halves for a BATCH (ClosedSet.pm): the declarations stand
# once at the top, the fixture (files, handles, the tie) is made by EACH cell
# in its own process and directory, from the same lines in the same order.
my ($BATCH_PRE, $BATCH_SETUP) = ('', '');
{
  my ($subs, $pkgs) = ('', '');   # after the handles they return
  for my $l (split /^/, $PRELUDE) {
    if ($l =~ /^sub\b/)                      { $subs .= $l; next }
    if ($l =~ /^(?:no warnings|our|my)\b/) { $BATCH_PRE .= $l; next }
    # behind the subs, as in the standalone cell: before them it costs hf() the
    # compiler's "never reads its context" fact, and #5400 answers differently
    if ($l =~ /^package\b/) { $pkgs .= $l; next }
    $BATCH_PRE .= "my $_;\n" for $l =~ /\bmy (\$(?:fh|ofh|dh|ts))\b/g;
    $l =~ s/\bmy (\$(?:fh|ofh|dh|ts))\b/$1/g;
    $BATCH_SETUP .= $l;
  }
  $BATCH_PRE .= "${subs}${pkgs}sub setup {\n$BATCH_SETUP}\nsub post {\n$POST}\n";
}

# The names whose answer is a clock, a process id, an inode or a random seed:
# two runs differ, so the digits are masked (ClosedSet.pm's `digits`).
my %DIGITS = map { $_ => 1 } qw(gmtime localtime time times getpgrp getppid srand stat lstat);
# A cell about the PROCESS is not run in a batch's forked child (the fork
# must not decide its verdict); s12a / s12b declare a sub of the builtin's
# name in main at compile time, which every cell of a batch would see.
my %SOLO = map { $_ => 1 } qw(getpgrp getppid times);

sub _cell_src {
  my (%o) = @_;   # name shape expr fix ctx pre
  my $f = $o{fix};
  my $feat = $f->{feat} ? "use feature '$f->{feat}';\n" : '';
  my $src = '';
  $src .= "$f->{pre}\n" if $f->{pre};
  $src .= "$o{pre}\n" if $o{pre};
  $src .= '$_ = ' . (defined $f->{d} ? $f->{d} : '"in.txt"') . ";\n";
  if (($o{ctx} // '') eq 'scalar') {
    $src .= "my \$rs = eval { $o{expr} }; my \@r = (\$rs);\n";
  } else {
    $src .= "my \@r = eval { $o{expr} };\n";
  }
  my $tail = 'if ($@) { print "DIED\n"; print STDERR "EVAL-ERR: $@" } else { '
           . ($f->{show} // '') . ' print "R=", join(",", map { defined($_) ? $_ : "U" } @r), "\n" }' . "\n";
  (my $batch = "${feat}setup();\n$src${tail}post();\n") =~ s/\brf\b/rf%N%/g;
  $tail .= $POST;
  $tail = _core_spelled($tail, $o{name}) if ($o{pre} // '') =~ /\bsub \Q$o{name}\E\b/;
  my @flags = grep { length } ($DIGITS{ $o{name} } ? 'digits' : ''), ($o{shape} =~ /^s12/ || $SOLO{ $o{name} } ? 'solo' : '');
  return (src   => "# closed-set cell: builtins $o{name} $o{shape}\n$feat$PRELUDE$src$tail",
          flags => join(',', @flags),
          pack  => { key => 'builtins', pre => $BATCH_PRE, body => $batch });
}

# A cell that declares a sub of the operator's own NAME (s12a, s12b) must never call that sub where it
# needs the BUILTIN: under `use subs` (s12b) every later NAME call is the user's sub.  The user sub's body
# spells `CORE::join`, and the result line and the closing report spell the overridable builtins they use
# (join keys close open) as CORE::NAME for that one name -- before s543ag `join` s12b recursed without
# limit to the probe fence (perl killed at 2 GB, twice on 2026-11-30 / 12-01) and `keys` s12b reported
# through the override: two HARNESS rows that measured nothing.
sub _core_spelled {
  my ($t, $name) = @_;
  if    ($name eq 'join')  { $t =~ s/\bjoin\(/CORE::join(/g }
  elsif ($name eq 'keys')  { $t =~ s/\bsort keys %h\b/sort { \$a cmp \$b } CORE::keys(%h)/g }
  elsif ($name eq 'close') { $t =~ s/\bclose\(/CORE::close(/g }
  elsif ($name eq 'open')  { $t =~ s/\bopen\(/CORE::open(/g }
  return $t;
}

# The handle-slot fill of the base shapes, and the s13 variants per kind.
my %HSLOT = (
  r => ['$fh',  { s13a => 'FH',  s13b => '*FH',  s13c => '\*FH',  s13d => 'hf()', s13e => '{$fh}' }],
  w => ['$ofh', { s13a => 'OFH', s13b => '*OFH', s13c => '\*OFH', s13d => 'of()', s13e => '{$ofh}' }],
  d => ['$dh',  { s13a => 'DH',  s13b => '*DH',  s13c => '\*DH',  s13d => 'df()', s13e => '{$dh}' }],
);

sub cells_for {
  my ($name, $f, $r, $t) = @_;
  my @c;
  my $pk = perl_kind($r);
  my $p = eval { prototype("CORE::$name") };
  my $hasproto = !$@ && defined $p;
  my ($min, $max) = proto_arity($hasproto ? $p : undef);
  my $null = $f->{null} || ($hasproto && $p eq '');
  my $opt = $null || $f->{opt} || ($hasproto && defined $min && $min == 0) || ($r && $r->{opflags} =~ /u/);
  my $A = $f->{a};
  my $bin = $f->{bin} // '. "Z"';
  my $fill = sub {
    my ($x, $slot) = @_;
    for my $k (keys %HSLOT) {
      my $ph = { r => '%H%', w => '%O%', d => '%D%' }->{$k};
      my $v = defined $slot && ($f->{h} // '') eq $k ? $slot : $HSLOT{$k}[0];
      $x =~ s/\Q$ph\E/$v/g;
    }
    return $x;
  };
  my $a = $fill->($A);
  my $sp = length $a ? " $a" : '';
  my %sh;
  if ($opt) {
    $sh{s01}  = $name;
    $sh{s01d} = "$name // 9";
    $sh{s08b} = "\$a[$name]" if !$f->{noidx};
    $sh{s09b} = "-$name";
  }
  $sh{s02} = "$name()" if $opt || $null;
  if (!$null && length $a) {
    $sh{s03}  = "$name$sp";
    $sh{s03s} = ["$name$sp", 'scalar'];
    $sh{s04}  = "$name($a)";
    $sh{s05}  = "$name$sp, 2";
    $sh{s06a} = "$name$sp $bin";
    $sh{s06b} = "$name$sp < 3";
    $sh{s06c} = "$name$sp || 9";
    $sh{s07}  = "$name($a) $bin";
    $sh{s08a} = "\$a[$name$sp]" if !$f->{noidx} && $pk ne 'list';
    $sh{s09a} = "-$name$sp";
    $sh{s10a} = "print $name$sp, \"\\n\"";
    $sh{s10b} = ["rf(\"p1\", \"p2\")", undef, "sub rf { return $name$sp, 2 }"];
    $sh{s10c} = "my \@q = (\"p\"); push \@q, $name$sp, 2; \@q";
    $sh{s10d} = "map { $name$sp } 1";
    $sh{s10e} = "1 ? $name$sp : 0";
    $sh{s11}  = "&CORE::$name($a)" if $hasproto;
    $sh{s12a} = ["$name($a)", undef, "sub $name { \"user:\" . CORE::join(\"|\", \@_) }"];
    $sh{s12b} = ["$name($a)", undef, "use subs '$name'; sub $name { \"user:\" . CORE::join(\"|\", \@_) }"];
  } else {
    # no operand: the operator shapes with nothing between
    $sh{s05}  = "$name, 2";
    $sh{s06a} = "$name + 1";
    $sh{s06b} = "$name < 3";
    $sh{s06c} = "$name || 9";
    $sh{s07}  = "$name() + 1";
    $sh{s10a} = "print $name, \"\\n\"";
    $sh{s10b} = ["rf(\"p1\", \"p2\")", undef, "sub rf { return $name, 2 }"];
    $sh{s10c} = "my \@q = (\"p\"); push \@q, $name, 2; \@q";
    $sh{s10d} = "map { $name } 1";
    $sh{s10e} = "1 ? $name : 0";
    $sh{s11}  = "&CORE::$name()" if $hasproto && $name !~ /^__/;
    $sh{s12a} = ["$name()", undef, "sub $name { \"user:\" . CORE::join(\"|\", \@_) }"];
    $sh{s12b} = ["$name()", undef, "use subs '$name'; sub $name { \"user:\" . CORE::join(\"|\", \@_) }"];
  }
  # a word as a string: autoquoted in a hash subscript and before =>
  $sh{s08c} = "\$h{$name}";
  $sh{s08d} = "($name => 1)";
  # the handle slot
  if ($f->{h}) {
    my $vars = $HSLOT{$f->{h}}[1];
    for my $k (sort keys %$vars) {
      my $x = $fill->($A, $vars->{$k});
      $sh{$k} = "$name $x";
    }
  }
  if ($f->{ih}) {
    my %iv = (s13a => "STDOUT $a", s13b => "{*STDOUT} $a", s13c => "\$so $a", s13d => "{\$so} $a",
              s13e => "{sof()} $a", s13f => "OFH $a", s13g => "{\$ofh} $a");
    $sh{$_} = "$name $iv{$_}" for keys %iv;
  }
  if ($f->{v}) { $sh{$_} = $f->{v}{$_} for keys %{ $f->{v} } }
  for my $shape (sort keys %sh) {
    my $x = $sh{$shape};
    my ($expr, $ctx, $pre) = ref $x ? @$x : ($x);
    push @c, { shape => $shape, expr => $expr, ctx => $ctx, pre => $pre };
  }
  return @c;
}

sub _slug { my $n = shift; $n =~ s/^-/ft_/; $n =~ s/[^\w]/_/g; return $n }

sub cells {
  my $t = perl_table();
  my @cells;
  for my $name (sort keys %Pod::Functions::Type) {
    next if $EXCLUDE{$name};
    my $f = $FIX{$name} or next;
    my @names = $f->{alias} ? @{ $f->{alias} } : ($name);
    for my $n (@names) {
      my $r = $t->{$name} // $t->{$n};
      my $pk = perl_kind($r);
      next if $name ne '-X' && is_syntax($name, $pk);
      for my $c (cells_for($n, $f, $r, $t)) {
        push @cells, { id => 'b-' . _slug($n) . "-$c->{shape}", set => 'builtins', name => $n,
                       shape => $c->{shape},
                       _cell_src(name => $n, shape => $c->{shape}, expr => $c->{expr},
                                        fix => $f, ctx => $c->{ctx}, pre => $c->{pre}) };
      }
    }
  }
  push @cells, returns_cells();
  return \@cells;
}

# --------------------------------------------- the ANSWERS (batch s555e, #5804)
# What a named operator answers when it fails, when it is given nothing, and
# when an ARRAY is its argument.  The table is builtins-returns.tsv, read from
# perl's source; its probes are the programs.  A shape is <group><n><view>:
#   f1 f2 f3   the fail-probes      v  the scalar answer: defined, eq "", == 0, the value
#                                   l  the list answer: how many items, and which
#                                   e  $! non-zero, $?, $@ non-empty after it
#                                   n  does the value CARRY A NUMBER ($r | "abc"; #1050's question)
#   u1 u2 u3   the empty-probes     v and l
#   a1 a2 a3   the array-probes     v, and what the call left behind (the files, @l, the prelude's variables)
my $RETURNS = "$HERE/builtins-returns.tsv";
my @RCOL = qw(name pp source success fail fail_list empty sets f u a note);

sub returns_table {
  open my $fh, '<', $RETURNS or die "$RETURNS: $!";
  my @rows;
  while (<$fh>) {
    chomp;
    next if /^#/ || !/\S/;
    my @f = split /\t/, $_, -1;
    die "$RETURNS line $.: ", scalar(@f), " columns, not ", scalar(@RCOL), "\n" if @f != @RCOL;
    my %r;
    @r{@RCOL} = @f;
    $r{line} = $.;
    push @rows, \%r;
  }
  return \@rows;
}

# The probes of one column: [ [set-up, expression], ... ].
sub probes_of {
  my ($text) = @_;
  return () if $text eq '-';
  return map { /^(.*?)\s*##\s*(.*)\z/s ? [$1, $2] : ['', $_] } map { s/^\s+|\s+\z//gr } split /;;/, $text;
}

my $R_SETUP = <<'EOP';
setup();
my ($c, $cd, @l, @e, %e); my @f = ("in.txt", "o1.txt");
open($c, "<", "in.txt"); close($c); opendir($cd, "d1"); closedir($cd);
EOP
my %R_VIEW = (
  v => ['my $r = %X%;', 'my $v = ref $r ? ref $r : $r; print "V=", (defined $v ? "defined " . ($v eq "" ? 1 : 0) . ($v == 0 ? 1 : 0) . " [$v]" : "undef"), "\n";'],
  l => ['my @r = %X%;', 'print "N=", scalar(@r), " [", join(",", map { defined $_ ? (ref $_ ? ref $_ : $_) : "U" } @r), "]\n";'],
  e => ['my $r = %X%; my ($e, $st, $at) = ($! + 0, $?, $@);', 'print "ERR=", ($e ? 1 : 0), " ST=$st AT=", (length $at ? 1 : 0), "\n";'],
  n => ['my $r = %X%;', 'print "K=", ($r | "abc"), "\n";'],
);
# d1 is the SETUP's directory (`mkdir "d1"`, no mode), so only its owner bits are
# shown: its group bits are mkdir's own finding (#7900), read in mkdir's cells.
my $R_LEFT = 'print "L=", join(",", map { $_ eq $$ ? "PID" : $_ } @l), "\n"; '
           . 'print "ST=", join(",", map { my $p = $_; -e $p ? sprintf("%s:%o", $p, (stat $p)[2] & ($p eq "d1" ? 0700 : 0777)) : "$p:-" } "in.txt", "o1.txt", "d1", "d9", "2", "6"), " M=", ((stat "in.txt")[9] == 86400 ? 1 : 0), "\n"; post();';

sub returns_cells {
  my @c;
  for my $r (@{ returns_table() }) {
    for my $g (qw(f u a)) {
      my $n = 0;
      for my $p (probes_of($r->{$g})) {
        $n++;
        for my $view ($g eq 'f' ? qw(v l e n) : $g eq 'u' ? qw(v l) : 'v') {
          my ($run, $show) = @{ $R_VIEW{$view} };
          $run =~ s/%X%/$p->[1]/;
          my $body = "$R_SETUP$p->[0]\n\$! = 0; \$? = 0; \$@ = \"\";\n$run\n$show" . ($g eq 'a' ? " $R_LEFT" : '');
          # rc01: a probe whose answer is a die leaves errno's number as the status
          push @c, ClosedSet::cell(id => 'b-' . _slug($r->{name}) . "-$g$n$view", set => 'builtins', name => $r->{name},
                                   shape => "$g$n$view", flags => 'rc01', key => 'builtins', pre => $BATCH_PRE, body => $body);
        }
      }
    }
  }
  return @c;
}

# builtins.pl returns-check: perl's own answers against the table (perl only):
# the KIND of the first fail-probe's scalar answer, its count in list context,
# the variables it sets, and the kind of the first empty-probe's answer.
my $KIND = <<'EOP';
use B (); no warnings;
sub kind { my $r = shift; return "UNDEF" if !defined $r; return "REF" if ref $r;
  if (builtin::is_bool($r)) { return $r ? "YES" : "NO" }
  my $f = B::svref_2object(\$r)->FLAGS;
  return "IV" . ($r == 0 || $r == 1 || $r == -1 ? $r : "n") if $f & B::SVf_IOK;
  return "NV$r" if $f & B::SVf_NOK;
  return $r eq "" ? "\"\"" : "string"; }
EOP

my $R_CHECK = <<'EOP';
my $r = %X%; my ($e, $st, $at) = ($! + 0, $?, $@);
syswrite(STDOUT, "ANS=" . kind($r) . "|" . join(" ", $e ? "\$!" : (), $st ? "\$?" : (), length $at ? "\$\@" : ()) . "\n");
EOP

sub _perl_answer {
  my ($dir, $p) = @_;
  my $src = "$dir/check.pl";
  my $k = sub {
    my ($tail) = @_;
    open my $o, '>', $src or die "$src: $!";
    print $o "$KIND$BATCH_PRE\{\n$R_SETUP$p->[0]\n\$! = 0; \$? = 0; \$@ = \"\";\n$tail\n}\n";
    close $o;
    my $wd = "$dir/wd";
    File::Path::remove_tree($wd);
    File::Path::make_path($wd);
    my @fence = ClosedSet::fence();
    my $out = '';
    my $pid = open my $in, '-|';
    die "fork: $!" if !defined $pid;
    if (!$pid) { chdir $wd; open STDIN, '<', '/dev/null'; open STDERR, '>', 'err'; { no warnings "exec"; exec { $fence[0] // $^X } @fence, $^X, $src } POSIX::_exit(9) }
    { local $/; $out = <$in> // '' }
    close $in;
    return $out =~ /ANS=(.*)/ ? $1 : 'DIE';
  };
  (my $scalar = $R_CHECK) =~ s/%X%/$p->[1]/;
  return ($k->($scalar), $k->("my \@r = $p->[1]; syswrite(STDOUT, 'ANS=' . scalar(\@r) . \"\\n\");"));
}

# May the answer GOT stand for the table's KIND?
sub _kind_ok {
  my ($want, $got) = @_;
  return 1 if $want eq $got;
  return $got =~ /^IV/ ? 1 : 0 if $want eq 'IV' || $want eq 'IVn';
  return $got =~ /^(?:IV|NV)/ ? 1 : 0 if $want eq 'num' || $want eq 'NV';
  return $got eq "NV$1" ? 1 : 0 if $want =~ /^IV(-?\d)\z/;
  return 0;
}

sub cmd_returns_check {
  require File::Path;
  my $dir = File::Temp::tempdir(CLEANUP => 1);
  my ($n, $bad) = (0, 0);
  for my $r (@{ returns_table() }) {
    my @all;
    for my $g (qw(f u)) {
      my $i = 0;
      for my $p (probes_of($r->{$g})) {
        $i++;
        my ($s, $l) = _perl_answer($dir, $p);
        my ($k, $sets) = split /\|/, $s, 2;
        $sets //= '';
        $n++;
        my @wrong;
        if ($i == 1) {
          my $want = $r->{ $g eq 'f' ? 'fail' : 'empty' };
          push @wrong, "kind $k, the table says $want" if !_kind_ok($want, $k);
          if ($g eq 'f' && $k ne 'DIE') {
            push @wrong, "$l items in a list, the table says $r->{fail_list}" if $l ne $r->{fail_list};
            my $w = $r->{sets} eq '-' ? '' : $r->{sets};
            push @wrong, "sets `$sets', the table says `$w'" if $sets ne $w;
          }
        }
        $bad += @wrong;
        push @all, "$g$i $k/$l" . (length $sets ? " {$sets}" : '') . (@wrong ? "  <-- " . join('; ', @wrong) : '');
      }
    }
    print "$r->{name}\t", join("\t", @all), "\n" if @all;
  }
  print "returns-check: $n probes under perl $^V, $bad disagreement(s) with builtins-returns.tsv\n";
  exit($bad ? 1 : 0);
}

ClosedSet::cli("builtins", \&cells, extract => \&cmd_extract, static => \&cmd_static, 'returns-check' => \&cmd_returns_check);
