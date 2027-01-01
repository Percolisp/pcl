# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package ClosedSet;
# ClosedSet.pm -- the shared half of the three closed-set generators
# (tools/closed-set/builtins.pl, overload.pl, local.pl; batch s543ad, task
# #5740's step 1: read a CLOSED SET of perl against perl's own table once,
# as a generated matrix, instead of finding its wrong cells one at a time).
#
# A generator builds CELLS (one small program each) from a table it reads
# from the running perl at run time; this module writes them, runs each one
# under perl and under PCL, and classifies the pair:
#
#   SAME          stdout and exit status agree (after the address mask)
#   STDERR-ONLY   they agree, only stderr differs (a warning): counted, not chased
#   SILENT        stdout or exit status differs and PCL said nothing
#   LOUD          PCL dies / refuses / says something where perl runs
#   DROP          PCL announced `PCL: statement dropped`
#   OUT           PCL announced an unsupported construct (a not-supported id)
#   PERL-REFUSES  `perl -c` rejects the cell: out by rule 9, never compared
#   A>B           a `twice' cell (below) whose two runs differ: A on the first
#                 run (nothing cached), B on the second (everything cached)
#
# EVERY run of a cell goes through a memory + time fence (the s513 probe
# rule): $PCL_PROBE if set, else ~/pcl-agent-scratch/s513/probe.sh when it is
# there, else a portable fallback (`ulimit -v` 2 GB + `timeout 120`).  Each
# cell runs in a fresh directory of its own (perl and PCL apart), with stdin
# from /dev/null, so a cell that creates or deletes a file touches only that.
#
# Core perl only (Pl/t/core-deps-01.t); no path outside the checkout is
# written down (Pl/t/no-hardcoded-paths-01.t): the PCL tree comes from
# PCLPaths::root, perl's build tree from PCLPaths::perl_suite_t's search.
use strict;
use warnings;
use File::Basename qw(dirname);
use Digest::MD5 qw(md5_hex);
use File::Path qw(make_path remove_tree);
use File::Temp qw(tempdir);
use File::Spec;
use POSIX ();
use Cwd qw(abs_path);
use FindBin;
my $HERE;
BEGIN { $HERE = dirname(abs_path(__FILE__)) }
use lib "$HERE/../lib";
use PCLPaths ();

our $VERSION = "2";
our $MAX_JOBS = 4;               # the box is shared: a leg takes at most four cores

# The PCL tree this script belongs to.
sub pcl_root { return PCLPaths::root("$HERE/..") }

# perl's build tree (the directory holding toke.c, regen/opcodes), found by
# the search PCLPaths uses for perl's own t/; undef when there is none.
sub build_tree {
  my $t = eval { PCLPaths::perl_suite_t() };
  return undef if !defined $t;
  my $d = dirname($t);
  return -f "$d/toke.c" ? $d : undef;
}

# The fence every run goes through, as a list to prepend to the command.
sub fence {
  if (defined $ENV{PCL_PROBE} && length $ENV{PCL_PROBE}) { return ($ENV{PCL_PROBE}) }
  my $p = "$ENV{HOME}/pcl-agent-scratch/s513/probe.sh";
  return ($p) if defined $ENV{HOME} && -x $p;
  return ('sh', '-c', 'ulimit -v 2097152; exec timeout -k 5 120 "$@"', 'fence');
}

# The identity of the tree a run measures: the head sha and the last commit
# that touched the code (Pl cl lib vendor).
sub tree_ids {
  my $root = pcl_root();
  my $head = `git -C "$root" rev-parse --short=8 HEAD 2>/dev/null` // '';
  my $code = `git -C "$root" log -1 --format=%h --abbrev=8 -- Pl cl lib vendor 2>/dev/null` // '';
  chomp($head, $code);
  my $gen = '';
  if (open my $fh, '<', "$root/cl/pcl-runtime.lisp") {
    while (<$fh>) { if (/defparameter \*pcl-cache-generation\* "([^"]+)"/) { $gen = $1; last } }
  }
  return ($head || '?', $code || '?', $gen || '?');
}

# Write CELLS (array of { id, set, name, shape, src [, flags, pack] }) under
# DIR/cells/ and an index DIR/cells.tsv (id, set, name, shape, flags, pack
# key).  FLAGS (comma separated): `solo` (the cell needs a file of its own: a
# phase block, an imported override -- never packed), `digits` (its answer is
# a clock, a process id or an inode: every number is masked before the
# two outputs are compared), `rc01` (only zero / nonzero of the exit status is
# compared: perl's status of an uncaught die is errno noise), `err` (STDERR is
# part of the answer: the TAP table's diagnostics), `cached` (with `solo`: PCL
# runs the cell through the driver `pcl', which keeps what it compiled, and not
# through `runpcl' -- a cell that loads a module stack too large for the limit).
#
# FILES (optional) = { relative path => text }: module files that stand beside
# the program.  Such a cell is a DIRECTORY, cells/<id>/ (main.pl + the files),
# copied fresh for each of its runs, never packed; it runs TWICE under PCL,
# through the driver `pcl', in a cache directory of its own that starts with
# nothing of the cell in it: the flag is `twice'.  `inc-switch' / `inc-env'
# hand it its directory mods/ by -I / by PERL5LIB.
#
# PACK (optional) = { key, pre, body }: how the cell is written into a BATCH.
# Cells of one KEY share one program: PRE stands once at its top, each cell's
# BODY in a block of its own that runs in a FORKED CHILD (run_batched below).
# `%N%` in a body becomes `_<number>` (a name -- a sub, a class -- the cell
# declares at COMPILE time, where the block and the fork do not isolate it).
# A cell without a pack part is run in a file of its own.
sub write_cells {
  my ($dir, $cells) = @_;
  remove_tree("$dir/cells", "$dir/pack");
  make_path("$dir/cells", "$dir/pack");
  my (%pre, %seen);
  open my $ix, '>', "$dir/cells.tsv" or die "cells.tsv: $!";
  for my $c (@$cells) {
    die "closed-set: two cells are called $c->{id}\n" if $seen{ $c->{id} }++;
    if ($c->{files}) {
      my %f = (%{ $c->{files} }, 'main.pl' => $c->{src});
      for my $f (sort keys %f) {
        make_path(dirname("$dir/cells/$c->{id}/$f"));
        _spew("$dir/cells/$c->{id}/$f", $f{$f});
      }
      $c->{flags} = join ',', grep { length } $c->{flags} // '', 'solo,twice';
    }
    else { _spew("$dir/cells/$c->{id}.pl", $c->{src}) }
    my $p = $c->{pack};
    if ($p) {
      _spew("$dir/pack/$c->{id}.body", $p->{body});
      die "closed-set: the pack key $p->{key} has two preludes\n"
        if defined $pre{ $p->{key} } && $pre{ $p->{key} } ne $p->{pre};
      _spew("$dir/pack/$p->{key}.pre", $p->{pre}) if !defined $pre{ $p->{key} };
      $pre{ $p->{key} } = $p->{pre};
    }
    print $ix join("\t", $c->{id}, $c->{set}, $c->{name}, $c->{shape}, $c->{flags} // '', $p ? $p->{key} : '-'), "\n";
  }
  close $ix;
  return scalar @$cells;
}

# DIR and all below it.  A cell may have made a directory without permissions
# (mkdir with mode 0), which remove_tree cannot enter.
sub rm_tree {
  my ($dir) = @_;
  remove_tree($dir, { error => \my $e });
  return if !@$e;
  system 'chmod', '-R', 'u+rwX', $dir;
  remove_tree($dir);
  return;
}

# A cell written ONCE for both modes: PRE + the body in a block.  The new
# tables (s553t) use it; the three of s543ad write the two texts themselves.
# Alone `%N%` is `_0`, never nothing: a stem may be a word of perl (`my%N%`, #9001).
sub cell {
  my (%o) = @_;    # id set name shape flags key pre body
  (my $solo = $o{body}) =~ s/%N%/_0/g;
  return { id => $o{id}, set => $o{set}, name => $o{name}, shape => $o{shape},
           flags => $o{flags} // '',
           src  => "# closed-set cell: $o{set} $o{name} $o{shape}\n$o{pre}\{\n$solo\n}\n",
           pack => { key => $o{key} // $o{set}, pre => $o{pre}, body => $o{body} } };
}

sub read_index {
  my ($dir) = @_;
  open my $ix, '<', "$dir/cells.tsv" or die "$dir/cells.tsv: $!";
  my @c;
  while (<$ix>) {
    chomp;
    my ($id, $set, $name, $shape, $flags, $key) = split /\t/, $_, -1;
    push @c, { id => $id, set => $set, name => $name, shape => $shape,
               flags => { map { $_ => 1 } split /,/, $flags // '' }, key => $key // '-' };
  }
  return \@c;
}

sub _spew {
  my ($f, $s) = @_;
  open my $fh, '>:raw', $f or die "$f: $!";
  print $fh $s;
  close $fh or die "$f: $!";
  return;
}
sub _slurp {
  my ($f) = @_;
  open my $fh, '<:raw', $f or return '';
  local $/;
  my $s = <$fh>;
  return $s // '';
}

# Run ONE command in a fresh directory WD, stdout / stderr into files there;
# returns the exit status (a signal = 128 + signo).
sub _run1 {
  my ($wd, $tag, @cmd) = @_;
  make_path($wd);
  my $pid = fork();
  die "fork: $!" if !defined $pid;
  if (!$pid) {
    chdir $wd or POSIX::_exit(99);
    open STDIN, '<', File::Spec->devnull or POSIX::_exit(99);
    open STDOUT, '>', "$tag.out" or POSIX::_exit(99);
    open STDERR, '>', "$tag.err" or POSIX::_exit(99);
    { no warnings 'exec'; exec { $cmd[0] } @cmd; }
    POSIX::_exit(98);
  }
  waitpid($pid, 0);
  my $st = $?;
  my $rc = ($st & 127) ? 128 + ($st & 127) : ($st >> 8);
  if (open my $r, ">", "$wd/$tag.rc") { print $r "$rc\n"; close $r }
  return $rc;
}

# The address mask: a reference's address and a process id are not compared.
sub mask {
  my ($s) = @_;
  $s =~ s/0x[0-9a-f]+/0xADDR/g;
  $s =~ s{(?<![\d.])-?\b\d{12,}\b(?!\.\d)}{NUMADDR}g;   # an address used as a number (`-$ref`, `$ref + 0`); never the digits of a fraction
  return $s;
}

# Classify one cell from its three runs.
sub classify {
  my (%r) = @_;     # check_rc, perl_out, perl_err, perl_rc, pcl_out, pcl_err, pcl_rc, flags
  return ('REFUSES', 'PERL-REFUSES') if $r{check_rc} != 0;
  my $fl = $r{flags} // {};
  if ($fl->{rc01})   { $_ = $_ ? 1 : 0 for @r{qw(perl_rc pcl_rc)} }
  if ($fl->{digits}) { s/\d+(?:\.\d+)*/N/g for @r{qw(perl_out pcl_out)} }
  my $pk = $r{perl_rc} == 0 ? "RUNS" : "DIES-$r{perl_rc}";
  my $same_out = mask($r{perl_out}) eq mask($r{pcl_out}) && $r{perl_rc} == $r{pcl_rc};
  # `err`: the cell's answer is on STDERR too (a TAP diagnostic)
  $same_out &&= mask($r{perl_err}) eq mask($r{pcl_err}) if $fl->{err};
  my $e = $r{pcl_err};
  if ($same_out) {
    return ($pk, ($r{perl_err} eq $e) ? 'SAME' : 'STDERR-ONLY');
  }
  return ($pk, 'DROP') if $e =~ /PCL: statement dropped/;
  return ($pk, "OUT")  if $e =~ /PCL: unsupported|\bns-[a-z]|removed in perl 5\.42/;
  # PCL said something perl did not (a die perl does not have, a refusal, a
  # Lisp condition, or a harness EVAL-ERR line that perl's run lacks).
  my $pe = $r{perl_err};
  my %pl = map { $_ => 1 } split /\n/, mask($pe);
  my @extra = grep { !$pl{$_} } split /\n/, mask($e);
  return ($pk, 'LOUD') if @extra;
  return ($pk, 'SILENT');
}

# ------------------------------------------------------ cells that run TWICE
# The cache directory a `twice' cell starts from: the runtime's core, and the
# compiled form of the core modules any cell may load -- of the cell's own
# modules nothing.  Built once per run of the instrument, in its own temporary
# directory: a cell never reads or writes the user's cache.  ASK: with the option
# --ask-perl-about-imports too, which keeps its modules apart (20 s a cell else).
#
# Such a cell never uses the loaded transpiler of PCL_XSERVER.  The server is
# named by PCL_CACHE_DIR too, so each cell would start one of its own (50 MB)
# that lives until the whole run ends: 150 of them at 08:01 on 2026-12-27.
my $NO_SERVER = 'PCL_XSERVER=';
my $ASK = '--ask-perl-about-imports';
my $TEMPLATE;
my @WARMED = qw(strict warnings Exporter constant subs feature utf8 lib FindBin Carp vars
                Scalar::Util Sub::Util);
sub cache_template {
  my ($ask) = @_;
  return $TEMPLATE if defined $TEMPLATE;
  my $d = tempdir("pcl-closed-set-cache-$$-XXXXX", TMPDIR => 1, CLEANUP => 1);
  mkdir "$d/c", 0700 or die "$d/c: $!";
  _spew("$d/warm.pl", join('', map { "use $_" . ($_ eq 'lib' ? " '.'" : $_ eq 'constant' ? ' CW => 1' : $_ eq 'subs' ? " 'cw2'" : ' ()') . ";\n" } @WARMED)
                      . "print qq{warm\n};\n");
  for my $with ([], [], $ask ? ([$ASK], [$ASK]) : ()) {
    my $rc = _run1("$d/w", 'w', fence(), 'env', '-u', 'PERL5LIB', $NO_SERVER, "PCL_CACHE_DIR=$d/c", pcl_root() . '/pcl', @$with, "$d/warm.pl");
    die "closed-set: the cache template does not run (status $rc): " . _slurp("$d/w/w.err") if $rc || _slurp("$d/w/w.out") ne "warm\n";
  }
  remove_tree("$d/c/scripts", "$d/c/evals");
  return $TEMPLATE = "$d/c";
}

# A fresh cache directory made from the template: its core is shared (nothing
# writes there), everything else is a copy.
sub _fresh_cache {
  my ($to) = @_;
  my $t = cache_template();
  remove_tree($to);
  mkdir $to, 0700 or die "$to: $!";
  symlink "$t/core", "$to/core" or die "$to/core: $!";
  my @d = grep { -e } map { "$t/$_" } qw(modules proto ext);
  system('cp', '-a', @d, "$to/") == 0 or die "closed-set: cp into $to failed\n";
  return $to;
}

# The words between the fence and the program for a `twice' cell in the
# directory WD: its environment, its interpreter, its -I.
sub _twice_cmd {
  my ($c, $wd, $prog, @env) = @_;
  my @inc = $c->{flags}{'inc-switch'} ? '-Imods' : ();
  return ('env', '-u', 'PERL5LIB', $NO_SERVER, ($c->{flags}{'inc-env'} ? 'PERL5LIB=mods' : ()), @env,
          'timeout', '-k', '2', '60', @$prog, @inc, 'main.pl');
}

# A `twice' cell: perl once, PCL cold, PCL warm.  ASK: PCL once more, cold,
# with the option --ask-perl-about-imports, beside the three runs DIR may hold
# already.  Returns the runs.
sub _runs_twice {
  my ($dir, $c, $checked, $ask) = @_;
  my $cd  = File::Spec->rel2abs("$dir/run/$c->{id}");
  my $src = File::Spec->rel2abs("$dir/cells/$c->{id}");
  my $held = $ask && -e "$cd/pcl/w.rc";
  if (!$held) { remove_tree($cd); make_path($cd) }
  my $go = sub {
    my ($wd, $tag, $prog, @env) = @_;
    if (!-d "$cd/$wd") { system('cp', '-a', $src, "$cd/$wd") == 0 or die "closed-set: cp of $c->{id} failed\n" }
    my $rc = $held && $tag ne 'a' ? _slurp("$cd/$wd/$tag.rc") + 0
           : _run1("$cd/$wd", $tag, fence(), _twice_cmd($c, $wd, $prog, @env));
    (my $err = _slurp("$cd/$wd/$tag.err")) =~ s/^While evaluating the form.*\n?//mg;
    return { out => _slurp("$cd/$wd/$tag.out"), err => $err, rc => $rc };
  };
  my %r;
  if (!$checked) { return { refused => 1 } if $go->('perl', 'c', [ $^X, '-c' ])->{rc} }
  $r{perl} = $go->('perl', 'p', [$^X]);
  my $pcl = pcl_root() . '/pcl';
  my @cache = "PCL_CACHE_DIR=$cd/cache";
  _fresh_cache("$cd/cache") if !$held;
  $r{cold} = $go->('pcl', 'q', [$pcl], @cache);
  $r{warm} = $go->('pcl', 'w', [$pcl], @cache);
  if ($ask) {
    _fresh_cache("$cd/cache");
    $r{ask} = $go->('pcl', 'a', [ $pcl, $ASK ], @cache);
  }
  remove_tree("$cd/cache");
  return \%r;
}

sub _class_of_run {
  my ($c, $r, $k) = @_;
  return classify(check_rc => 0, flags => $c->{flags}, perl_out => $r->{perl}{out}, perl_err => $r->{perl}{err}, perl_rc => $r->{perl}{rc},
                  pcl_out => $r->{$k}{out}, pcl_err => $r->{$k}{err}, pcl_rc => $r->{$k}{rc});
}

sub _run_twice {
  my ($dir, $c, $checked) = @_;
  my $r = _runs_twice($dir, $c, $checked);
  return row_of($c, check_rc => 1) if $r->{refused};
  my ($pk, $cold) = _class_of_run($c, $r, 'cold');
  my (undef, $warm) = _class_of_run($c, $r, 'warm');
  my $right = qr/^(?:SAME|STDERR-ONLY)\z/;
  # one class where the two runs are equally right, or equally wrong: a drop is
  # announced by the transpile, so only on the first.  Wrong and SILENT on the
  # second run only is a class of its own.
  my $class = ($cold =~ $right) != ($warm =~ $right) || ($warm eq 'SILENT' && $cold !~ $right) && $cold ne $warm ? "$cold>$warm" : $cold;
  return join("\t", $c->{set}, $c->{name}, $c->{shape}, $pk, $class, $c->{id}) . "\n";
}

# The `twice' cells ONLY (a hash of ids) with the ask-perl run added: one TSV
# row per cell -- name, shape, cold, warm, ask, what the run-time detector said
# on the first run, id.
sub ask_cells {
  my (%o) = @_;
  my @c = grep { $o{only}{ $_->{id} } } @{ read_index($o{dir}) };
  my %row;
  cache_template(1);
  _pool($o{jobs} > $MAX_JOBS ? $MAX_JOBS : $o{jobs}, \@c, sub {
    my ($c) = @_;
    my $r = _runs_twice($o{dir}, $c, 1, 1);
    my @k = map { (_class_of_run($c, $r, $_))[1] } qw(cold warm ask);
    my ($det) = $r->{cold}{err} =~ /^PCL: (.*PCL_DETECT=die.*)$/m;
    return join("\t", $c->{name}, $c->{shape}, @k, defined $det ? 'announced' : '-', $c->{id}) . "\n";
  }, sub { $row{ $_[0]{id} } = $_[1]; return });
  return [ map { $row{ $_->{id} } } @c ];
}

# ---------------------------------------------------------- the PER-CELL mode
# Run every cell of DIR (its cells.tsv) with JOBS workers; write one TSV row
# per cell into OUT: set, name, shape, perl-class, pcl-class, id.  ONLY
# (optional) = a hash of ids to run.
sub run_cells {
  my (%o) = @_;
  my ($dir, $jobs, $out, $only) = @o{qw(dir jobs out only)};
  $jobs ||= 1;
  $jobs = $MAX_JOBS if $jobs > $MAX_JOBS;
  my $cells = read_index($dir);
  @$cells = grep { $only->{$_->{id}} } @$cells if $only;
  my %row;
  cache_template() if grep { $_->{flags}{twice} } @$cells;
  _pool($jobs, $cells, sub { my ($c) = @_; return _run_alone($dir, $c) },
        sub { my ($c, $text) = @_; $row{ $c->{id} } = $text; return });
  my @rows = map { $row{ $_->{id} } // die "closed-set: no row for $_->{id}\n" } @$cells;
  write_run($out, \@rows);
  return scalar @rows;
}

# One cell in the old way: `perl -c`, perl, PCL, each a process of its own.
# CHECKED = the batched mode has already asked `perl -c` and it passed.
sub _run_alone {
  my ($dir, $c, $checked) = @_;
  return _run_twice($dir, $c, $checked) if $c->{flags}{twice};
  my @fence  = fence();
  my $runpcl = pcl_root() . ($c->{flags}{cached} ? '/pcl' : '/runpcl');
  my $src = File::Spec->rel2abs("$dir/cells/$c->{id}.pl");
  my $cd  = "$dir/run/$c->{id}";
  rm_tree($cd);
  my $crc = $checked ? 0
          : _run1("$cd/check", 'c', @fence, 'timeout', '-k', '2', '20', $^X, '-c', $src);
  my %r = (check_rc => $crc);
  if ($crc == 0) {
    my $prc = _run1("$cd/perl", 'p', @fence, 'timeout', '-k', '2', '30', $^X, $src);
    my $qrc = _run1("$cd/pcl",  'q', @fence, 'timeout', '-k', '2', '60', $runpcl, $src);
    %r = (%r, perl_out => _slurp("$cd/perl/p.out"), perl_err => _slurp("$cd/perl/p.err"),
          perl_rc => $prc, pcl_out => _slurp("$cd/pcl/q.out"),
          pcl_err => _slurp("$cd/pcl/q.err"), pcl_rc => $qrc);
  }
  return row_of($c, %r);
}

# The TSV row of a cell from its runs.
sub row_of {
  my ($c, %r) = @_;
  if ($r{check_rc} == 0) {
    # runpcl's two wrapper lines on an uncaught die are not the program's
    $r{pcl_err} =~ s/^While evaluating the form.*\n?//mg;
  }
  my ($pk, $qk) = classify(%r, flags => $c->{flags});
  return join("\t", $c->{set}, $c->{name}, $c->{shape}, $pk, $qk, $c->{id}) . "\n";
}

# run-all's --quick: a FIXED third of the cells perl accepts, the same cells
# in every session.  A cell is in it by a hash of its id; a row or a column
# the hash leaves empty adds its lowest cell, so every one is represented.
sub quick_third {
  my ($cells) = @_;
  my %h = map { ($_->{id} => md5_hex($_->{id})) } @$cells;
  my %take = map { ($_->{id} => 1) } grep { hex(substr($h{ $_->{id} }, 0, 7)) % 3 == 0 } @$cells;
  for my $axis (qw(name shape)) {
    my (%seen, %low);
    for my $c (@$cells) {
      my $k = $c->{$axis};
      $seen{$k} = 1 if $take{ $c->{id} };
      $low{$k} = $c->{id} if !defined $low{$k} || $h{ $c->{id} } lt $h{ $low{$k} };
    }
    $take{ $low{$_} } = 1 for grep { !$seen{$_} } keys %low;
  }
  return \%take;
}

sub write_run {
  my ($out, $rows) = @_;
  my ($head, $code, $gen) = tree_ids();
  _spew($out, join('', "# closed-set run: tree $head, code $code, generation $gen, perl $^V, "
                       . scalar(localtime) . ", cells " . scalar(@$rows) . "\n",
                       "# set\tname\tshape\tperl-class\tpcl-class\tid\n", @$rows));
  return;
}

# A pool of JOBS forked workers over a queue: WORK->(task, slot) runs in the
# child and returns a text; DONE->(task, text) runs here and may return more
# tasks.  A worker that dies fails the run: a cell is never lost in silence.
sub _pool {
  my ($jobs, $tasks, $work, $done) = @_;
  my @q = @$tasks;
  my $tmp = tempdir("pcl-closed-set-$$-XXXXX", TMPDIR => 1, CLEANUP => 1);
  my @free = (0 .. $jobs - 1);
  my (%kid, $n);
  while (@q || %kid) {
    while (@q && @free) {
      my ($t, $slot, $f) = (shift @q, shift @free, "$tmp/" . $n++);
      my $pid = fork();
      die "fork: $!" if !defined $pid;
      if (!$pid) {
        my $ok = eval { _spew($f, $work->($t, $slot) // ''); 1 };
        print STDERR "closed-set worker: $@" if !$ok;
        POSIX::_exit($ok ? 0 : 1);
      }
      $kid{$pid} = [$t, $slot, $f];
    }
    my $pid = waitpid(-1, 0);
    my $k = delete $kid{$pid} or next;
    die "closed-set: a worker died (status $?)\n" if $?;
    push @free, $k->[1];
    my $text = _slurp($k->[2]);
    unlink $k->[2];
    push @q, $done->($k->[0], $text);
  }
  return;
}

# ----------------------------------------------------------- the BATCHED mode
# The top of a batch program.  cs_cell(ID) writes a B marker on both streams,
# forks, and is true in the CHILD, which runs the cell's block in a directory
# of its own and exits; the parent waits and writes the E marker with the
# child's status.  The fork is the isolation: nothing a cell does to a
# variable, a handle, %ENV, $_ or its working directory reaches the next one.
# syswrite: the parent never holds buffered output that a child would repeat.
my $BATCH_TOP = <<'EOP';
sub cs_cell { my $id = shift; syswrite(STDOUT, "\001B $id\n"); syswrite(STDERR, "\001B $id\n"); my $pid = fork(); if (!defined $pid) { die "closed-set batch: fork" } if (!$pid) { mkdir $id; chdir $id; $! = 0; return 1 } waitpid($pid, 0); my $st = $?; syswrite(STDOUT, "\n\001E $id $st\n"); syswrite(STDERR, "\n\001E $id $st\n"); return 0 }
EOP

# The text of one batch and its line map: [ [last line, id], ... ].
sub batch_text {
  my ($dir, $key, $cells) = @_;
  my $text = "# closed-set batch: $key\n$BATCH_TOP" . _slurp("$dir/pack/$key.pre");
  my @map = [ $text =~ tr/\n//, undef ];
  my $n = 0;
  for my $c (@$cells) {
    $n++;
    (my $body = _slurp("$dir/pack/$c->{id}.body")) =~ s/%N%/_$n/g;
    $text .= "if (main::cs_cell(\"$c->{id}\")) {\n$body\nexit 0 }\n";
    push @map, [ $text =~ tr/\n//, $c->{id} ];
  }
  return ($text, \@map);
}

# One stream of a batch run -> { id => [text, status] } for every cell whose B
# and E markers are both there.  What stands BETWEEN two cells (a compile
# message for the next form) goes to the next cell.
sub batch_split {
  my ($s) = @_;
  $s = "" if !defined $s;
  my %r;
  while ($s =~ /\G(.*?)\001B (\S+)\n(.*?)\n\001E \2 (\d+)\n/gcs) {
    $r{$2} = [$1 . $3, ($4 & 127) ? 128 + ($4 & 127) : ($4 >> 8)];
  }
  return \%r;
}

# Run one batch under perl and under PCL; returns the rows it could read.  A
# cell without a row (the program refused whole, a crash, the time limit) is
# the caller's to run alone.
sub _run_batch {
  my ($dir, $b, $slot) = @_;
  my @fence = fence();
  my $bd = "$dir/run/batch.$b->{n}";
  rm_tree($bd);
  make_path($bd);
  my ($text, $map) = batch_text($dir, $b->{key}, $b->{cells});
  my $src = File::Spec->rel2abs("$bd/batch.pl");
  _spew($src, $text);
  _run1("$bd/perl", 'p', @fence, 'timeout', '-k', '2', '60', $^X, $src);
  my $p_out = batch_split(_slurp("$bd/perl/p.out"));
  my $p_err = batch_split(_slurp("$bd/perl/p.err"));
  return '' if !%$p_out;               # perl refuses the program: every cell alone
  _run1("$bd/pcl", 'q', @fence, 'timeout', '-k', '2', '115', pcl_root() . "/runpcl", $src);
  my $err = _slurp("$bd/pcl/q.err");
  my $q_out = batch_split(_slurp("$bd/pcl/q.out"));
  # The compiler's announcements stand before the first marker, each naming its
  # line: they are the cell's of that line.  One that names no cell's line
  # speaks of the shared prelude -- then no cell of the batch is trusted.
  my %said;
  my ($head) = $err =~ /\A(.*?)(?=\001B |\z)/s;
  my $at;
  for my $l (split /^/, $head) {
    if ($l =~ /^PCL: .*? line (\d+)/) {
      my $n = $1;
      ($at) = map { $_->[1] } grep { $n <= $_->[0] } @$map;
      return '' if !defined $at;
    }
    elsif ($l =~ /^PCL: /) { return '' }
    $said{$at} .= $l if defined $at;
  }
  substr($err, 0, length $head) = '';
  my $q_err = batch_split($err);
  my $rows = '';
  for my $c (@{ $b->{cells} }) {
    my $id = $c->{id};
    next if grep { !$_->{$id} } $p_out, $p_err, $q_out, $q_err;
    $rows .= row_of($c, check_rc => 0,
                    perl_out => $p_out->{$id}[0], perl_err => $p_err->{$id}[0], perl_rc => $p_out->{$id}[1],
                    pcl_out => $q_out->{$id}[0], pcl_err => ($said{$id} // '') . $q_err->{$id}[0],
                    pcl_rc => $q_out->{$id}[1]);
  }
  return $rows;
}

# `perl -c` over many cells inside ONE fence; "status<TAB>file" per cell.
# An argument `DIR<TAB>FLAG' is a cell that is a directory, checked inside it.
my $CHECKER = 'for my $a (@ARGV) { my ($f, $inc) = split /\t/, $a; my $p = fork(); if (!$p) { my @i; '
            . 'if (defined $inc) { chdir $f or exit 9; $f = "main.pl"; delete $ENV{PERL5LIB}; '
            . '$ENV{PERL5LIB} = "mods" if $inc eq "inc-env"; @i = "-Imods" if $inc eq "inc-switch" } '
            . 'open STDOUT, ">", "/dev/null"; '
            . 'open STDERR, ">", "/dev/null"; exec "timeout", "-k", "2", "20", $^X, @i, "-c", $f } '
            . 'waitpid $p, 0; print "$?\t$f\n" }';
my %c_inc = ('inc-env' => 1, 'inc-switch' => 1);
sub _run_check {
  my ($dir, $t) = @_;
  my $cd = "$dir/run/check.$t->{n}";
  rm_tree($cd);
  _run1($cd, 'c', fence(), $^X, '-e', $CHECKER,
        map {
          my $f = File::Spec->rel2abs("$dir/cells/$_->{id}");
          !$_->{flags}{twice} ? "$f.pl" : "$f\t" . ((grep { $c_inc{$_} } keys %{ $_->{flags} })[0] // '-')
        } @{ $t->{cells} });
  return _slurp("$cd/c.out");
}

# The process the transpile servers of one call live and die with: a child that
# only waits.  With the program itself as the owner, a table run in many calls
# (one per chunk) kept the servers of every finished call: 76 of them, 4 GB.
sub _server_owner {
  my $me  = $$;
  my $pid = fork() // die "fork: $!";
  if (!$pid) {
    sleep 1 while getppid() == $me;
    POSIX::_exit(0);
  }
  return $pid;
}

# Run the cells of several tables in batches of SIZE.  TABLES = [ { dir, only
# (a hash of ids), pick (a sub: the cells perl accepts -> a hash of the ids to
# run), alone (true: every cell in a file of its own) } ].  Returns
# ( { dir => [rows] }, { batches, alone, fallback => [ids] } ).
sub run_batched {
  my (%o) = @_;
  my $jobs = $o{jobs} || 1;
  $jobs = $MAX_JOBS if $jobs > $MAX_JOBS;
  my $size = $o{size} || 50;
  my (@tasks, %row, %cells, %fall);
  my %st = (batches => 0, alone => 0, fallback => []);
  my $n = 0;
  for my $t (@{ $o{tables} }) {
    my $cells = read_index($t->{dir});
    @$cells = grep { $t->{only}{ $_->{id} } } @$cells if $t->{only};
    $cells{ $t->{dir} } = $cells;
    my @c = @$cells;
    while (my @p = splice(@c, 0, 100)) { push @tasks, { do => 'check', dir => $t->{dir}, cells => \@p, n => $n++ } }
  }
  my %ok;
  _pool($jobs, \@tasks, sub { _run_check($_[0]{dir}, $_[0]) }, sub {
    my ($t, $text) = @_;
    my %rc = map { my ($rc, $f) = split /\t/; $f =~ s{.*/|\.pl$}{}g; ($f => $rc) } split /\n/, $text;
    for my $c (@{ $t->{cells} }) {
      my $id = $c->{id};
      die "closed-set: no perl -c verdict for $id\n" if !defined $rc{$id};
      if ($rc{$id}) { $row{ $t->{dir} }{$id} = row_of($c, check_rc => 1) }
      else          { $ok{ $t->{dir} }{$id} = 1 }
    }
    return;
  });
  @tasks = ();
  for my $t (@{ $o{tables} }) {
    my $dir = $t->{dir};
    if ($t->{pick}) {
      my $take = $t->{pick}->([ grep { $ok{$dir}{ $_->{id} } } @{ $cells{$dir} } ]);
      $cells{$dir} = [ grep { $take->{ $_->{id} } } @{ $cells{$dir} } ];
    }
    my %by;
    for my $c (grep { $ok{$dir}{ $_->{id} } } @{ $cells{$dir} }) {
      if ($t->{alone} || $c->{flags}{solo} || $c->{key} eq '-') {
        push @tasks, { do => 'alone', dir => $dir, cells => [$c] };
        $st{alone}++;
      }
      else { push @{ $by{ $c->{key} } }, $c }
    }
    for my $key (sort keys %by) {
      my @c = @{ $by{$key} };
      while (my @p = splice(@c, 0, $size)) {
        push @tasks, { do => 'batch', dir => $dir, key => $key, cells => \@p, n => $n++ };
        $st{batches}++;
      }
    }
  }
  cache_template() if grep { $_->{flags}{twice} } map { @{ $_->{cells} } } @tasks;    # once, before the workers fork
  # the long tasks first, so that the pool ends together
  @tasks = sort { @{ $b->{cells} } <=> @{ $a->{cells} } } @tasks;
  my $xs = tempdir("pcl-closed-set-xs-$$-XXXXX", TMPDIR => 1, CLEANUP => 1);
  my $owner = _server_owner();
  _pool($jobs, \@tasks, sub {
    my ($t, $slot) = @_;
    # one loaded transpiler per worker slot (pl2cl's PCL_XSERVER, #1545)
    if (!$ENV{PCL_NO_SERVER}) { @ENV{qw(PCL_XSERVER PCL_XSERVER_OWNER)} = ("$xs/s$slot", $owner) }
    return $t->{do} eq 'batch' ? _run_batch($t->{dir}, $t, $slot) : _run_alone($t->{dir}, $t->{cells}[0], 1);
  }, sub {
    my ($t, $text) = @_;
    $row{ $t->{dir} }{ (split /\t/, $_)[5] =~ s/\n//r } = $_ for split /^/, $text;
    return if $t->{do} ne 'batch';
    my @lost = grep { !$row{ $t->{dir} }{ $_->{id} } } @{ $t->{cells} };
    # the cells of a lost batch are asked again in SMALL batches; what a small
    # one loses is run alone
    if (@lost > 7 && @{ $t->{cells} } > 7) {
      my @again;
      while (my @p = splice(@lost, 0, 7)) { push @again, { %$t, cells => \@p, n => $n++ }; $st{batches}++ }
      return @again;
    }
    push @{ $st{fallback} }, map { $_->{id} } @lost;
    return map { { do => 'alone', dir => $t->{dir}, cells => [$_] } } @lost;
  });
  kill "TERM", $owner;
  waitpid $owner, 0;                  # the servers of this call end within a second
  unlink glob("$xs/*");
  my %rows;
  for my $t (@{ $o{tables} }) {
    $rows{ $t->{dir} } = [ map { $row{ $t->{dir} }{ $_->{id} } // die "closed-set: no row for $_->{id}\n" }
                           @{ $cells{ $t->{dir} } } ];
  }
  return (\%rows, \%st);
}

# ------------------------------------------------------------------- causes
# A CAUSES file: each line is
#   KEY <TAB> FIELD=REGEX[;FIELD=REGEX...] <TAB> class <TAB> cells
# (FIELD one of name shape pclclass id); the FIRST matching line names a
# differing cell's cause.  CELLS is how many differing cells the line stands
# for (s553t): run-all reports a line that takes MORE as NEW and one that
# takes FEWER as FIXED, so a wide pattern cannot hide a new wrong cell.
sub read_causes {
  my ($causes, @more) = @_;    # MORE: further field names a table can match on
  return [] if !defined $causes || !-f $causes;
  my @rules;
  open my $cf, '<', $causes or die "$causes: $!";
  while (<$cf>) {
    chomp;
    next if /^#(?!\d)/ || !/\S/;          # a comment; a line opening with `#N` is a task key
    my ($key, $pat, $cls, $n) = split /\t/;
    my %m;
    for my $p (split /;/, $pat // '') {
      my ($f, $r) = split /=/, $p, 2;
      die "$causes line $.: `$f' is not one of name shape pclclass id\n" if !grep { $f eq $_ } qw(name shape pclclass id), @more;
      $m{$f} = qr/$r/;
    }
    die "$causes line $.: a key and a pattern are needed\n" if !length($key // '') || !%m;
    push @rules, { key => $key, pattern => $pat, match => \%m, class => $cls // '', cells => $n, line => $. };
  }
  return \@rules;
}

# The rule that takes a differing cell, or undef.  V = { name shape pclclass id }.
sub cause_of {
  my ($rules, $v) = @_;
  for my $r (@$rules) {
    return $r if !grep { ($v->{$_} // '') !~ $r->{match}{$_} } keys %{ $r->{match} };
  }
  return undef;
}

# The KEYS of the causes files, checked as Pl/t/verdict-register-01.t checks
# the board's: a task is OPEN in the store, an `NS:' id is live in
# docs/not-supported.md (or named in docs/local-known-differences.md), a
# `DECIDED:' topic and a `ROW:' are the only other keys.  A ROW is a RARE cause
# that is listed and not filed (docs/details-plan-s556.md 1c (3)): it is live
# while a line `# ROW:slug<TAB>...' in a *.tsv beside this file describes it.
# Returns the problems.
sub key_problems {
  my ($rules, $root) = @_;
  require PCLCauses;
  require PCLNsIds;
  my $store = $ENV{PCL_TASK_STORE} // "$root/dot-claude-in-home-dir/tasks/pcl";
  my $ns    = PCLNsIds::read_ids("$root/docs/not-supported.md")->{ids};
  my $known = _slurp("$root/docs/local-known-differences.md");
  my %row   = map { $_ => 1 } map { _slurp($_) =~ /^# (ROW:[a-z][\w-]*)\t/mg } glob("$HERE/*.tsv");
  my @p;
  for my $r (@$rules) {
    my $k = $r->{key};
    if ($k =~ /^#(\d+)\z/) {
      my ($state) = PCLCauses::task_state($store, $1);
      push @p, "$k (line $r->{line}): the task is $state, not open" if $state ne 'open';
    }
    elsif ($k =~ /^NS:(\S+)\z/) {
      my $id = $1;
      my $live = $ns->{$id} && !$ns->{$id}{retired} || $known =~ /(?<![\w-])\Q$id\E(?![\w-])/;
      push @p, "$k (line $r->{line}): no such live id" if !$live;
    }
    elsif ($k =~ /^ROW:/) { push @p, "$k (line $r->{line}): no `# ROW:' line describes it" if !$row{$k} }
    elsif ($k !~ /^DECIDED:[a-z][\w-]*\z/) { push @p, "$k (line $r->{line}): not a key (#N, NS:id, DECIDED:topic, ROW:slug)" }
  }
  return @p;
}

# Where those checks are the gate: verdict-register-01.t's own test, a clone
# or main; in a git worktree (.git is a FILE) the tree's store is a checkout as
# old as the branch, and they are advisory.  PCL_VERDICT_STRICT=1: anywhere.
sub keys_are_strict { my ($root) = @_; return $ENV{PCL_VERDICT_STRICT} || !-f "$root/.git" ? 1 : 0 }

# Apply a CAUSES file to a run TSV.  Writes the final TSV (set, name, shape,
# perl-class, pcl-class, cause) and returns the per-cause counts.
sub apply_causes {
  my (%o) = @_;
  my ($run, $causes, $out) = @o{qw(run causes out)};
  my $rules = read_causes($causes);
  open my $in, '<', $run or die "$run: $!";
  my @hdr;
  my @rows;
  while (<$in>) {
    chomp;
    if (/^#/) { push @hdr, $_ if !/^# set\t/; next }
    my @f = split /\t/;
    my ($set, $name, $shape, $pk, $qk, $id) = @f;
    my ($cause, $cclass) = ("", "");
    if ($qk ne 'SAME' && $qk ne 'PERL-REFUSES' && $qk ne 'STDERR-ONLY') {
      my %v = (name => $name, shape => $shape, pclclass => $qk, id => $id);
      my $r = cause_of($rules, \%v);
      ($cause, $cclass) = ($r->{key}, $r->{class}) if $r;
      $cause ||= 'UNASSIGNED';
    }
    push @rows, [$set, $name, $shape, $pk, $qk, $cause, $id, $cclass];
  }
  my %n;
  $n{$_->[5]}++ for grep { length $_->[5] } @rows;
  open my $fh, '>', $out or die "$out: $!";
  print $fh "$_\n" for @hdr;
  print $fh "# set\tname\tshape\tperl-class\tpcl-class\tcause\tid\tcause-class\n";
  print $fh join("\t", @$_), "\n" for @rows;
  close $fh;
  return (\%n, \@rows);
}

# Class counts of a run (or final) TSV, as a hash.
sub class_counts {
  my ($rows) = @_;
  my %n;
  $n{$_->[4]}++ for @$rows;
  return \%n;
}

# ------------------------------------------------------------ the generators' CLI
# Every table script ends in ClosedSet::cli(SET, \&cells, %more):
#   gen DIR | run DIR [--jobs N] [--out F] [--only ID,...] [--batched]
#   | report RUN CAUSES OUT, plus the script's own commands in %more.
sub cli {
  my ($set, $cells, %more) = @_;
  my $cmd = shift(@ARGV) // '';
  my $me  = "$set.pl";
  if ($more{$cmd}) { return $more{$cmd}->(@ARGV) }
  if ($cmd eq 'gen') {
    my ($dir) = @ARGV;
    die "usage: $me gen DIR\n" if !defined $dir;
    my $n = write_cells($dir, $cells->());
    print "wrote $n cells into $dir\n";
    return;
  }
  if ($cmd eq 'run') {
    my ($dir, @rest) = @ARGV;
    die "usage: $me run DIR [--jobs N] [--out F] [--only ID,...] [--batched]\n" if !defined $dir;
    my %o = (jobs => 1, out => "$FindBin::Bin/results/$set-run.tsv");
    while (@rest) {
      my $k = shift @rest;
      if    ($k eq '--jobs')    { $o{jobs} = shift @rest }
      elsif ($k eq '--out')     { $o{out} = shift @rest }
      elsif ($k eq '--only')    { $o{only} = { map { $_ => 1 } split /,/, shift @rest } }
      elsif ($k eq '--batched') { $o{batched} = 1 }
      else { die "unknown option $k\n" }
    }
    my $n;
    if ($o{batched}) {
      my ($rows, $st) = run_batched(tables => [ { dir => $dir, only => $o{only} } ], jobs => $o{jobs});
      write_run($o{out}, $rows->{$dir});
      $n = @{ $rows->{$dir} };
      print "batches $st->{batches}, alone $st->{alone}, fallback ", scalar(@{ $st->{fallback} }), "\n";
    }
    else { $n = run_cells(dir => $dir, jobs => $o{jobs}, out => $o{out}, only => $o{only}) }
    print "ran $n cells -> $o{out}\n";
    return;
  }
  if ($cmd eq 'report') {
    my ($run, $causes, $out) = @ARGV;
    die "usage: $me report RUN CAUSES OUT\n" if !defined $out;
    my ($n, $rows) = apply_causes(run => $run, causes => $causes, out => $out);
    my $cc = class_counts($rows);
    print "classes: ", join(' ', map { "$_=$cc->{$_}" } sort keys %$cc), "\n";
    print "causes: ", join(' ', map { "$_=$n->{$_}" } sort { $n->{$b} <=> $n->{$a} || $a cmp $b } keys %$n), "\n";
    return;
  }
  die "usage: $me " . join(' | ', (sort keys %more), 'gen DIR', 'run DIR [--jobs N] [--batched]', 'report RUN CAUSES OUT') . "\n";
}

1;
