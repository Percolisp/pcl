# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::ProtoCache;

use v5.20;
use strict;
use warnings;

use Cwd ();
use File::Basename qw(dirname basename);
use Digest::MD5 qw(md5_hex);

=head1 NAME

Pl::ProtoCache - the on-disk memo for C<_extract_module_prototypes> (task #560)

=head1 DESCRIPTION

C<Pl::Parser::_extract_module_prototypes> walks a module for the PARSE FACTS a
using file needs — prototypes (a C<(&@)> makes a trailing block a block-form
argument; a C<($)> imposes scalar context; an empty one makes a bareword a
term) and exported sub NAMES (a bareword before a comma is a call only for a
known sub).  The walk is RECURSIVE: the module's own C<use> statements are
followed, so C<use Test2::API qw/intercept/> parses 27 modules and 242 KB of
Perl through PPI.

That walk was memoized in a C<state> hash, which dies with the process, so
every C<pl2cl> paid it again: measured over the 289-file cpan-t census
population, 226.6 s of which the Test2 stack is the bulk (task #560; the
4.3x that #478's by-name skip list had been hiding, at the price of a
mis-parse).

The walk is PURE — module file in, facts out — so this memoizes its RESULT on
disk, ONE ENTRY PER MODULE, consulted before the walk recurses: a hit prunes
the whole branch, and a module's own edit invalidates exactly its own entry.

=head2 What makes an entry valid

An entry is used only when every input the walk read is unchanged:

=over 4

=item * the module file itself — absolute path + mtime + size, hashed into the
entry's FILENAME and repeated inside the JSON (a mismatch on read means the
entry is ignored and rebuilt: that is also what a corrupted or truncated file
looks like, since it fails to decode);

=item * C<*pcl-cache-generation*> — the project's existing "emission changed"
stamp (a C<collect_prototypes> change is an emission change);

=item * a fingerprint of the COMPILER itself (the absolute path of the C<Pl/>
directory plus every C<Pl/**.pm>'s mtime+size), because the facts are a
function of the code that derived them.  This is also what keeps two worktrees
that happen to share a generation string from reading each other's entries —
the same rule C<PCLSbcl> uses to key a saved core by the runtime's absolute
path;

=item * the TOOLCHAIN that compiler runs on (task #1843) — the perl binary
executing the transpile and every one of PPI's own C<.pm> files, by mtime+size
like the C<Pl/> walk.  The token stream IS the walk's input, so an in-place PPI
upgrade (a distro update, C<cpanm PPI>) or a same-version perl rebuild makes
every stored entry an answer from a different compiler, while leaving the module
paths, the module contents and every C<Pl/*.pm> untouched.  A version STRING
does not close that: C<$PPI::VERSION> does not move for a patched PPI and C<$]>
does not move for a rebuilt perl — they stay in the key below as the cheap
coarse half, not as the test;

=item * C<$PPI::VERSION> and C<$]>, since the token stream is the walk's input;

=item * every DEPENDENCY the walk resolved.  The facts an entry holds are
dependency-INCLUSIVE (the walk merges what it finds below), so the entry
records each dependency it resolved — module name, the path it resolved to
under the inc_paths in force, mtime and size — and a hit re-resolves each name
and re-stats it.  That covers both "a dependency changed" and "a dependency
now resolves somewhere else" (a dist's C<t/lib> shadowing a shipped shim),
which a path-and-mtime key alone would not.

=back

=head2 What is never cached

A walk whose result depends on WHERE IT STARTED is not a fact about the
module, and is never stored:

=over 4

=item * a walk truncated by CYCLE detection (A uses B uses A: whichever module
the process reached first is the one whose facts are complete).  The taint
marks every frame on the stack, and propagates to any later walk in the same
process that reuses the truncated result through the in-process memo;

=item * a walk that changed C<@INC> under itself (a C<use lib> inside a
module): the next walk in the same process would resolve differently.
Detected by comparing the inc_paths list across the walk, so it stays true
however the mutation is spelled.

=back

=head2 Layout

C<~/.pcl-cache/proto/E<lt>moduleE<gt>-E<lt>hash16E<gt>.json> (or under
C<$PCL_CACHE_DIR>).  Writes are temp-file + rename, because C<prove -j8> and
the census run many transpiles at once.  C<PCL_NO_PROTO_CACHE=1> turns the
whole thing off (the A/B switch for measurement); C<pcl --clear-cache> removes
the directory.

=cut

# ---------------------------------------------------------------- constants

# Absolute Pl/ directory, resolved at load time: a later chdir (perl's own
# tests do `chdir 't'`) must not change what the stamp names.
my $PL_DIR = Cwd::abs_path(dirname(__FILE__)) // dirname(__FILE__);

sub enabled { return $ENV{PCL_NO_PROTO_CACHE} ? 0 : 1 }

# PCL_PROTO_STATS=1 prints hit/miss/store counts on exit — how the hit rate is
# measured.  Off by default and never on stdout (a transpile's stdout is the
# emitted CL).
our %STATS;
END {
  return unless $ENV{PCL_PROTO_STATS};
  warn sprintf("PCL proto-cache: hit %d  miss %d  stale %d  store %d  taint %d\n",
               map { $STATS{$_} // 0 } qw(hit miss stale store taint));
  # =2 also names the modules that took each path, which is how "why is this
  # one never cached" is answered without a debugger.
  return unless $ENV{PCL_PROTO_STATS} >= 2;
  for my $k (qw(missed tainted)) {
    warn "PCL proto-cache $k: @{ $STATS{$k} }\n" if $STATS{$k};
  }
}

# <cache>/proto, where <cache> is PCLPaths::cache_root() — the ONE Perl-side
# reading of $PCL_CACHE_DIR (task #1303).  PCLPaths lives in tools/lib, which a
# plain `use Pl::ProtoCache` does not put on @INC, so the directory is derived
# from $PL_DIR exactly the way the generation string's runtime path is (one
# level up from Pl/, a shape an INSTALLED tree keeps), and the require is done
# once, lazily.
# (The root itself is NOT memoised: a test may set $PCL_CACHE_DIR around one
# call, and a memo would answer the previous process-wide value.)
my $PATHS_LOADED;
sub cache_dir {
  if (!$PATHS_LOADED) {
    my $toolslib = dirname($PL_DIR) . '/tools/lib';
    local @INC = (@INC, $toolslib);
    require PCLPaths;
    $PATHS_LOADED = 1;
  }
  return PCLPaths::cache_root() . "/proto";
}

# THE generation string, read from the runtime's `*pcl-cache-generation*` —
# the single source of truth (pl2cl's pipeline marker reads the same file
# through this function; do NOT write the string down anywhere else).
my $GEN;
sub generation {
  return $GEN if defined $GEN;
  $GEN = 'unknown';
  my $rt = dirname($PL_DIR) . '/cl/pcl-runtime.lisp';
  if (open my $fh, '<', $rt) {
    while (my $line = <$fh>) {
      if ($line =~ /\(defparameter\s+\*pcl-cache-generation\*\s+"([^"]+)"/) {
        $GEN = $1;
        last;
      }
    }
    close $fh;
  }
  return $GEN;
}

# Fingerprint of the compiler that derives the facts (see the POD).
my $COMPILER_STAMP;
sub _compiler_stamp {
  return $COMPILER_STAMP if defined $COMPILER_STAMP;
  my @parts = ($PL_DIR);
  for my $dir (_pm_dirs()) {
    opendir my $dh, $dir or next;
    for my $f (sort grep { /\.pm$/ } readdir $dh) {
      push @parts, _stat_part("$dir/$f");
    }
    closedir $dh;
  }
  push @parts, _toolchain_parts();
  return $COMPILER_STAMP = md5_hex(join "\0", @parts);
}

sub _stat_part {
  my ($path) = @_;
  my @s = stat $path;
  return "$path:" . ($s[9] // 0) . ':' . ($s[7] // 0);
}

# The TOOLCHAIN the compiler runs on (task #1843): the perl binary executing
# this transpile and PPI's own sources.  The facts this memo holds are derived
# from PPI's TOKEN STREAM by that perl, so an in-place PPI upgrade or a perl
# rebuild makes every stored entry an answer from a different compiler --
# while the module PATHS, the module CONTENT and every Pl/*.pm stay untouched.
# mtime+size, never a version string: $PPI::VERSION does not move for a
# patched PPI and $] does not move for a rebuilt perl.  The runtime's twin
# %p-compute-compiler-stamp folds in the same two inputs; the two stamps key
# different caches, so they need the same INPUTS, not the same bytes.
#
# …and the environment that SELECTS an emission (task #1861).  PCL_OPT and
# PCL_NO_RAW_VERDICT switch named speed transforms off (Pl/Passes.pm);
# PCL_FACTS emits the facts that licensed them; PCL_IR_PLAIN changes the IR's
# shape (Pl/CLForm.pm).  Not a correctness hole -- PCL_OPT=none is required to
# RUN identically -- but a MEASUREMENT one: on a warm cache an A/B under
# PCL_OPT measured the same emission twice.  THE RUNTIME TWIN is
# pcl::*p-emission-env-vars* and a gate row compares the two lists, because
# nothing else can.  A variable that only warns or dumps does not belong here.
our @EMISSION_ENV = qw(PCL_OPT PCL_NO_RAW_VERDICT PCL_FACTS PCL_IR_PLAIN);

# …and the emission-selecting variables that join the stamp ONLY WHEN SET
# (non-empty), so a run without them computes exactly the stamp it computed
# before they existed (s552a: PCL_ASK_PERL_ABOUT_IMPORTS, the opt-in second
# source of parse facts, Pl::AskPerl -- the owner's "with the setting off,
# every key byte-identical to today's").  The runtime twin is
# pcl::*p-emission-env-vars-when-set*; the same gate row compares them.
our @EMISSION_ENV_WHEN_SET = qw(PCL_ASK_PERL_ABOUT_IMPORTS);

sub _toolchain_parts {
  my @parts;
  push @parts, map { "$_=" . ($ENV{$_} // '') } @EMISSION_ENV;
  push @parts, map { "$_=$ENV{$_}" }
               grep { defined $ENV{$_} && length $ENV{$_} } @EMISSION_ENV_WHEN_SET;
  my $perl = _running_perl();
  push @parts, 'perl=' . (defined $perl ? 1 : 0);
  push @parts, _stat_part($perl) if defined $perl;
  my @ppi = _ppi_files();
  push @parts, 'ppi=' . scalar(@ppi);
  push @parts, map { _stat_part($_) } @ppi;
  return @parts;
}

# The perl running THIS transpile, as an absolute path.  $^X is it, except
# that a PATH-resolved invocation can leave it a bare name -- resolved the way
# execvp would, which is also how the runtime side picks the binary it spawns.
sub _running_perl {
  my $x = $^X;
  return undef if !defined $x || !length $x;
  return Cwd::abs_path($x) // $x if $x =~ m{/};
  for my $dir (split /:/, ($ENV{PATH} // '')) {
    next if !length $dir;
    return Cwd::abs_path("$dir/$x") // "$dir/$x" if -x "$dir/$x";
  }
  return undef;
}

# PPI.pm as actually LOADED (%INC is exact), else the first one on @INC, plus
# every PPI/**/*.pm beside it.
sub _ppi_files {
  my $pm = $INC{'PPI.pm'};
  if (!defined $pm) {
    for my $dir (@INC) {
      next if ref $dir;
      if (-f "$dir/PPI.pm") { $pm = "$dir/PPI.pm"; last }
    }
  }
  return () if !defined $pm;
  $pm = Cwd::abs_path($pm) // $pm;
  (my $dir = $pm) =~ s{/[^/]+$}{};
  return ($pm, _pm_files_under("$dir/PPI"));
}

# Every *.pm under DIR, recursively, sorted -- one walk, no File::Find (the
# ordering must be stable across runs and platforms, so it is spelled here).
sub _pm_files_under {
  my ($dir) = @_;
  opendir my $dh, $dir or return ();
  my @names = sort grep { $_ ne '.' && $_ ne '..' } readdir $dh;
  closedir $dh;
  my @out;
  for my $n (@names) {
    my $p = "$dir/$n";
    # -l before -d: a symlinked subdirectory is not descended, so a loop in
    # the library tree cannot make this walk run forever.
    if (-l $p) { push @out, $p if $n =~ /\.pm$/ }
    elsif (-d $p) { push @out, _pm_files_under($p) }
    elsif ($n =~ /\.pm$/) { push @out, $p }
  }
  return @out;
}

sub _pm_dirs {
  my @d = ($PL_DIR);
  opendir my $dh, $PL_DIR or return @d;
  push @d, map { "$PL_DIR/$_" }
           sort grep { $_ !~ /^\.\.?$/ && -d "$PL_DIR/$_" } readdir $dh;
  closedir $dh;
  return @d;
}

# OVERLAY is the module's facts overlay file, or undef (task #2878): its BYTES
# join the key, so a changed (or new, or deleted) overlay is a changed module.
sub _key {
  my ($path, $mtime, $size, $overlay) = @_;
  return join "|", $path, $mtime, $size, generation(), _compiler_stamp(),
                   ($PPI::VERSION // ''), $],
                   'overlay=' . (defined $overlay ? (file_sha($overlay) // '?')
                                                  : 'none');
}

sub _entry_path {
  my ($module, $key) = @_;
  (my $slug = $module) =~ s/[^\w.]+/_/g;
  $slug = substr($slug, 0, 60);
  return cache_dir() . "/$slug-" . substr(md5_hex($key), 0, 16) . '.json';
}

# ------------------------------------------------------------- walk frames
#
# One frame per walk in progress.  A frame collects the DEPENDENCIES that walk
# resolved (its own and, when a nested walk finishes or hits a cache, that
# walk's transitive set) and whether the walk was truncated in a way that makes
# its result depend on where the process started (see the POD).

our @FRAMES;

sub begin_walk { push @FRAMES, { deps => {}, taint => 0 }; return }

# Drop every frame: called once per SOURCE, so a transpile that died mid-walk
# cannot leave a half-unwound stack for the next one (pl2cl --server).
sub reset_walks { @FRAMES = (); return }

# Pops the frame and returns { deps => [sorted list], taint => 0|1 }.
sub end_walk {
  my $f = pop @FRAMES or return { deps => [], taint => 1 };
  return { deps => [ map { $f->{deps}{$_} } sort keys %{ $f->{deps} } ],
           taint => $f->{taint} };
}

# HOW A MODULE NAME WAS RESOLVED, by the ONE resolver (task #1860).
# "NAME\0PATH" => [ \@dirs-probed-before-the-hit (absolute), $head ].  Keyed by
# the PATH as well as the name because a process can resolve one name twice
# under different inc_paths (a `use lib` inside a module mutates the list): the
# facts wanted are those of the resolution that produced the path being
# recorded, not the newest ones.  Never cleared: it is a record of what this
# process did, and a dependency's own staleness is the MD5's job.
our %RESOLVED;

sub note_resolution {
  my ($module, $path, $tried, $head) = @_;
  require File::Spec;
  # rel2abs, NEVER abs_path: a `use lib 't/lib'` that does not exist yet is
  # exactly the directory R1 must watch, and abs_path answers undef for it.
  $RESOLVED{"$module\0$path"} =
    [ [ map { File::Spec->rel2abs($_) } @$tried ], ($head ? 1 : 0) ];
  return;
}

# Record one resolved dependency in the walk currently in progress.  PATH may
# be undef ("this name does not resolve"), which is a fact the walk used.
sub note_dep {
  my ($kind, $name, $path) = @_;
  return unless @FRAMES;
  my ($mtime, $size) = (0, 0);
  if (defined $path) {
    my @s = stat $path or return;   # vanished under us: record nothing
    ($mtime, $size) = ($s[9], $s[7]);
  }
  my $res = ($kind eq 'mod' && defined $path) ? $RESOLVED{"$name\0$path"} : undef;
  $FRAMES[-1]{deps}{"$kind\0$name"} = [ $kind, $name, $path, $mtime, $size, $res ];
  return;
}

# Merge a finished walk's transitive dependency list into the enclosing walk.
# The RESOLUTION FACTS are re-read from %RESOLVED rather than copied: on the
# path that matters — an on-disk (L2) hit, whose records come from another
# process — load() has just re-resolved every `mod` dependency through the ONE
# resolver under THIS process's inc_paths, so those facts are the current ones
# and the stored ones might not be.  The record's own facts are the fallback,
# which is what an in-process (L1) replay uses.
sub note_deps {
  my ($deps) = @_;
  return unless @FRAMES && ref $deps eq 'ARRAY';
  for my $d (@$deps) {
    my ($kind, $name, $path) = @$d;
    my @rec = @{$d}[0 .. 4];
    $rec[5] = ($kind eq 'mod' && defined $path)
            ? ($RESOLVED{"$name\0$path"} // $d->[5]) : undef;
    $FRAMES[-1]{deps}{"$kind\0$name"} = \@rec;
  }
  return;
}

# This result depends on where the process started — no walk in progress may
# be stored, at any depth.
sub taint { $_->{taint} = 1 for @FRAMES; return }

# ------------------------------------------------------------------ the I/O

# A record must READ BACK as the data the walk produced (task #3961): the
# walk's flags are perl's core booleans (`!!0`), which JSON::PP writes as
# false / true and decodes, by default, as JSON::PP::Boolean OBJECTS -- so a
# cached record and a walked one compared UNEQUAL by shape
# (Environment::_proto_shape_key, the same-prototype re-registration rule),
# and the emission of a file depended on whether its modules were walked in
# this process or read from the cache (CPAN/FirstTime.pm's prompt() calls).
# boolean_values makes the round trip exact (JSON::PP >= 4.0).
sub _json {
  require JSON::PP;
  my $j = JSON::PP->new->utf8->canonical;
  $j->boolean_values(!!0, !!1) if $j->can('boolean_values');
  return $j;
}

=head2 load($module, $path, $resolve)

Returns C<< { env => Pl::Environment, deps => \@deps } >> for a valid entry, or
undef.  C<$resolve> is a coderef mapping a module NAME to the path it resolves
to now (C<_find_module_file>), used to re-check every recorded dependency.

=cut

sub load {
  my ($module, $path, $resolve, $overlay) = @_;
  return undef unless enabled();
  my @s = stat $path or return undef;
  my $key  = _key($path, $s[9], $s[7], $overlay);
  my $file = _entry_path($module, $key);
  open my $fh, '<:raw', $file or do {
    $STATS{miss}++;
    push @{ $STATS{missed} }, $module if ($ENV{PCL_PROTO_STATS} // 0) >= 2;
    return undef;
  };
  my $json = do { local $/; <$fh> };
  close $fh;
  # A truncated or corrupted entry fails HERE, and the caller rebuilds — the
  # same path a key mismatch or a moved dependency takes.
  my $rec = (defined $json && length $json)
          ? eval { _json()->decode($json) } : undef;
  if (   !$rec || ref $rec ne 'HASH'
      || ($rec->{key} // '') ne $key
      || ref $rec->{prototypes} ne 'HASH'
      || !_deps_valid($rec->{deps}, $resolve)) {
    $STATS{stale}++;
    return undef;
  }
  my $env = _env_from_record($rec) or do { $STATS{stale}++; return undef };
  $STATS{hit}++;
  return { env => $env, deps => $rec->{deps} };
}

sub _deps_valid {
  my ($deps, $resolve) = @_;
  return 0 unless ref $deps eq 'ARRAY';
  for my $d (@$deps) {
    return 0 unless ref $d eq 'ARRAY' && @$d == 5;
    my ($kind, $name, $path, $mtime, $size) = @$d;
    if ($kind eq 'mod') {
      my $now = $resolve ? $resolve->($name) : undef;
      return 0 if defined($now) != defined($path);
      next unless defined $now;              # still unresolvable: as recorded
      return 0 unless $now eq $path;
    }
    return 0 unless defined $path;
    my @s = stat $path or return 0;
    return 0 unless $s[9] == $mtime && $s[7] == $size;
  }
  return 1;
}

sub _env_from_record {
  my ($rec) = @_;
  require Pl::Environment;
  my $env = Pl::Environment->new();
  $env->prototypes($rec->{prototypes});
  $env->pkg_prototypes($rec->{pkg_prototypes} || {});
  $env->export_names({ map { ($_ => 1) } @{ $rec->{export_names} || [] } });
  $env->import_sets($rec->{import_sets} || {});
  $env->import_effects($rec->{import_effects} || {});
  $env->note_loaded_packages($rec->{packages} || []);
  # get_prototype resolves an unqualified name in the CURRENT package when a
  # bare name has competing declarations, so the walk's end state is part of
  # the record.
  $env->package_stack([ $rec->{current_package} // 'main' ]);
  return $env;
}

=head2 store($module, $path, $env, $frame)

Write the facts C<$env> carries for C<$module>, where C<$frame> is what
C<end_walk> returned.  ONE place decides whether an entry may be written, so
"this walk is not a fact about the module" is asked once: a tainted frame
leaves no entry (and is counted, because a taint that fired everywhere would
mean the cache does nothing).  Never fatal: a record that does not serialise
(or a cache directory that cannot be written) simply leaves no entry either.

=cut

sub store {
  my ($module, $path, $env, $frame, $overlay) = @_;
  return unless enabled();
  # FIVE FIELDS ON DISK.  A live record carries a sixth — how the name was
  # resolved (task #1860) — and that is a fact about THIS process's inc_paths,
  # so it is never stored: a hit re-resolves every name anyway (_deps_valid),
  # and note_deps takes the facts from that fresh resolution.  Writing it would
  # also change the on-disk arity, which _deps_valid reads as corruption.
  my $deps = [ map { [ @{$_}[0 .. 4] ] } @{ $frame->{deps} || [] } ];
  if ($frame->{taint}) {
    $STATS{taint}++;
    push @{ $STATS{tainted} }, $module;
    return;
  }
  my @s = stat $path or return;
  my $key = _key($path, $s[9], $s[7], $overlay);
  my $rec = {
    v               => 1,
    module          => $module,
    path            => $path,
    mtime           => $s[9],
    size            => $s[7],
    gen             => generation(),
    key             => $key,
    current_package => $env->current_package,
    prototypes      => $env->prototypes,
    pkg_prototypes  => $env->pkg_prototypes,
    export_names    => [ sort keys %{ $env->export_names // {} } ],
    import_sets     => $env->import_sets // {},
    import_effects  => $env->import_effects // {},
    packages        => $env->defined_packages,
    deps            => $deps || [],
  };
  my $json = eval { _json()->encode($rec) };
  return unless defined $json;
  _atomic_write(_entry_path($module, $key), $json);
  $STATS{store}++;
  return;
}

sub _atomic_write {
  my ($file, $bytes) = @_;
  my $dir = cache_dir();
  if (!-d $dir) {
    # The ROOT first: created 0700, and an unsafe one is refused loudly there
    # (task #1300, F8 — a cache holds compiled code).  Then this kind's
    # subdirectory, with the same mode.
    PCLPaths::ensure_cache_root();
    require File::Path;
    eval { File::Path::make_path($dir, { mode => 0700 }) };
    return unless -d $dir;
  }
  my $tmp = "$file.$$." . int(rand 1_000_000);
  open my $o, '>:raw', $tmp or return;
  my $ok = print {$o} $bytes;
  $ok &&= close $o;
  if (!$ok) { unlink $tmp; return }
  # temp + rename: many transpiles run at once (prove -j8, the census), and a
  # reader must never see a half-written entry.
  rename($tmp, $file) or unlink $tmp;
  return;
}

=head2 clear()

Remove every entry (used by C<pcl --clear-cache>).  Returns the count.

=cut

sub clear {
  my $dir = cache_dir();
  return 0 unless -d $dir;
  opendir my $dh, $dir or return 0;
  my @f = map { "$dir/$_" } grep { /\.json/ } readdir $dh;
  closedir $dh;
  return @f ? unlink(@f) : 0;
}

# ============================================================================
# THE PER-ENTRY DEPENDENCY MANIFEST (task #1261)
# ============================================================================
#
# The walk above answers "what did this module's facts depend on" for the
# PROTOTYPE cache.  The RUNTIME's module cache (~/.pcl-cache/<hash>.lisp and,
# since #1188, the fasl beside it) asks the SAME question about the EMISSION,
# and until this task it did not ask it at all: A's cached CL encodes B's
# prototypes and exports, but the key was A's own path + the generation and
# the validity check was A's own mtime.  Editing B left A's cached parse
# silently stale (measured s470bw: `blk { 42 }` kept passing a code ref after
# the `(&@)` was removed, and a dropped export made the cached emission call a
# sub that no longer exists).
#
# There is exactly ONE dependency walk (rule 11): the frames above.  pl2cl
# brackets a whole transpile in one outermost frame, so `end_walk` hands back
# the transitive list of every module and file whose prototypes/exports the
# transpile READ.  This section turns that list into the sidecar the runtime
# re-checks at load, and into `pl2cl --manifest`'s `depends`.
#
# THE HASH IS CONTENT, NOT MTIME.  A `git checkout` restores an old mtime, and
# a stale dependent is exactly the silent-wrong this project refuses; MD5 is
# core on the Perl side (Digest::MD5) and a contrib on the Lisp side (sb-md5),
# so both ends compute the same string.
#
# WHAT IS NOT COVERED, and is named here rather than assumed: a dependency
# that MOVES (a new `-I` shadowing a shim) is not detected by the runtime,
# which cannot re-run `_find_module_file` with the transpiler's inc_paths.
# The prototype cache above does re-resolve, so the transpiler's own layer is
# covered; the runtime's remedy for a moved dependency is `pcl --clear-cache`.

sub file_sha {
  my ($path) = @_;
  return undef unless defined $path && length $path;
  open my $fh, '<:raw', $path or return undef;
  my $ctx = Digest::MD5->new;
  eval { $ctx->addfile($fh); 1 } or do { close $fh; return undef };
  close $fh;
  return $ctx->hexdigest;
}

# The directories perl itself installs libraries into, plus PCL's own lib/.
# DERIVED from %Config, never written down (the rule tools/lib/PCLPaths.pm
# states for every path outside the checkout).
my @INSTALLED_DIRS;
sub installed_dirs {
  return @INSTALLED_DIRS if @INSTALLED_DIRS;
  require Config;
  my @d;
  for my $k (qw(privlibexp archlibexp sitelibexp sitearchexp
                vendorlibexp vendorarchexp)) {
    my $v = $Config::Config{$k};
    push @d, $v if defined $v && length $v;
  }
  # PCL's own shims ship WITH PCL: they are as installed as perl's own lib.
  push @d, dirname($PL_DIR) . '/lib';
  my %seen;
  @INSTALLED_DIRS = grep { length $_ && !$seen{$_}++ }
                    map { Cwd::abs_path($_) // $_ } @d;
  return @INSTALLED_DIRS;
}

=head2 trust_class($path)

C<installed> when C<$path> lies under one of perl's installed library
directories or PCL's own C<lib/>; C<local> otherwise — anything reached
through C<use lib>, C<-I>, C<PERL5LIB>, C<.> or the program's own directory.
The runtime reads this to decide whether a module may be cached as a FASL
(C<PCL_FASL_CACHE>, task #1261 half 2).

=cut

sub trust_class {
  my ($path) = @_;
  return 'local' unless defined $path && length $path;
  my $abs = Cwd::abs_path($path) // $path;
  for my $d (installed_dirs()) {
    return 'installed' if $abs eq $d || index($abs, "$d/") == 0;
  }
  return 'local';
}

=head2 depends_records($frame)

The dependency records for a finished walk (what C<end_walk> returned): one
entry per module or file the transpile read prototypes or exports from, as
C<< { kind, name, path, sha, class } >>.  C<path> and C<sha> are undef for a
name that did not resolve — a fact the walk used, kept for the record and for
C<pl2cl --manifest>, but not checkable by the runtime (see the note above).

=cut

sub depends_records {
  my ($frame) = @_;
  my @out;
  for my $d (@{ ($frame && $frame->{deps}) || [] }) {
    my ($kind, $name, $path) = @$d;
    push @out, { kind  => $kind,
                 name  => $name,
                 path  => $path,
                 sha   => file_sha($path),
                 class => trust_class($path),
                 res   => $d->[5] };
  }
  return \@out;
}

=head2 write_deps_file($file, $source, $frame)

Write the sidecar the runtime's C<p-cache-valid-p> reads, beside the cached
C<.lisp>.  The format is one record per line, TAB-separated, PATH LAST (a path
may contain anything but a newline):

  # pcl-deps 1
  gen<TAB>v2-830
  source<TAB>installed<TAB>/abs/Foo.pm
  dep<TAB>mod<TAB>Bar<TAB>installed<TAB><md5><TAB>/abs/Bar.pm
  resolve<TAB>mod<TAB>Bar<TAB>head|base
  tried<TAB>mod<TAB>Bar<TAB>/abs/dir-probed-before-the-hit
  missing<TAB>mod<TAB>Nope

C<resolve> and C<tried> are HOW the name was resolved (task #1860), and they
are what lets the runtime re-ask the TRANSPILER's question instead of
emulating its search order, which is not the runtime's (see
C<Pl::Parser::_find_module_file>).  C<head> means the hit was at or before
PCL's shim C<lib/> — a C<use lib> directory or a shim — and can therefore not
be moved by a change to the runtime's own include path; C<base> means it was
in the child perl's C<@INC> part and can.  One C<tried> line per directory
probed BEFORE the hit, absolute, path LAST, in order (the runtime reads them
as a set).  Every C<dep mod> line gets a C<resolve> line: without one the
runtime treats the whole manifest as INVALID, so a recording path nobody
thought of costs a re-transpile and never a stale parse (rule 12).

Returns 1 on success.  Never fatal: a sidecar that cannot be written simply
leaves the cache entry INVALID on the next run, which costs a re-transpile and
is never wrong.

=cut

sub write_deps_file {
  my ($file, $source, $frame, $callers_package) = @_;
  return 0 unless defined $file && length $file;
  my $abs = Cwd::abs_path($source) // $source;
  my @lines = ("# pcl-deps 1",
               join("\t", 'gen', generation()),
               join("\t", 'source', trust_class($abs), $abs));
  # The SOURCE's byte size (#4165): the runtime's validity test compares it
  # with the size now, beside the mtime -- a rewrite that restores the old
  # mtime with utime() is caught when it changes the length.  A string eval's
  # manifest names itself as the source and has no size to record.
  my $size = ($source ne $file) ? -s $abs : undef;
  push @lines, join("\t", 'size', $size) if defined $size;
  # A unit that compiles code in its CALLER's package (#8654): the runtime
  # keeps one entry per package for it (%p-unit-package).
  push @lines, join("\t", 'package', 'caller') if $callers_package;
  for my $d (@{ depends_records($frame) }) {
    if (defined $d->{path} && defined $d->{sha}) {
      push @lines, join("\t", 'dep', $d->{kind}, $d->{name},
                              $d->{class}, $d->{sha}, $d->{path});
      push @lines, _resolution_lines($d);
    }
    else {
      push @lines, join("\t", 'missing', $d->{kind}, $d->{name});
    }
  }
  return _atomic_write_any($file, join("\n", @lines) . "\n");
}

# The `resolve`/`tried` lines for one resolved dependency, or none at all for a
# kind that has no module search behind it (`file`: a path-required file is
# resolved relative to the requiring file, not by a name walk, so there is no
# prefix to watch and nothing can shadow it).
sub _resolution_lines {
  my ($d) = @_;
  return () if $d->{kind} ne 'mod';
  my $res = $d->{res} or return ();
  return (join("\t", 'resolve', 'mod', $d->{name}, $res->[1] ? 'head' : 'base'),
          map { join("\t", 'tried', 'mod', $d->{name}, $_) } @{ $res->[0] });
}

# temp + rename, like _atomic_write above, but to an arbitrary directory (the
# runtime's module-cache dir, not the proto dir).  A reader must never see a
# half-written manifest: prove -j8 and the census run many transpiles at once.
sub _atomic_write_any {
  my ($file, $bytes) = @_;
  my $tmp = "$file.$$." . int(rand 1_000_000);
  open my $o, '>:raw', $tmp or return 0;
  my $ok = print {$o} $bytes;
  $ok &&= close $o;
  if (!$ok) { unlink $tmp; return 0 }
  rename($tmp, $file) or do { unlink $tmp; return 0 };
  return 1;
}

1;
