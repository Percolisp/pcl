# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLPaths;
# Paths PCL's tools need that live OUTSIDE the checkout — derived, never
# hard-coded (task #278: a grep for an absolute home-directory path over Pl/
# tools/ cl/ lib/ must come back empty, so the repo runs on a machine that is
# not the author's — the guard is Pl/t/no-hardcoded-paths-01.t).
#
# Two paths today:
#
#   perl_suite_t — perl's own t/ tree, the companion suite's corpus.  It is not
#   an installed thing — it exists only in a perl BUILD tree — so it cannot come
#   from %Config alone.  Three sources, in order, and a die naming the override
#   when none of them resolves; a WRONG guess must never look like an empty
#   corpus.
#
#   cache_root — the root of every per-user cache PCL writes.  THE one Perl-side
#   reading of $PCL_CACHE_DIR (task #1303): `pcl`, tools/lib/PCLSbcl.pm and
#   Pl/ProtoCache.pm had three copies of the expression and the runtime had a
#   fourth that was evaluated at CORE-BUILD time, i.e. the wrong process.
#
#   root — the PCL tree a running script belongs to.  THE one derivation
#   (task #1302): there were FIVE spellings, and they agreed only because
#   every caller happened to sit at the checkout root or one level under it.
#
#   rosetta_dir — where tools/rosetta-corpus keeps the Rosetta corpus
#   ($PCL_ROSETTA_DIR, else beside the module cache; s543o, task #2104).
#
#   pwc_dir — where it keeps the second held-out corpus, the Perl Weekly
#   Challenge sample ($PCL_PWC_DIR, else beside it; s544c).
#
#   pwcin_dir — the third, scripts of the same repository that refer to input
#   ($PCL_PWCIN_DIR, else beside it; s545d).
#
#   pwcz_dir — the fresh draw of the second's kind, scripts of the same
#   repository that name $0 ($PCL_PWCZ_DIR, else beside it; s554d).
#
#   pwcfed_dir — the fresh draw of the third's kind, FED an input
#   ($PCL_PWCFED_DIR, else beside it; s554d).
#
#   pwcb_dir — the fresh draw of the second's own kind, behind its author cap
#   ($PCL_PWCB_DIR, else beside it; s556d).
#
#   cpanr_dir — the fourth, a random sample of pure-Perl CPAN distributions'
#   own tests ($PCL_CPANR_DIR, else beside it; s547a).
#
#   cpand_dir — the fifth, CPAN distributions whose whole dependency closure is
#   pure Perl ($PCL_CPAND_DIR, else beside it; s551f).
#
#   cpanrb_dir — the sixth, the FRESH DRAW of the fourth: the next part of the
#   same order ($PCL_CPANRB_DIR, else beside it; s553d).
#   cpanrc_dir — the part after that ($PCL_CPANRC_DIR, else beside it; s555c).
#   cpanrd_dir — the part after that ($PCL_CPANRD_DIR, else beside it; s556r1).
#   cpanre_dir — the last part ($PCL_CPANRE_DIR, else beside it; s558r1).
#
#   cpandb_dir — the FRESH DRAW of the fifth, from the sixth's walk
#   ($PCL_CPANDB_DIR, else beside it; s555d).
#   cpandc_dir — the draw after that, from the cpanrc walk ($PCL_CPANDC_DIR,
#   else beside it; s556r2).
#   cpandd_dir — the draw after that, from the cpanrd walk ($PCL_CPANDD_DIR,
#   else beside it; s558r2).
use strict;
use warnings;
use Config;
use Cwd ();
use File::Basename qw(dirname);
use Exporter 'import';
our @EXPORT_OK = qw(perl_suite_t cache_root root root_of program_inc perl_builtin_inc_dirs rosetta_dir pwc_dir pwcin_dir pwcz_dir pwcfed_dir pwcb_dir cpanr_dir cpand_dir cpanrb_dir cpanrc_dir cpanrd_dir cpanre_dir cpandb_dir cpandc_dir cpandd_dir cpanx_dir cpanxb_dir cpanxc_dir);

# The t/ directory of the perl BUILD tree matching the running perl.
#   1. $PCL_PERL_SUITE_T                      — explicit, always wins
#   2. $PERLBREW_ROOT/build/perl-V/perl-V/t   — perlbrew's layout
#   3. <prefix>/../../build/perl-V/perl-V/t   — the same, derived from
#      %Config{prefix} for a shell that never exported PERLBREW_ROOT (cron)
sub perl_suite_t {
    my $v = $Config{version};
    my @cand;
    push @cand, $ENV{PCL_PERL_SUITE_T} if defined $ENV{PCL_PERL_SUITE_T} && length $ENV{PCL_PERL_SUITE_T};
    push @cand, "$ENV{PERLBREW_ROOT}/build/perl-$v/perl-$v/t" if defined $ENV{PERLBREW_ROOT};
    push @cand, dirname(dirname($Config{prefix})) . "/build/perl-$v/perl-$v/t";
    for my $c (@cand) { return $c if -d $c }
    die "PCLPaths: cannot find the t/ tree of perl $v (tried: @cand).\n"
      . "Set PCL_PERL_SUITE_T to the t/ directory of a perl-$v build tree.\n";
}

# ----------------------------------------------------------------- the root
#
# THE one answer to "which PCL tree am I part of" (task #1302, F5).  Before
# this there were five spellings — `dirname(abs_path($0))` in `pcl`, a
# `$script_dir` in `pl2cl`, `$FindBin::RealBin` in `runpcl` / the sweep /
# `pclperl-for-tests`, `dirname(abs_path(dirname($0)))` in `tools/runt` and
# `tools/clt`, and a regex on the runtime's path in PCLSbcl — which agreed
# only because every caller happens to sit at the checkout root or one level
# under it.  An INSTALLED tree (<prefix>/lib/pcl, reached through a wrapper in
# <prefix>/bin, possibly through a symlinked bin directory) is exactly where
# that accident stops being free.
#
# THE BOOTSTRAP, said out loud because it cannot be removed: a script cannot
# ask this function anything until it has FOUND this file, which lives in the
# tree it is asking about.  So one line per script stays — `use lib
# "$FindBin::RealBin/tools/lib"`, or "$RealBin/lib" for a script in tools/.
# What must not happen is a SECOND rule growing beside it: the bootstrap finds
# tools/lib, root() answers every later question, and Pl/t/pcl-root-01.t
# asserts the two agree for every caller.  (`pl2cl` is the one caller that
# loads this file BY PATH rather than through @INC: its own @INC is emitted
# into every program preamble as *p-core-inc-dirs*, so a `use lib` there would
# change the compiler's output.)
#
# THE RULE, in order:
#   1. $PCL_ROOT when set and non-empty — explicit ALWAYS wins, the same rule
#      perl_suite_t follows.  Set but unverifiable is a DIE, never a quiet
#      fall-back to the derived answer: an override that is silently ignored
#      is how a run measures a tree the operator did not mean.
#   2. otherwise the directory of the CALLER's real path (abs_path, so a
#      symlinked bin/ entry resolves to the tree), then its PARENT — exactly
#      two candidates, because PCL ships scripts at two depths (<root>/pcl and
#      <root>/tools/runt).  Not a walk to /: that would answer with whatever
#      checkout happens to be above, which is worse than dying.
#   3. a candidate is the root only if cl/pcl-runtime.lisp is THERE.
#   4. nothing verified: die naming every candidate tried (rule 12).

sub _is_root { my ($d) = @_; return defined $d && length $d && -f "$d/cl/pcl-runtime.lisp" }

# The two candidates for a caller whose real path is HINT (its $0, its
# $FindBin::RealBin, or any file in the tree): the directory it is in, and
# that directory's parent.
sub _root_candidates {
    my ($hint) = @_;
    return () unless defined $hint && length $hint;
    my $abs = Cwd::abs_path($hint);
    return () unless defined $abs && length $abs;
    my $dir = -d $abs ? $abs : dirname($abs);
    my $up  = dirname($dir);
    return $dir eq $up ? ($dir) : ($dir, $up);
}

# The root that OWNS a given path, or undef — the derivation only, never
# $PCL_ROOT.  This is a different question from root(): PCLSbcl asks it about
# a runtime file it was handed ("which install does THIS runtime belong to",
# whose answer is where the installed pcl.core would be), and an environment
# override naming some other tree must not answer it.  undef is a real answer
# here — "no PCL tree above this path" means "no installed core", which is
# what a checkout looks like — so this one does not die.
sub root_of {
    my ($path) = @_;
    for my $c (_root_candidates($path)) { return $c if _is_root($c) }
    return undef;
}

# The root of the tree the CALLER belongs to, or a die naming what was tried.
sub root {
    my ($hint) = @_;
    my @tried;
    my $env = $ENV{PCL_ROOT};
    if (defined $env && length $env) {
        my $r = _trim_slashes($env);
        return $r if _is_root($r);
        push @tried, "$r  (\$PCL_ROOT)";
    }
    else {
        for my $c (_root_candidates($hint)) {
            return $c if _is_root($c);
            push @tried, "$c  (derived from " . (defined $hint ? $hint : '(nothing)') . ")";
        }
    }
    # An unusable $PCL_ROOT reports what the derivation WOULD have said, so the
    # two candidates are on the screen side by side.
    push @tried, map { "$_  (would have been derived from " . (defined $hint ? $hint : '(nothing)') . ")" }
                 _root_candidates($hint)
        if defined $env && length $env;
    die "PCLPaths: cannot find the PCL tree (no cl/pcl-runtime.lisp in any candidate).\n"
      . join('', map { "    tried: $_\n" } @tried)
      . "Set PCL_ROOT to the root of a PCL checkout or installation.\n";
}

# ---------------------------------------------------------------- cache root
#
# THE root of every per-user cache PCL writes: the cached module transpiles
# under modules/, the saved cores under core/, the transpiler's prototype memo
# under proto/, the XS artifacts under xs/.
#
#   $PCL_CACHE_DIR when it is set and non-empty, else <home>/.pcl-cache
#
# where <home> is $HOME, falling back to the passwd entry of the running uid
# (and, if even that is unknown, the current directory — a cache is a
# convenience, never a reason to die).  Trailing slashes are trimmed so the
# answer concatenates cleanly with "/core", "/proto", "/modules".
#
# READ AT CALL TIME, in the process that uses it — never memoised into a saved
# artifact.  The runtime spells exactly this in %p-default-cache-dir
# (cl/pcl-runtime.lisp), from an sb-ext:*init-hooks* entry, because its own
# value used to be a defparameter initform evaluated when a saved CORE was
# built: $PCL_CACHE_DIR was then a lie for the module cache, and a system-wide
# core built by root would have sent every user's modules to /root/.pcl-cache
# (task #1303).  The two spellings are compared by Pl/t/module-fasl-cache-01.t.
sub cache_root {
    my $env = $ENV{PCL_CACHE_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    my $home = $ENV{HOME};
    $home = eval { (getpwuid($<))[7] } if !defined $home || !length $home;
    $home = '.' if !defined $home || !length $home;
    return _trim_slashes($home) . '/.pcl-cache';
}

# ------------------------------------------------------- the Rosetta corpus
#
# Where tools/rosetta-corpus keeps the held-out corpus it rebuilds (task
# #2104, s543o; docs/rosetta-plan.md section 2):
#
#   $PCL_ROSETTA_DIR when it is set and non-empty, else <cache_root>/rosetta
#
# BESIDE THE MODULE CACHE, outside every checkout: the corpus is GFDL text that
# is never checked in, and every worktree on a machine measures the one copy.
# It is not a cache -- `pcl --clear-cache` names its own four directories and
# leaves it alone -- but it is REBUILDABLE: a hand `rm -rf ~/.pcl-cache/*`
# removes it, `tools/rosetta-corpus verify` then says so, and `build` makes
# it again from the pinned commit.
sub rosetta_dir {
    my $env = $ENV{PCL_ROSETTA_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/rosetta';
}

# The second held-out corpus, the Perl Weekly Challenge sample (s544c;
# docs/rosetta-plan.md section 7): `tools/rosetta-corpus --corpus pwc`.  The
# same rule as rosetta_dir, beside it:
#
#   $PCL_PWC_DIR when it is set and non-empty, else <cache_root>/pwc
#
# The programs are their authors' text and are never checked in; `build`
# rebuilds the sample from the pinned commit.
sub pwc_dir {
    my $env = $ENV{PCL_PWC_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/pwc';
}

# The third, the second KIND of program from the same repository: scripts that
# refer to input (s545d; docs/rosetta-plan.md section 8): `tools/rosetta-corpus
# --corpus pwcin`.  Its programs live here; its clone is pwc_dir's (one fetch).
#
#   $PCL_PWCIN_DIR when it is set and non-empty, else <cache_root>/pwcin
sub pwcin_dir {
    my $env = $ENV{PCL_PWCIN_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/pwcin';
}

# The fresh draw of the first kind of script: those that name `$0` (s554d;
# docs/rosetta-plan.md section 7): `tools/rosetta-corpus --corpus pwcz`.  Its
# clone is pwc_dir's.
#
#   $PCL_PWCZ_DIR when it is set and non-empty, else <cache_root>/pwcz
sub pwcz_dir {
    my $env = $ENV{PCL_PWCZ_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/pwcz';
}

# The fresh draw of the scripts that refer to input, fed (s554d;
# docs/rosetta-plan.md section 8): `tools/rosetta-corpus --corpus pwcfed`.
#
#   $PCL_PWCFED_DIR when it is set and non-empty, else <cache_root>/pwcfed
sub pwcfed_dir {
    my $env = $ENV{PCL_PWCFED_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/pwcfed';
}

# The fresh draw of the first kind of script behind the per-author cap (s556d,
# #8458; docs/rosetta-plan.md section 7j): `tools/rosetta-corpus --corpus pwcb`.
# Its clone is pwc_dir's.
#
#   $PCL_PWCB_DIR when it is set and non-empty, else <cache_root>/pwcb
sub pwcb_dir {
    my $env = $ENV{PCL_PWCB_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/pwcb';
}

# The fourth, a third KIND of program: a random sample of pure-Perl CPAN
# distributions' own tests (s547a; docs/rosetta-plan.md section 9):
# `tools/rosetta-corpus --corpus cpanr`.  The pinned index (the frame), the
# fetched tarballs, the walk's state and the admitted distributions live here.
#
#   $PCL_CPANR_DIR when it is set and non-empty, else <cache_root>/cpanr
sub cpanr_dir {
    my $env = $ENV{PCL_CPANR_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanr';
}

# The fifth, a fourth KIND of program: CPAN distributions whose WHOLE dependency
# closure is pure Perl, their own tests run with the closure on @INC (s551f;
# docs/rosetta-plan.md section 10): `tools/rosetta-corpus --corpus cpand`.  Its
# walk reads the fourth's frame, journal and kept tarballs (cpanr_dir); the
# candidates' and dependencies' tarballs it fetches itself, its journal, the
# admitted distributions and their dependencies live here.
#
#   $PCL_CPAND_DIR when it is set and non-empty, else <cache_root>/cpand
sub cpand_dir {
    my $env = $ENV{PCL_CPAND_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpand';
}

# The sixth, the FRESH DRAW of the third kind: CPAN distributions of the part of
# the fourth's order no corpus had read (s553d; docs/rosetta-plan.md section 9):
# `tools/rosetta-corpus --corpus cpanrb`.  It reads the fourth's pinned frame in
# place (cpanr_dir); the tarballs it fetches, its journal and its admitted
# distributions live here.
#
#   $PCL_CPANRB_DIR when it is set and non-empty, else <cache_root>/cpanrb
sub cpanrb_dir {
    my $env = $ENV{PCL_CPANRB_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanrb';
}

# The SECOND FRESH DRAW of the third kind, on the next part of the same order
# (s555c; docs/rosetta-plan.md section 9): `tools/rosetta-corpus --corpus cpanrc`.
#
#   $PCL_CPANRC_DIR when it is set and non-empty, else <cache_root>/cpanrc
sub cpanrc_dir {
    my $env = $ENV{PCL_CPANRC_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanrc';
}

# DRAW ROUND 1 OF THE BUDGET for the third kind, on the next part of the same order
# (s556r1; docs/rosetta-plan.md section 9): `tools/rosetta-corpus --corpus cpanrd`.
#
#   $PCL_CPANRD_DIR when it is set and non-empty, else <cache_root>/cpanrd
sub cpanrd_dir {
    my $env = $ENV{PCL_CPANRD_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanrd';
}

# DRAW ROUND 2 OF THE BUDGET for the third kind, on the last part of the same order
# (s558r1; docs/rosetta-plan.md section 9): `tools/rosetta-corpus --corpus cpanre`.
#
#   $PCL_CPANRE_DIR when it is set and non-empty, else <cache_root>/cpanre
sub cpanre_dir {
    my $env = $ENV{PCL_CPANRE_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanre';
}

# The FRESH DRAW of the fourth kind: CPAN distributions with a pure-Perl closure
# from the part of the order cpanrb walked (s555d; docs/rosetta-plan.md section
# 10): `tools/rosetta-corpus --corpus cpandb`.  It reads cpanr's frame, cpanrb's
# journal and the earlier walks' kept tarballs in place.
#
#   $PCL_CPANDB_DIR when it is set and non-empty, else <cache_root>/cpandb
sub cpandb_dir {
    my $env = $ENV{PCL_CPANDB_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpandb';
}

# The SECOND FRESH DRAW of the fourth kind, from the part of the order cpanrc
# walked (s556r2; docs/rosetta-plan.md section 10): `tools/rosetta-corpus
# --corpus cpandc`.  It reads the earlier walks' stores in place, as cpandb does.
#
#   $PCL_CPANDC_DIR when it is set and non-empty, else <cache_root>/cpandc
sub cpandc_dir {
    my $env = $ENV{PCL_CPANDC_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpandc';
}

# DRAW ROUND 2 of the fourth kind, from the part of the order cpanrd walked
# (s558r2; docs/rosetta-plan.md section 10): `tools/rosetta-corpus --corpus
# cpandd`.  It reads the earlier walks' stores in place, as cpandb does.
#
#   $PCL_CPANDD_DIR when it is set and non-empty, else <cache_root>/cpandd
sub cpandd_dir {
    my $env = $ENV{PCL_CPANDD_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpandd';
}

# The fifth KIND of program: CPAN distributions whose closure reaches XS, nothing
# built (s553x; docs/rosetta-plan.md section 11): `tools/rosetta-corpus --corpus
# cpanx`.  It reads cpand's journal and both kept tarball stores in place.
#
#   $PCL_CPANX_DIR when it is set and non-empty, else <cache_root>/cpanx
sub cpanx_dir {
    my $env = $ENV{PCL_CPANX_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanx';
}

# The FRESH DRAW of the fifth kind (s555x; docs/rosetta-plan.md section 11g):
# `tools/rosetta-corpus --corpus cpanxb`, the next positions of cpanx's own
# candidate list.
#
#   $PCL_CPANXB_DIR when it is set and non-empty, else <cache_root>/cpanxb
sub cpanxb_dir {
    my $env = $ENV{PCL_CPANXB_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanxb';
}

# The SECOND FRESH DRAW of the fifth kind (s558x; section 11h):
# `tools/rosetta-corpus --corpus cpanxc`, the positions after cpanxb's.
#
#   $PCL_CPANXC_DIR when it is set and non-empty, else <cache_root>/cpanxc
sub cpanxc_dir {
    my $env = $ENV{PCL_CPANXC_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/cpanxc';
}

# The CONFINED runs' own cache root (s544c; tools/lib/PCLConfine.pm): a program
# nobody vetted runs under bubblewrap with PCL_CACHE_DIR pointed here, never at
# the cache an unconfined run loads compiled code from.
#
#   $PCL_CONFINED_DIR when it is set and non-empty, else <cache_root>/confined
#
# One root for every confined corpus, so the confined Rosetta run warms it for
# the fresh sample's run.  Nothing unconfined reads it.
sub confined_dir {
    my $env = $ENV{PCL_CONFINED_DIR};
    return _trim_slashes($env) if defined $env && length $env;
    return cache_root() . '/confined';
}

# Where cache_root's answer came from — 'env' or 'default'.  `pcl --cache-info`
# prints it, because "PCL did not notice my change" is usually a cache in a
# place the user did not expect.
sub cache_root_source {
    my $env = $ENV{PCL_CACHE_DIR};
    return (defined $env && length $env) ? 'env' : 'default';
}

# ------------------------------------------------------- cache root: safety
#
# A cached module is a FASL — compiled code PCL loads and RUNS — so the cache
# root is created 0700 and one anybody else could write to is REFUSED (task
# #1300, F8).  THE ROOT IS THE GATE and only the root is asked: with it at
# 0700 no other user can traverse into it, whatever the modes inside say.
# The runtime spells the same two questions in %p-cache-dir-problem
# (cl/pcl-runtime.lisp), and the limits of a mode check are written down once,
# in docs/ir-spec.md §9.2b.

# NIL when DIR is a safe place to keep compiled code, else the reason, NAMING
# the value (rule 12).  A directory that does not exist is not a problem — it
# is created 0700 below.
sub cache_dir_problem {
    my ($dir) = @_;
    my @st = stat $dir;
    return undef unless @st;
    return "it is owned by uid $st[4], not by you (uid $>)" if $st[4] != $>;
    return sprintf("it is group- or world-writable (mode %04o)", $st[2] & 07777)
        if $st[2] & 0022;
    return undef;
}

# The cache root, created 0700 if missing, refused LOUDLY if unsafe.  Every
# Perl-side writer of a cache file calls this first; the check itself is two
# stat(2) questions and is asked once per process.
my $CHECKED;
sub ensure_cache_root {
    my $root = cache_root();
    if (!-d $root) {
        require File::Path;
        eval { File::Path::make_path($root, { mode => 0700 }) };
    }
    return $root if $CHECKED;
    my $problem = cache_dir_problem($root);
    die "PCL: refusing to use the cache directory $root: $problem. "
      . "A cached module is compiled code, so PCL keeps its cache private. "
      . "Fix it with: chmod 700 $root -- or set PCL_CACHE_DIR to a directory "
      . "you own\n"
        if $problem;
    $CHECKED = 1;
    return $root;
}

# ── THE @INC A PCL PROGRAM STARTS WITH (task #2462, ir-spec §9) ─────────────
# perl's ORDER: the -I entries (command-line order), then PERL5LIB, then
# PCL's shim lib/ (it plays the part of perl's own library for the modules it
# replaces), then perl's own directories.  The PCL TREE itself is not a
# library: its root (which pl2cl puts on its own @INC to find Pl/) and
# tools/lib are removed, and so is vendor/PPI/lib (PCL's own PPI, which
# Pl::VendorPPI puts on the COMPILER's @INC only, s527a -- by the root's spelling AND by the loader's own $Pl::VendorPPI::LIB), so `require
# Pl::Parser` from a user program dies as
# it does under perl.  ONE derivation for its three readers: pl2cl's program
# preamble, the transpiler's module resolver (Pl::Parser inc_paths), and
# `pcl`'s script-cache seed -- they must agree or a module is parsed from one
# file and loaded from another.
#
# @INC is the caller's own (the perl that runs pl2cl sees -I and PERL5LIB in
# perl's order already).  "perl's own directories" are the %Config ones
# (perl_builtin_inc_dirs); the shim goes in front of the FIRST of them, or at
# the end when none is present.  Only an ABSOLUTE entry naming the tree is
# dropped: `-I .` run from inside a checkout is the user's "." and stays.
# Entries are kept whether or not they exist (perl keeps them too); a code
# ref or an empty string has no directory spelling and is skipped.
sub perl_builtin_inc_dirs {
    my @d;
    for my $k (qw(sitearchexp sitelibexp vendorarchexp vendorlibexp
                  archlibexp privlibexp)) {
        my $v = $Config{$k};
        push @d, $v if defined $v && length $v;
    }
    push @d, grep { length } split /:/, ($Config{otherlibdirs} // '');
    return @d;
}

sub program_inc {
    my ($root, @inc) = @_;
    my $shim = "$root/lib";
    # The compiler's PPI library is ONE source: the entry Pl::VendorPPI put on
    # @INC ($Pl::VendorPPI::LIB, read as a package variable so this module
    # never loads the loader -- by its own spelling, because the loader finds
    # its root through its OWN real path: reached through a symlinked Pl/ (or
    # an -I of another tree), it names a vendor dir that is not
    # "$root/vendor/PPI/lib").  THAT ONE ENTRY is dropped, and only when the
    # loader inserted it ($Pl::VendorPPI::ADDED) -- never a directory the
    # CALLER named (task #4987).  A program may `use lib` that very directory
    # (a program built on PCL's vendored PPI): dropping the caller's entry sent
    # the module transpile to ANOTHER PPI (site_perl's, or none: `missing`),
    # the runtime then saw every PPI dependency "moved" (#1860's R2) and every
    # run re-transpiled the whole library, 98-116 s a run.
    no warnings 'once';
    my $vend = ($Pl::VendorPPI::ADDED && defined $Pl::VendorPPI::LIB)
             ? $Pl::VendorPPI::LIB : undef;
    my %tree = map { (_canon_dir($_) => 1) } ($root, $shim, "$root/tools/lib");
    my %builtin = map { (_canon_dir($_) => 1) } perl_builtin_inc_dirs();
    my (@out, $placed);
    for my $d (@inc) {
        next if !defined $d || ref $d || !length $d;
        if (defined $vend && $d eq $vend) { undef $vend; next }   # once
        next if $d =~ m{\A/} && $tree{_canon_dir($d)};
        if (!$placed && $builtin{_canon_dir($d)}) {
            push @out, $shim if -d $shim;
            $placed = 1;
        }
        push @out, $d;
    }
    push @out, $shim if !$placed && -d $shim;
    return @out;
}

# A directory's comparison key: its real path when it exists, else the
# spelling without trailing slashes.
sub _canon_dir {
    my ($d) = @_;
    my $r = -d $d ? Cwd::abs_path($d) : undef;
    return defined $r ? $r : _trim_slashes($d);
}

# "/tmp/x/" -> "/tmp/x"; "/" -> "" (so "$root/core" is "/core", not "//core").
sub _trim_slashes {
    my ($p) = @_;
    $p =~ s{/+\z}{};
    return $p;
}

1;
