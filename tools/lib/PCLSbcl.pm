# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLSbcl;
# The ONE place that builds the SBCL command line a PCL runner spawns.
#
# WHY THIS EXISTS (task #344, found by #324 in s399).  The runners that start
# SBCL to run transpiled code — the gate (Pl/t/PCLCore.pm), the sweep
# (tools/sweep-perl-tests.pl), the companion suite (tools/run-perl-suite.pl),
# ./runpcl, tools/pclperl-for-tests and (since s439) ./pcl — each used to
# hand-write its own option string.  They must
# agree about everything that changes what PCL *is* while a test runs (stack
# size, which libraries are loaded, the cache setting), and they agreed only by
# hand.  When one drifts, the difference reads as a PCL bug in whichever
# measurement is the odd one out:
#
#   * s399/#324: run-perl-suite.pl had NO --control-stack-size, so the
#     companion suite ran PCL on SBCL's 2 MB default while every other
#     measurement used 512 MB.  Four files died `control-stack-exhausted`
#     THERE and nowhere else; one had its snapshot row blaming `(?{ CODE })`
#     and a task filed against the wrong cause.  The probes in that task did
#     not reproduce because they went through ./runpcl, which had the flag.
#   * earlier: the sweep's `--load` of cl/pcl-test.lisp was the same shape.
#
# So: the prefix — everything between `sbcl` and the caller's own --load/--eval
# arguments — is built here, once.  Callers still choose WHAT to load; they no
# longer choose the stack size, the banner flags, or the --core placement.
#
# NB: --core is a C RUNTIME option and must precede the toplevel options, or
# SBCL aborts with "C runtime option --core in the middle of Lisp options".
use strict;
use warnings;
use Exporter 'import';
use Cwd        qw(abs_path);
use Digest::SHA qw(sha1_hex);
use File::Basename qw(dirname);
use Fcntl      qw(:flock);
use File::Path qw(make_path);
our @EXPORT_OK = qw(sbcl_prefix sbcl_prefix_str cached_core core_cache_dir clear_cached_cores exit_like core_build_command
                    resolve_heap machine_heap machine_facts nursery_form);

# Control stack, MB.  PCL recurses deeply in both the compiler and the runtime;
# SBCL's 2 MB default is not enough (#324).  Changing the value is a decision
# about all four runners at once, which is the point of it living here.
our $STACK_MB = 512;

# Thread-local storage slots (#6704).  SBCL gives a symbol one slot when it is
# dynamically bound -- or when compiled code tests `boundp` of it as a
# constant -- for good; at 4,096 (SBCL's default) the next one HALTS the image
# ("Thread local storage exhausted", a C-runtime fatal error).  The cell
# macros take no slot since s552e, so what is left is the really-bound
# specials: the runtime's own (the core uses 565) and `$a` / `$b` in every
# package with a general sort block.  A slot costs 8 bytes per thread, written
# at thread start: measured s552e on hello, RSS 33.5 MB at 4,096, 33.6 at 8,192
# (within noise), 34.5 at 65,536 (+1 MB: two threads, the main one and SBCL's
# finalizer), start-up unchanged at all three.  A RUNTIME option like --core
# and --control-stack-size: it must come before --non-interactive or SBCL
# aborts ("C runtime option --tls-limit in the middle of Lisp options").
# Accepted with a saved core on 2.5.2 (the floor) and 2.6.0.
# 8,192 and not 65,536: member 1 leaves real programs at 565-1,186 slots (about
# 7x headroom), and 65,536 buys nothing a measured program needs for its +1 MB
# (nursery GC time does not move with the limit).  `tls_limit` / PCL_TLS_LIMIT
# raise it for one run: the not-supported ns-tls-slots entry names it.
our $TLS_LIMIT = 8192;

# Dynamic space (the GC'd heap), MB.  undef = EMIT NO FLAG, i.e. SBCL's own
# default (1 GB on this build) — which is what every runner spawned before this
# existed, so an unset knob leaves all five command lines byte-identical
# (PCL_SHOW_SBCL=1 is the proof).
#
# WHY IT IS A PER-CALL OVERRIDE AND NOT A RAISED DEFAULT (task #1590).  One
# companion file, re/pat_advanced.t, compiles to a 296 KB emission and sits at
# 97.9 % of the 1 GB default while SB-REGALLOC packs one enormous top-level
# form; ~26 extra lines in a module it `require`s tipped it into "Heap
# exhausted" and cost the file all 1680 of its rows.  But the gate runs EIGHT
# SBCLs at once on a 12 GB box, so raising the default for everyone spends the
# machine on the 99.8 % of files that need nothing.  The need is per FILE, so
# the allowance is per file: baselines/perl-suite-heap.tsv (rel<TAB>MB<TAB>cause,
# read through PCLTimeouts like the timeout registry) names the file and the
# runner passes `dynamic_space_mb` for it alone.  PCL_DYNAMIC_SPACE_MB is the
# same knob from the environment, so a CHILD PCL (tools/pclperl-for-tests)
# inherits its parent file's allowance without a second plumbing path.
#
# THE DRIVER IS THE EXCEPTION (task #5518): a program run by `pcl` gets a heap
# sized from the machine (machine_heap below), because perl grows to what the
# machine has.  The instruments do not: a verdict must not depend on the
# machine, and a runaway test must still end at 1 GB.  docs/caching.md 1c.
our $DYNAMIC_SPACE_MB;

# The heap every PCL figure was measured under, MB: SBCL's default on the
# development box and the smallest one an SBCL build ships with.  Two rules use
# it.  A machine at or below it gets no flag; and a driver start with a larger
# heap keeps the COLLECTOR parameters of this size (nursery_form).
our $BASE_HEAP_MB = 1024;

# The largest heap the machine policy asks for, MB.  The bound was written
# before the measurement (#5518): the largest power of two at which starting
# `print "hi\n"` costs at most 10 ms of CPU and 20 MB of RSS more than at
# $BASE_HEAP_MB.  What grows is SBCL's GC card table, about 1 MB per GB,
# written whole at start (coreparse.c, gc_allocate_ptes).
# 16,384 meets the bound ON THE LINE, not with room: +8 to +10 ms, and +19.2 MB
# in the table that set it, +19.8 / +20.2 MB with both cores dropped from the
# page cache, +26.7 MB in a run without that.  What goes over is file pages of
# the core mapped from the page cache, shared and not taken from the machine;
# the private cost is the 16 MB card table (docs/caching.md 1c).
our $HEAP_CAP_MB = 16384;

# What a start needs of the address space BESIDE the heap, MB, for a run under
# `ulimit -v`.  Measured: 1,300 (two 512 MB control stacks, SBCL's fixed
# spaces, the libraries); the rest is room for the program's own children and
# buffers.
our $ADDRESS_RESERVE_MB = 2048;

# The arguments between `sbcl` and the caller's own --load/--eval, as a LIST.
#   core mode:    --core <core> --control-stack-size N --tls-limit 8192 --noinform --non-interactive
#   source mode:  --control-stack-size N --tls-limit 8192 --noinform --non-interactive --load <runtime>
#
# Options:
#   runtime  => path to cl/pcl-runtime.lisp (source mode; omit to load nothing)
#   core     => path to a saved core, or '' / undef for source mode
#   env_core => 1: take the core from $ENV{PCL_TEST_CORE} when it is fresher
#               than the runtime (the gate's contract — a hand-set stale core
#               can never mask a runtime edit).  An explicit `core` wins.
#   stack_mb => override $STACK_MB for this call
#   dynamic_space_mb => --dynamic-space-size for this call (MB; see
#               $DYNAMIC_SPACE_MB above).  The order is resolve_heap's.  A
#               malformed value here or in $DYNAMIC_SPACE_MB (a registry row)
#               emits NO flag, because a malformed allowance must not silently
#               become a different heap size than the one written down; a
#               malformed PCL_DYNAMIC_SPACE_MB is a user's typo and DIES.
#   driver   => 1: this is `pcl` starting a user's program.  The heap is sized
#               from the machine when nothing else names one, the core is the
#               one built for that size, and a command line that carries a heap
#               also carries the nursery form (task #5518).
#   tls_limit => --tls-limit for this call (slots; see $TLS_LIMIT above).  Falls
#               back to $ENV{PCL_TLS_LIMIT}, then $TLS_LIMIT.  A value that is not a
#               positive integer DIES naming where it came from: unlike the heap
#               allowance (a per-file registry row), this is a user's knob, and a
#               typo must not silently run at a different limit.  An EMPTY
#               PCL_TLS_LIMIT is unset (the shell's `VAR= cmd').
#
# RESOLUTION ORDER for the core (first hit wins):
#   1. an explicit `core`                      (the caller knows best)
#   2. $ENV{PCL_TEST_CORE}, when `env_core`    (the gate's contract, freshness-checked)
#   3. the INSTALLED core <root>/pcl.core      (tools/install-pcl's product, below)
#   4. the CACHED core                          (built once per runtime change, below)
#   5. source mode: --load <runtime>            (the fallback; PCL_NO_CORE=1 forces it)
# PCL_NO_CORE=1 skips 4 — no cache is built or used; a checkout then runs the
# runtime from source — and leaves the explicit asks and the INSTALLED core
# alone (that one is an install's product, not a cache).
#
# THE INSTALLED CORE (task #277).  `tools/install-pcl` compiles the runtime
# into <installed-root>/pcl.core at install time — the USER-ruled model, the
# same one the XS bridge uses: the compile happens once, on the target machine,
# never inside a user's program.  So when a runner asks for source mode and a
# core is sitting beside the runtime's directory, that core IS the install and
# is used.  The freshness test is the same one PCL_TEST_CORE gets, so a core
# older than the runtime next to it is ignored rather than trusted — in a
# CHECKOUT there is no pcl.core at all, which is why this cannot change what
# any development runner spawns (verify with PCL_SHOW_SBCL=1).
sub sbcl_prefix {
    my (%o) = @_;
    # --dynamic-space-size is a C RUNTIME option like --core and
    # --control-stack-size, so it goes in that run of flags, never after
    # --noinform/--non-interactive.
    my $machine = $o{driver} ? machine_heap(machine_facts()) : undef;
    my ($heap, $heap_from) = resolve_heap(%o, machine => $machine);
    my ($tls, $tls_from) = defined $o{tls_limit}         ? ($o{tls_limit}, 'tls_limit')
                         : length($ENV{PCL_TLS_LIMIT} // '') ? ($ENV{PCL_TLS_LIMIT}, 'PCL_TLS_LIMIT')
                         :                               ($TLS_LIMIT, '$TLS_LIMIT');
    die "PCL: $tls_from must be a positive integer (thread-local slots), not '$tls'\n"
        if $tls !~ /\A[1-9][0-9]*\z/;
    my $core = $o{core};
    if ($o{env_core} && !(defined $core && length $core)) {
        my $c = $ENV{PCL_TEST_CORE};
        $core = $c if $c && $c ne '1' && -f $c && _fresh($c, $o{runtime});
    }
    $core = _installed_core($o{runtime}) unless defined $core && length $core;
    if (!$ENV{PCL_NO_CORE} && !(defined $core && length $core)) {
        my $size = $machine ? $machine->{core_mb} : undef;
        $core = cached_core($o{runtime}, heap_mb => $size) if defined $size;
        if (!defined $core || !length $core) {
            # The driver's core could not be built at the machine's size, so an
            # SBCL of that size does not start here: run as the instruments do.
            undef $heap if defined $size && $heap_from eq 'machine';
            $core = cached_core($o{runtime});
        }
    }
    my $pin  = $o{driver} ? nursery_form($heap) : undef;
    my @base = ('--control-stack-size', $o{stack_mb} // $STACK_MB,
                '--tls-limit', $tls,
                (defined $heap ? ('--dynamic-space-size', $heap) : ()),
                '--noinform', '--non-interactive',
                (defined $pin ? ('--eval', $pin) : ()));
    return ('--core', $core, @base) if defined $core && length $core;
    return (@base, defined $o{runtime} ? ('--load', $o{runtime}) : ());
}

# THE ONE HEAP RESOLVER: (MB or undef = no flag, where the answer came from).
# First hit wins: the call's own `dynamic_space_mb`, the companion's per-file
# $DYNAMIC_SPACE_MB, the user's PCL_DYNAMIC_SPACE_MB, and -- only for a caller
# that passes `machine`, i.e. the driver -- the machine policy.
sub resolve_heap {
    my (%o) = @_;
    my $row = $o{dynamic_space_mb} // $DYNAMIC_SPACE_MB;
    return $row =~ /\A[1-9][0-9]*\z/ ? ($row, 'allowance') : (undef, 'default')
        if defined $row;
    my $env = $ENV{PCL_DYNAMIC_SPACE_MB} // '';
    if (length $env) {                    # EMPTY is unset (the shell's `VAR= cmd')
        die "PCL: PCL_DYNAMIC_SPACE_MB must be a positive integer (the heap in MB), not '$env'\n"
            if $env !~ /\A[1-9][0-9]*\z/;
        return ($env, 'variable');
    }
    return ($o{machine}{mb}, 'machine') if $o{machine} && defined $o{machine}{mb};
    return (undef, 'default');
}

# THE MACHINE POLICY (#5518), a pure function of what machine_facts read, so
# every arm has a row in tools/t/sbcl-prefix.t.  Facts: os, meminfo and limits
# (the texts of the /proc files), overcommit, sysctl (bytes).  The answer:
#   mb      => the heap, or undef for "no flag" (what every run had before)
#   core_mb => the heap the driver's core is built for, or undef for the
#              instruments' core.  Under an address-space limit it is undef: a
#              size that differs from shell to shell must not name a third core.
#   why     => one phrase for `pcl --cache-info`
# It never dies: an answer it cannot read is "no flag".
sub machine_heap {
    my (%f) = @_;
    my $none = sub { return { mb => undef, core_mb => undef, why => $_[0] } };
    my $phys;                                                  # MB
    if ($f{os} eq 'linux') {
        $phys = int($1 / 1024) if ($f{meminfo} // '') =~ /^MemTotal:\s+([0-9]+) kB/m;
    }
    else {
        $phys = int($1 / (1024 * 1024)) if ($f{sysctl} // '') =~ /\A\s*([0-9]+)\s*\z/;
    }
    return $none->('the memory of this machine cannot be read') if !$phys;
    # Strict overcommit: the kernel refuses a reservation it could not back.
    return $none->('vm.overcommit_memory is 2') if ($f{overcommit} // '') =~ /\A\s*2\s*\z/;
    return $none->("the machine has $phys MB") if $phys <= $BASE_HEAP_MB;
    my $mb = $phys < $HEAP_CAP_MB ? $phys : $HEAP_CAP_MB;
    if (($f{limits} // '') =~ /^Max address space\s+([0-9]+)\s/m) {
        my $room = int($1 / (1024 * 1024)) - $ADDRESS_RESERVE_MB;
        if ($room < $mb) {
            return $none->('the address-space limit leaves no room for more')
                if $room <= $BASE_HEAP_MB;
            return { mb => $room, core_mb => undef, why => 'the address-space limit' };
        }
    }
    return { mb => $mb, core_mb => $mb,
             why => $mb == $phys ? "the machine's memory" : "the cap; the machine has $phys MB" };
}

# What machine_heap reads: three small /proc files on Linux.  Elsewhere nothing
# is read, so the policy answers "no flag", SBCL's default.  Its sysctl arm
# (hw.memsize on macOS; hw.physmem64, hw.physmem on the BSDs) is written and
# tested as a pure function; it is switched on HERE by the macOS leg of #2196.
sub machine_facts {
    my %f = (os => $^O);
    if ($^O eq 'linux') {
        my %path = (meminfo => '/proc/meminfo', limits => '/proc/self/limits',
                    overcommit => '/proc/sys/vm/overcommit_memory');
        for my $k (keys %path) {
            open my $fh, '<', $path{$k} or next;
            local $/;
            $f{$k} = <$fh>;
        }
    }
    return %f;
}

# A LARGER HEAP MUST NOT MEAN A LARGER NURSERY (#5518).  At every start SBCL's
# gc_allocate_ptes (coreparse.c) derives two collector parameters from the
# dynamic space: bytes_consed_between_gcs = size / 20, and for each generation
# bytes_consed_between_gc = that / HIGHEST_NORMAL_GENERATION.  At 13 GB the
# nursery is 661 MB, and a program that keeps nothing used 751 MB where it uses
# 86 at 1 GB.  This form gives both the value they have at $BASE_HEAP_MB.
# (setf bytes-consed-between-gcs) also moves the FIRST trigger down (gc.lisp),
# so the form holds from the first collection.  undef: the heap is not larger.
sub nursery_form {
    my ($heap) = @_;
    return undef if !defined $heap || $heap <= $BASE_HEAP_MB;
    my $bytes = int($BASE_HEAP_MB * 1024 * 1024 / 20);
    return "(let ((n $bytes)) (setf (sb-ext:bytes-consed-between-gcs) n)"
         . ' (dotimes (g sb-vm:+pseudo-static-generation+)'
         . ' (setf (sb-ext:generation-bytes-consed-between-gcs g)'
         . ' (floor n sb-vm:+highest-normal-generation+))))';
}

# <root>/pcl.core for an INSTALLED tree, whose shape is <root>/cl/<runtime>.
# The root comes from PCLPaths::root_of — the ONE root derivation (task
# #1302), which was a fifth hand-written spelling here (a `(.*)/cl/[^/]+`
# regex).  root_of asks the question this call means: "which PCL tree owns
# THIS runtime file", verified by cl/pcl-runtime.lisp actually being there,
# and deliberately NOT consulting $PCL_ROOT — an override naming some other
# tree must not decide where a handed-in runtime's core lives.  undef is a
# real answer: it is what a checkout (no pcl.core) looks like.
sub _installed_core {
    my ($runtime) = @_;
    return undef unless defined $runtime && length $runtime;
    require PCLPaths;
    my $root = PCLPaths::root_of($runtime);
    return undef unless defined $root;
    my $core = "$root/pcl.core";
    return (-f $core && _fresh($core, $runtime)) ? $core : undef;
}

# The same thing as a shell string, starting with `sbcl`.
#
# `quote`: whether PATH arguments are quotemeta'd (\Q..\E).  The three string
# callers disagreed about this before the move and the difference is preserved
# so that the #344 command lines are byte-identical to the ones they replace:
# run-perl-suite.pl quoted, the sweep and ./runpcl did not.  Nothing in the
# repo has a path with a shell metacharacter, so the unquoted callers work —
# but they would break on one, which is why quote => 1 is the default.
sub sbcl_prefix_str {
    my (%o) = @_;
    my $quote = exists $o{quote} ? delete $o{quote} : 1;
    my @args  = sbcl_prefix(%o);
    my %is_path;   # only the path arguments get quoted, never the flags
    for my $i (0 .. $#args - 1) {
        $is_path{$i + 1} = 1 if $args[$i] eq '--core' || $args[$i] eq '--load';
    }
    return join ' ', 'sbcl',
        map { $quote && $is_path{$_} ? quotemeta($args[$_]) : $args[$_] } 0 .. $#args;
}

# THE CACHED CORE (USER, s439): by default the runtime is kept COMPILED and
# CACHED.  `--load`ing cl/pcl-runtime.lisp compiles ~17k lines on EVERY sbcl
# spawn (~1.2 s); a saved core loads in ~3 ms.  tools/prove-core and
# tools/install-pcl already built cores for the gate and for an install; this
# makes the same thing the DEFAULT for every runner, in a checkout, with no
# step to remember: the first spawn builds the core, every later spawn uses it.
#
# WHY IT CANNOT GO STALE — the core's file NAME is its key:
#   <cache>/core/pcl-<path8>-<content12>.core
# where <path8> hashes the runtime's ABSOLUTE PATH (a core captures
# *pcl-runtime-directory* at load time, so two checkouts — main and a
# worktree — must never share one even when their runtimes are byte-identical),
# and <content12> hashes the runtime SOURCE plus `sbcl --version` (a core only
# starts on the SBCL that built it), the CONTENT of the cl/vendor/ tree beside
# it (the vendored cl-ppcre is compiled INTO the core, s481a), ~/.sbclrc's
# size+mtime (which can still make a FALLBACK copy of cl-ppcre visible when the
# vendored one is absent) and a format version.  Edit the runtime, replace the
# vendored library, upgrade SBCL, touch .sbclrc: the name changes and the next
# spawn builds a new core; the previous ones for that path are pruned.  Nothing is
# compared by mtime, so no "stale core masks a runtime edit" case exists —
# the failure tools/prove-core's per-run rebuild was designed against.
#
# What is IN the core: cl/pcl-runtime.lisp and what its load pulls in --
# cl-ppcre, which since s481a is VENDORED beside the runtime
# (cl/vendor/cl-ppcre/).  Vendored code is compiled INTO the core, so it is the
# second thing that can go stale, and the key hashes it too (_vendor_stamp
# below): swap the library and the next spawn builds a new core, exactly as
# editing the runtime does.  The extensions (pcl-pack / pcl-mro / pcl-warnings
# / pcl-xs) are loaded LAZILY at first use from *pcl-runtime-directory*, so
# they are read fresh from the tree and never need to invalidate the core;
# cl/pcl-test.lisp and cl/skip-registry.lisp are --load'ed by the callers after
# the prefix, as before.
#
# Concurrency: eight gate files starting at once on a cold cache take an
# flock on one lock per path; the first builds (~2 s), the rest wait and find
# the core.  The build is atomic (tmp + rename): a half-written core is never
# a core.  A FAILED build leaves a .failed marker so the next spawns do not
# each pay a failing build — it expires after an hour, and `pcl --make-core`
# (`cached_core(..., force => 1)`) ignores it.  Failure = source mode, once
# announced.  PCL_SHOW_SBCL=1 shows which core a runner spawns, as always.
# ONE CORE PER EXISTING RUNTIME PATH (task #1863).  The prune above removes
# older cores FOR THE SAME PATH, and that half works — but a core whose runtime
# PATH IS GONE it cannot even recognise, because `pathkey` is a hash and a hash
# is not invertible.  The agent-worktree workflow manufactures a path per
# worktree, so every finished tree left a ~49 MB core behind for ever: measured
# on this box, 154 cores / 7.2 GB, of which 151 / 7.03 GB had no runtime left.
# core/ was also the one cache directory `%p-cleanup-old-cache` never walks.
#
# So a core now carries a SIDECAR naming its runtime, `pcl-<pathkey>.path`, and
# the build-time prune removes a core whose named path is gone.  The sidecar is
# written at BUILD, and also by the first use of a core that predates this (one
# `-e` per spawn).  A core with NO sidecar and an mtime older than the age below
# is a legacy core of a tree that has not run since: a live tree stamps its
# sidecar the first time it is used, and a live tree still running code from
# before this change built its core within the week.
#
# THE CORE THIS RUN WOULD USE IS NEVER REMOVED, and an unreadable or empty
# sidecar is KEPT rather than guessed at — the cost of a wrong removal is a
# ~20 s rebuild for somebody else, which is exactly what this is here to avoid.
our $LEGACY_CORE_MAX_AGE = 7 * 24 * 3600;

# TWO CORES PER RUNTIME, AT MOST (task #5518).  SBCL's compiled code holds the
# WIDTH of the GC card table, a power of two that covers the heap.  Started with
# a heap that needs more bits than the core was saved with, SBCL patches every
# code object in the image (coreparse.c, compute_card_table_size and
# gengcbarrier_patch_code_range): +49 MB of RSS and 18 ms at each start.  So the
# core `pcl` starts is SAVED under the size it is started with.  Its name is the
# instruments' core's plus `-h<MB>`, the size rounded up to a power of two: every
# heap in that range needs the same width, and a kernel that reports a few MB
# more after an update must not rebuild it.  The instruments' core keeps the
# name and the build command it always had.
sub _heap_tag {
    my ($mb) = @_;
    return '' if !defined $mb;
    my $p = 1;
    $p *= 2 while $p < $mb;
    return "-h$p";
}

# The Lisp literal of the byte string S for a form on an SBCL command line
# (#8540).  The runtime's strings from and to the system are BYTES, one character
# per octet, but SBCL decodes its own command line as UTF-8 before a runtime
# loaded from source can say so: a string with a high byte is spelled in ASCII.
sub cl_literal {
    my ($s) = @_;
    return q{#.(map 'string #'code-char '(} . join(' ', unpack 'C*', $s) . '))'
        if $s =~ /[^\x00-\x7f]/;
    $s =~ s/([\\"])/\\$1/g;
    return qq{"$s"};
}

# The command that saves a core of RUNTIME into TMP, for the cache below and for
# tools/install-pcl.
sub core_build_command {
    my ($runtime, $tmp, $heap_mb) = @_;
    return join ' ', 'sbcl', (defined $heap_mb ? ('--dynamic-space-size', $heap_mb) : ()),
                     '--noinform', '--non-interactive',
                     '--load', quotemeta($runtime),
                     '--eval', quotemeta('(sb-ext:save-lisp-and-die ' . cl_literal($tmp) . ' :executable nil)');
}

our $CORE_KEY_VERSION = 2;    # bump when the key's ingredients change

# <cache>/core, where <cache> is PCLPaths::cache_root() — the ONE Perl-side
# reading of $PCL_CACHE_DIR (task #1303).  PCLPaths sits in this directory, so
# whatever @INC entry found this file finds it too.
sub core_cache_dir {
    require PCLPaths;
    return PCLPaths::cache_root() . "/core";
}

my %CORE_FOR;          # abs runtime path + heap tag -> core path (or '' = none), per process
my $SBCL_IDENTITY;     # `sbcl --version`, per process

# Options: force => 1 rebuilds; heap_mb => N asks for the DRIVER's core, saved
# under an N MB heap (undef: the instruments' core).
sub cached_core {
    my ($runtime, %opt) = @_;
    return undef unless defined $runtime && -f $runtime;
    # A saved core, like a fasl, is CODE: create the cache root 0700 and refuse
    # an unsafe one before either building a core there or loading one from it
    # (task #1300, F8).  Deliberately NOT inside an eval — the whole point of
    # the refusal is that it is loud, and swallowing it here would turn it into
    # a silent fall-back to source mode.
    require PCLPaths;
    PCLPaths::ensure_cache_root();
    my $abs = abs_path($runtime) // return undef;
    my $tag  = _heap_tag($opt{heap_mb});
    my $memo = "$abs$tag";
    return $CORE_FOR{$memo} || undef if exists $CORE_FOR{$memo} && !$opt{force};
    my $ident = _sbcl_identity();
    return $CORE_FOR{$memo} = '' unless defined $ident;    # no sbcl: nothing to build with
    my $content = do { local $/; open my $fh, '<:raw', $abs or return undef; <$fh> };
    my $pathkey = substr(sha1_hex($abs), 0, 8);
    my $ckey    = substr(sha1_hex(join "\0", $content, $ident, _sbclrc_stamp(),
                                              _vendor_stamp($abs),
                                              $ENV{SBCL_HOME} // '', $CORE_KEY_VERSION), 0, 12);
    my $dir  = core_cache_dir();
    my $core = "$dir/pcl-$pathkey-$ckey$tag.core";
    if (-f $core && !$opt{force}) {
        # A core built before task #1863 has no sidecar; stamp it on first use,
        # so a LIVE tree is never mistaken for the leftovers of a deleted one.
        _write_core_sidecar($dir, $pathkey, $abs)
            if !-e _core_sidecar($dir, $pathkey);
        return $CORE_FOR{$memo} = $core;
    }
    my $built = _build_cached_core($abs, $dir, $pathkey, $core, %opt);
    $CORE_FOR{$memo} = $built // '';
    return $built;
}

sub _sbcl_identity {
    return $SBCL_IDENTITY if defined $SBCL_IDENTITY;
    my $v = qx{sbcl --version 2>/dev/null};
    return undef if $? != 0 || !defined $v || $v !~ /\S/;
    $v =~ s/\s+\z//;
    return $SBCL_IDENTITY = $v;
}

# The VENDORED libraries beside a runtime, as one digest -- cl/vendor/ next to
# the runtime's own directory (task #1597).  They are compiled into the core,
# so a change to them must rename it; hashing their CONTENT rather than their
# mtimes means a fresh checkout of the same bytes reuses the same core.  ~400 KB
# of Lisp, read once per process -- well under the 1.5 MB runtime the caller has
# just read.  'none' is a real answer: a tree with no vendor directory falls
# back to whatever ASDF finds, which is a different image than one built with
# the vendored copy, and must not share its core.
sub _vendor_stamp {
    my ($runtime) = @_;
    my $dir = dirname($runtime) . "/vendor";
    return 'none' unless -d $dir;
    my @files;
    my $walk;
    $walk = sub {
        my ($d) = @_;
        opendir my $dh, $d or return;
        for my $e (sort readdir $dh) {
            next if $e eq '.' || $e eq '..';
            my $p = "$d/$e";
            if (-d $p) { $walk->($p) } else { push @files, $p }
        }
        closedir $dh;
    };
    $walk->($dir);
    my $sha = Digest::SHA->new(1);
    for my $p (@files) {
        $sha->add(substr($p, length($dir)));       # the NAME matters, not just the bytes
        open my $vfh, '<:raw', $p or next;
        $sha->addfile($vfh);
        close $vfh;
    }
    return $sha->hexdigest;
}

sub _sbclrc_stamp {
    my $rc = "$ENV{HOME}/.sbclrc";
    return 'none' unless -f $rc;
    my @st = stat $rc;
    return "$st[7]:$st[9]";
}

sub _build_cached_core {
    my ($runtime, $dir, $pathkey, $core, %opt) = @_;
    my $force = $opt{force};
    eval { make_path($dir, { mode => 0700 }) unless -d $dir; 1 } or return undef;
    my $failed = "$core.failed";
    if (!$force && -f $failed && (time - (stat $failed)[9]) < 3600) { return undef }
    open my $lk, '>>', "$dir/pcl-$pathkey.lock" or return undef;
    flock($lk, LOCK_EX) or do { close $lk; return undef };
    if (-f $core && !$force) { close $lk; return $core }   # a sibling built it while we waited
    my $tmp = "$core.tmp.$$";
    # Progress for a HUMAN (the first spawn pauses ~2 s): only when stderr is a
    # terminal, or on request -- a caller capturing the runner's stderr (the
    # installer's smoke test, a probe diffing output) must not see it.  The
    # FAILURE below is unconditional.
    print STDERR "PCL: compiling the runtime into a cached core (once per runtime change): $core\n"
        if -t STDERR || $ENV{PCL_SHOW_SBCL};
    my $cmd = core_build_command($runtime, $tmp, $opt{heap_mb});
    my $out = qx{$cmd 2>&1};
    if ($? != 0 || !-f $tmp) {
        unlink $tmp;
        if (open my $mf, '>', $failed) { print $mf $out; close $mf }
        close $lk;
        print STDERR defined $opt{heap_mb}
                   ? "PCL: a core for a $opt{heap_mb} MB heap could not be built; the heap stays SBCL's default "
                   : "PCL: cached core build FAILED — running the runtime from source "
                   . "(details in $failed; retried after an hour or on `pcl --make-core`)\n";
        return undef;
    }
    # An SBCL whose compiler lacks a name the runtime tunes: said once, here,
    # where the core is built (cl/pcl-runtime.lisp %p-sb-c-symbol; s553c).
    print STDERR "$_\n" for $out =~ /^(PCL: this SBCL \(.*)$/mg;
    unless (rename $tmp, $core) { unlink $tmp; close $lk; return undef }
    unlink $failed;
    _write_core_sidecar($dir, $pathkey, $runtime);
    # This runtime's older cores: another content, or -- beside a driver's core
    # -- another heap size.  The other KIND of core with this content stays.
    my ($content, $kind) = $core =~ /\A(.*?)(-h[0-9]+)?\.core\z/s;
    for my $old (glob("\Q$dir\E/pcl-$pathkey-*.core")) {
        next if $old eq $core;
        my ($oc, $ok) = $old =~ /\A(.*?)(-h[0-9]+)?\.core\z/s;
        unlink $old, "$old.failed" if $oc ne $content || (defined $ok && defined $kind);
    }
    _prune_orphan_cores($dir, $core, $pathkey);
    close $lk;
    return $core;
}

# <cache>/core/pcl-<pathkey>.path — the runtime this pathkey stands for, one
# line.  `pathkey` is a hash, so without this nothing can answer "does this
# core's runtime still exist?" (task #1863).
sub _core_sidecar {
    my ($dir, $pathkey) = @_;
    return "$dir/pcl-$pathkey.path";
}

# Written temp + rename, and never fatal: a sidecar that cannot be written just
# leaves that core in the legacy bucket, which costs disk and never correctness.
sub _write_core_sidecar {
    my ($dir, $pathkey, $runtime) = @_;
    my $side = _core_sidecar($dir, $pathkey);
    my $tmp  = "$side.tmp.$$";
    open my $fh, '>', $tmp or return 0;
    my $ok = print {$fh} "$runtime\n";
    $ok &&= close $fh;
    if (!$ok)                  { unlink $tmp; return 0 }
    if (!rename $tmp, $side)   { unlink $tmp; return 0 }
    return 1;
}

# Remove cores belonging to runtimes that are GONE, and legacy cores of trees
# that have not run since this mechanism landed.  Called at BUILD time only,
# under the build lock — never on the path a warm run takes.  Returns the
# number of cores removed.  See the commentary above $LEGACY_CORE_MAX_AGE for
# why the two rules are the two rules, and why an unreadable sidecar is kept.
sub _prune_orphan_cores {
    my ($dir, $keep, $keep_pathkey) = @_;
    my $gone = 0;
    for my $old (glob("\Q$dir\E/pcl-*-*.core")) {
        next if $old eq $keep;
        my ($pk) = $old =~ m{/pcl-([0-9a-f]{8})-[0-9a-f]{12}(?:-h[0-9]+)?\.core$} or next;
        next if $pk eq $keep_pathkey;      # this runtime's own: handled above
        my $side = _core_sidecar($dir, $pk);
        my $stale;
        if (open my $fh, '<', $side) {
            my $path = <$fh>;
            close $fh;
            $path = q{} if !defined $path;
            chomp $path;
            $stale = 1 if length $path && !-e $path;
        }
        else {
            my $mtime = (stat $old)[9];
            $stale = 1 if defined $mtime && (time - $mtime) > $LEGACY_CORE_MAX_AGE;
        }
        next if !$stale;
        unlink $old, $side, "$dir/pcl-$pk.lock", "$old.failed";
        $gone++;
    }
    return $gone;
}

# Remove every cached core (and marker); the next spawn rebuilds.  Returns the
# number of files removed.  `pcl --clear-cache` calls this.
sub clear_cached_cores {
    my $dir = core_cache_dir();
    my @files = (glob("\Q$dir\E/pcl-*.core"), glob("\Q$dir\E/pcl-*.failed"),
                 glob("\Q$dir\E/pcl-*.lock"), glob("\Q$dir\E/pcl-*.path"));
    %CORE_FOR = ();
    return @files ? unlink(@files) : 0;
}

# A core is usable only if it is at least as new as the runtime it must reflect.
sub _fresh {
    my ($core, $runtime) = @_;
    return 0 unless defined $runtime && -f $core && -f $runtime;
    return (stat $core)[9] >= (stat $runtime)[9];
}

# exit_like($wait_status) -- end THIS process the way the SBCL child ended.
#
# A wrapper that runs the program as a child (./runpcl, tools/pclperl-for-tests)
# stands in for `perl` to whoever started it, and perl's caller reads a signal
# death as `$? & 127` (task #2107, s494g).  `exit(128 + N)` is NOT that: it is
# an ordinary exit whose code happens to be 128 + N, so a fresh_perl row that
# asks `$? & 127` read 0.  So a signal death is re-raised on this process with
# the default disposition, after flushing what this wrapper has printed.  The
# `exit 128 + N` after the kill is reached only for a signal whose default
# action does not terminate (CHLD, WINCH, CONT ...), where a shell's own
# convention is the least surprising answer.  The core-dump bit is ignored.
# The wait status must be the SBCL process's OWN: run it as `exec sbcl ...`
# under /bin/sh, or dash reports a signal death as an exit of 128 + N.
sub exit_like {
    my ($st) = @_;
    my $sig = $st & 127;
    if ($sig) {
        require Config;
        require IO::Handle;
        my @names = split ' ', $Config::Config{sig_name};
        STDOUT->flush;
        STDERR->flush;
        $SIG{$names[$sig]} = 'DEFAULT' if defined $names[$sig];
        kill $sig, $$;
        exit 128 + $sig;
    }
    exit(($st >> 8) & 0xFF);
}

1;
