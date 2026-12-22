# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLConfine;
# PCLConfine -- THE CONFINEMENT of a program nobody here has vetted (s544c;
# the reviewing session's ruling of 2026-12-01 18:4x, docs/rosetta-plan.md
# section 7, DECIDED `## s544c`).
#
# The held-out corpora are public contributions.  The static word filter makes
# a program DETERMINISTIC; it is not a security boundary (a string eval, a `use`
# of a module, a symbolic call pass it).  So every execution of such a program
# -- perl's admission runs, the drift pass, PCL's transpile + run (a `use` or a
# BEGIN block runs code at transpile time), a census re-run, a hand probe --
# runs inside bubblewrap, built HERE and nowhere else:
#
#   * no network (--unshare-net), its own pid and ipc namespaces, killed with
#     its parent, a new session (no terminal injection);
#   * the filesystem READ-ONLY (`--ro-bind / /`), /dev and /proc fresh, /tmp
#     and /run empty tmpfs (/run/user/UID holds the session bus and agent
#     sockets: a unix socket is reachable through a read-only mount);
#   * the HOME directory hidden by a tmpfs; on top of it, read-only, only what
#     the run needs (the checkout, the program's directory, perl's / SBCL's
#     install prefix when it lives under home);
#   * WRITABLE: the run's own work directory and the confined CACHE ROOT
#     (PCL_CACHE_DIR, never ~/.pcl-cache: a program must not plant a compiled
#     module that an unconfined run loads later);
#   * the ENVIRONMENT reduced to a whitelist (the session bus address, agent
#     sockets and tokens of the caller's environment never reach the program).
#
# The runner (tools/everyday-smoke.pl --confine CACHE) execs every program
# command through prefix(); tools/rosetta-corpus passes --confine when the
# corpus descriptor says `confine => 1` (or `run --confine` asks for it once).
# There is NO FALLBACK (rule 12): bwrap missing, or a self-test that fails,
# is a death naming the reason -- never an unconfined run.
use strict;
use warnings;
use Exporter 'import';
use Cwd qw(abs_path);
use File::Basename qw(dirname);
use File::Spec;
use File::Temp qw(tempdir);
our @EXPORT_OK = qw(bwrap prefix confined_env self_test compiled_inc_dirs);

# The bwrap binary, or undef.  $PCL_BWRAP names it explicitly (a path that is
# not an executable = none: how tools/t/rosetta-corpus.t shows that a missing
# bwrap stops everything).
sub bwrap {
    if (defined $ENV{PCL_BWRAP} && length $ENV{PCL_BWRAP}) {
        return (-x $ENV{PCL_BWRAP} && !-d $ENV{PCL_BWRAP}) ? $ENV{PCL_BWRAP} : undef;
    }
    for my $d (split /:/, $ENV{PATH} // '') {
        next if !length $d;
        return "$d/bwrap" if -x "$d/bwrap" && !-d "$d/bwrap";
    }
    return -x '/usr/bin/bwrap' ? '/usr/bin/bwrap' : undef;
}

sub _home {
    my $h = $ENV{HOME};
    $h = eval { (getpwuid($<))[7] } if !defined $h || !length $h;
    die "PCLConfine: no home directory to hide (HOME unset and no passwd entry)\n" if !defined $h || !length $h;
    return _canon($h);
}
sub _canon { my ($p) = @_; my $a = abs_path($p); $a = $p if !defined $a; $a =~ s{/+\z}{} if $a ne '/'; return $a }
sub _under { my ($p, $dir) = @_; return $p eq $dir || index($p, "$dir/") == 0 }

# The install prefix of an interpreter the run execs (perl, sbcl): bin/X ->
# its parent's parent, so lib/ beside bin/ comes with it.
sub _prefix_of {
    my ($exe) = @_;
    return undef if !defined $exe;
    my $a = abs_path($exe);
    return undef if !defined $a || !-f $a;
    return dirname(dirname($a));
}
sub _which { my ($n) = @_; for (split /:/, $ENV{PATH} // '') { return "$_/$n" if length && -x "$_/$n" && !-d "$_/$n" } return undef }

# THE COMPILED MODULES THIS PERL HAS BEYOND ITS OWN CORE (s553x, clause 4 of the
# CPAN-X corpus): the directories of a confined perl's @INC that hold a
# loadable object (auto/**.so) and are not perl's core -- what `hide` below
# empties, so that an unpacked, unbuilt .pm cannot find an object installed on
# the box.  A core directory cannot be emptied: an object in it that perl's own
# .packlist does not name (a module installed over the core) is a DEATH naming
# it (rule 12), and so is a core without a .packlist: nothing tells there what
# is perl's own.
#   compiled_inc_dirs(PERL = $^X, inc => [DIR...], core => [ARCHLIB, PRIVLIB]) -> (DIR...)
# (inc / core: a test's; default what PERL says with no PERL5LIB, as confined.)
sub compiled_inc_dirs {
    my ($perl, %a) = @_;
    $perl //= $^X;
    if (!$a{inc}) {
        local @ENV{qw(PERL5LIB PERL5OPT)};
        delete @ENV{qw(PERL5LIB PERL5OPT)};
        open my $ph, '-|', $perl, '-MConfig', '-e', 'print join("\n", @Config{qw(archlibexp privlibexp)}, @INC)'
            or die "PCLConfine: cannot ask $perl for its \@INC: $!\n";
        chomp(my @l = <$ph>);
        close $ph or die "PCLConfine: $perl does not say its \@INC (exit " . ($? >> 8) . ")\n";
        $a{core} = [splice @l, 0, 2];
        $a{inc}  = \@l;
    }
    my @core = map { _canon($_) } @{ $a{core} };
    require File::Find;
    my $objects = sub {
        my ($d) = @_;
        my @so;
        File::Find::find({ no_chdir => 1, wanted => sub { push @so, $_ if /\.so\z/ } }, "$d/auto") if -d "$d/auto";
        return sort @so;
    };
    my (%seen, @hide);
    for my $d (map { _canon($_) } grep { -d } @{ $a{inc} }) {
        next if $seen{$d}++;
        my @so = $objects->($d) or next;
        if (!grep { $d eq $_ } @core) { push @hide, $d; next }
        open my $fh, '<', "$d/.packlist"
            or die "PCLConfine: $d/.packlist: $! -- cannot tell perl's own compiled modules from installed ones\n";
        my %own = map { (_canon((split ' ', $_)[0]) => 1) } grep { /\S/ } <$fh>;
        close $fh;
        my @alien = grep { !$own{ _canon($_) } } @so;
        die "PCLConfine: compiled modules that are not perl's own lie in its core directory and cannot be hidden: @alien\n" if @alien;
    }
    return @hide;
}

# prefix(work => DIR, cache => DIR, ro => [PATH...], rw => [DIR...], hide => [DIR...], cmd => [ARGV])
#   -> the bwrap argv to put IN FRONT of cmd.
# work   the program's cwd (writable; created by the caller)
# cache  the confined PCL cache root (writable; created here 0700)
# ro     extra paths to show read-only (a file shows its directory)
# hide   directories shown EMPTY (a tmpfs over each; compiled_inc_dirs)
# cmd    the command: the directory of every absolute path in it that names an
#        existing file is shown read-only too (the program, a copy of it, the
#        command under test)
sub prefix {
    my (%a) = @_;
    my $bw = bwrap() or die "PCLConfine: the confinement is required but bwrap is not installed"
                          . " (install bubblewrap; there is no unconfined fallback)\n";
    my $home = _home();
    die "PCLConfine: no work directory\n" if !defined $a{work} || !-d $a{work};
    die "PCLConfine: no cache root\n"     if !defined $a{cache};
    if (!-d $a{cache}) { require File::Path; File::Path::make_path($a{cache}, { mode => 0700 }) }
    my $work  = _canon($a{work});
    my $cache = _canon($a{cache});
    die "PCLConfine: the confined cache $cache is the unconfined one's (" . _canon("$home/.pcl-cache") . ")\n"
        if $cache eq _canon("$home/.pcl-cache");
    my @show = map { -d $_ ? $_ : dirname($_) } grep { defined && -e } @{ $a{ro} || [] };
    push @show, map { dirname($_) } grep { m{^/} && -f } @{ $a{cmd} || [] };
    push @show, grep { defined } _prefix_of($^X), _prefix_of(_which('perl')), _prefix_of(_which('sbcl'));
    my (%seen, @ro);
    for my $p (sort { length $a <=> length $b || $a cmp $b } map { _canon($_) } @show) {
        next if $seen{$p}++;
        next if !_under($p, $home) && !_under($p, '/tmp') && !_under($p, '/run');   # visible already (read-only)
        next if grep { _under($p, $_) } @ro;                                        # inside one shown already
        push @ro, $p;
    }
    # s552d (#6700): an include directory the command names (`-I/abs/dir`, e.g. a census stand-in on `--pcl`) that the
    # confinement does not show is REFUSED -- inside, it is simply absent, and the run would measure without it.
    my @rw = ($work, $cache, map { _canon($_) } @{ $a{rw} || [] });
    for my $d (map { _canon($_) } grep { -d } map { m{^-I(/.+)} ? $1 : () } @{ $a{cmd} || [] }) {
        die "PCLConfine: -I$d is not visible inside the confinement (not under the checkout or a shown path) -- refused, nothing run\n"
            if (_under($d, $home) || _under($d, '/tmp') || _under($d, '/run')) && !grep { _under($d, $_) } @ro, @rw;
    }
    my @argv = ($bw, '--unshare-net', '--unshare-pid', '--unshare-ipc', '--die-with-parent', '--new-session',
                '--ro-bind', '/', '/', '--dev', '/dev', '--proc', '/proc',
                '--tmpfs', '/tmp', '--tmpfs', '/run', '--tmpfs', $home);
    push @argv, '--ro-bind', $_, $_ for @ro;
    push @argv, '--tmpfs', $_ for map { _canon($_) } grep { -d } @{ $a{hide} || [] };   # (after the binds: a later mount covers an earlier one)
    push @argv, '--bind', $_, $_ for grep { !$seen{"rw $_"}++ } ($work, $cache, map { _canon($_) } @{ $a{rw} || [] });
    push @argv, '--chdir', $work, '--';
    return @argv;
}

# The environment a confined program sees: the caller's (already the run's
# world: TZ, LC_ALL, T2_RAND_SEED, ...) reduced to a whitelist, PCL_CACHE_DIR
# = the confined cache.  Anything else -- a bus address, an agent socket, a
# token -- stays outside.
my $KEEP = qr/^(?:PATH|HOME|USER|LOGNAME|SHELL|TERM|TZ|LANG|LANGUAGE|LC_[A-Z]+|T2_RAND_SEED|TMPDIR|PCL_[A-Z0-9_]+|SBCL_[A-Z0-9_]+)\z/;
sub confined_env {
    my ($env, $cache) = @_;
    my %e = map { ($_ => $env->{$_}) } grep { /$KEEP/ } keys %$env;
    delete $e{TMPDIR};                   # /tmp is the sandbox's own
    $e{PCL_CACHE_DIR} = _canon($cache);
    return \%e;
}

# THE SELF-TEST: our own probe, run through the same prefix, must see the
# network closed, nothing of the owner's home, the checkout read-only and its
# work directory writable.  -> '' when it holds, else the reason.
my $PROBE = <<'PROBE';
use strict; use warnings; use Socket;
my ($home, $root, $uid) = @ARGV;
my @bad;
socket(my $s, PF_INET, SOCK_STREAM, 0) or die "socket: $!";
push @bad, 'a connect to 1.1.1.1:53 succeeded (the network is open)'
    if connect($s, pack_sockaddr_in(53, inet_aton('1.1.1.1')));
for my $f ('.ssh', '.config', '.gitconfig', '.bash_history', '.claude', '.pcl-cache/core') {
    push @bad, "$home/$f is visible" if -e "$home/$f";
}
push @bad, "/run/user/$uid is visible" if -e "/run/user/$uid";
push @bad, "$_ is in the environment" for grep { /DBUS|SSH_AUTH|TOKEN|SOCKET|GPG|XDG_RUNTIME|DISPLAY/ } keys %ENV;
# (the sandbox's own /tmp, /run and home are empty tmpfs: a write there vanishes with it)
for my $f ("$root/.confine-probe", "/var/tmp/.confine-probe-$$", "/.confine-probe-$$") {
    if (open my $fh, '>', $f) { close $fh; unlink $f; push @bad, "a write to $f succeeded" }
}
if (open my $fh, '>', 'cwd-probe') { close $fh; unlink 'cwd-probe' } else { push @bad, "the work directory is not writable: $!" }
print @bad ? join("\n", @bad) . "\n" : "confined\n";
PROBE

sub probe_text { return $PROBE }   # tools/t/rosetta-corpus.t: the probe must FAIL unconfined

sub self_test {
    my (%a) = @_;    # cache, root
    my $tmp  = tempdir(CLEANUP => 1);
    my $work = "$tmp/work";
    mkdir $work or return "cannot make $work: $!";
    open my $pf, '>', "$tmp/probe.pl" or return "cannot write the probe: $!";
    print $pf $PROBE;
    close $pf;
    my @argv = eval { prefix(work => $work, cache => $a{cache}, ro => [$a{root}], cmd => ["$tmp/probe.pl"]) };
    return $@ =~ s/\s+\z//r if !@argv;
    my $env = confined_env(\%ENV, $a{cache});
    my $pid = open my $ph, '-|';
    return "fork: $!" if !defined $pid;
    if (!$pid) {
        %ENV = %$env;
        open STDERR, '>&', \*STDOUT;
        exec { $argv[0] } @argv, $^X, "$tmp/probe.pl", _home(), _canon($a{root}), $< or exit 127;
    }
    local $/;
    my $out = <$ph> // '';
    close $ph;
    return '' if $? == 0 && $out eq "confined\n";
    $out =~ s/\s+\z//;
    return "the confinement self-test failed (exit " . ($? >> 8) . "): " . ($out =~ s/\n/; /gr);
}

1;
