# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package File::Spec;
use strict;

# perl 5.40's File::Spec: with `join` below the shim has every public method
# of File::Spec::Unix, so a `use File::Spec VERSION` (Path::Tiny says 0.86)
# is checked against that (#1689).
our $VERSION = '3.91';

# ── WHY THIS IS A SHIM (not because File::Spec is XS — it is pure Perl) ──────
#
# The real File/Spec.pm is only an OS dispatcher:
#
#     my $module = $module{$^O} || 'Unix';
#     require "File/Spec/$module.pm";          # runtime, $^O-interpolated path
#     our @ISA = ("File::Spec::$module");       # inherit the OS-specific class
#
# All the real methods live in File::Spec::Unix (catfile/catdir/catpath/
# splitpath/…).  Two things historically blocked transpiling the real module —
# BOTH are now FIXED (session 256):
#   1. require "File/Spec/$module.pm" — string require with an interpolated,
#      runtime-only path.  (String require via @INC: session 255; interpolation
#      of the require *argument*: session 256.)
#   2. our @ISA = ("File::Spec::$module") — an interpolated, runtime-only parent
#      class name.  _process_isa_declaration now keeps interpolated @ISA
#      elements OUT of the compile-time CLOS defclass and pushes them onto @ISA
#      at run time, where %pcl-isa-ancestry resolves them (session 256).
#      Verified: with this shim REMOVED, `require File::Spec; File::Spec->catfile`
#      loads File::Spec::Unix and returns "a/b/c".
#
# WHY THE SHIM STILL EXISTS (deferred removal): dropping it makes File::Spec
# resolve to the real File::Spec::Unix repo-wide (unknown blast radius), and the
# module that motivated this — Class::Inspector — is still blocked by a SEPARATE
# bug: a block-scoped `package Baz; @ISA=...` CLOS "Not a legal superclass name"
# crash (same family as the Safe::Isa FINALIZE-INHERITANCE crash), NOT by
# File::Spec.  So removal is now safe-to-attempt but deferred until (a) that
# CLOS crash is fixed and (b) a full CPAN re-survey confirms the real
# File::Spec::Unix runs cleanly under PCL.  See docs/session-log.md (session
# 256).  Until then this is a Unix-only subset; keep it in sync with the real
# File::Spec::Unix as methods are needed.

sub catfile {
    my $class = shift if @_ > 0 && !ref($_[0]) && $_[0] eq 'File::Spec';
    return '' if !@_;
    my $file = __PACKAGE__->canonpath(pop @_);
    return $file if !@_;
    my $dir = __PACKAGE__->catdir(@_);
    $dir .= '/' if substr($dir, -1) ne '/';
    return $dir . $file;
}

# File::Spec::Unix::catdir, verbatim in shape: join with a TRAILING empty
# component and canonpath the result.  Dropping empty parts instead (what this
# did until s492c, task #2007) drops the LEADING one, which is what says
# "root": catdir("", "tmp") was "tmp" where perl says "/tmp", and File::Temp
# builds a tempdir's parent exactly that way, so `tempdir(CLEANUP => 1)` --
# the commonest call in the module -- died "Parent directory (tmp) does not
# exist".
sub catdir {
    my $class = shift if @_ > 0 && !ref($_[0]) && $_[0] eq 'File::Spec';
    return __PACKAGE__->canonpath(join('/', @_, ''));
}

sub splitdir {
    my ($class, $path) = @_;
    $path = $class unless defined $path;  # handle non-OO call
    return split(/\//, $path, -1);
}

sub splitpath {
    my ($class, $path, $no_file) = @_;
    $no_file = 0 unless defined $no_file;
    # Unix has no volume; $no_file means the whole path is the directory.
    return ('', $path, '') if $no_file;
    if ($path =~ m{^(.*/)([^/]*)$}) {
        return ('', $1, $2);
    }
    return ('', '', $path);
}

# catpath($volume, $directory, $file) — join a split path back together.
# Mirrors File::Spec::Unix::catpath (volume is ignored on Unix).
sub catpath {
    my ($class, $volume, $directory, $file) = @_;
    if ($directory ne '' && $file ne ''
        && substr($directory, -1) ne '/'
        && substr($file, 0, 1) ne '/') {
        $directory .= "/$file";
    } else {
        $directory .= $file;
    }
    return $directory;
}

sub rel2abs {
    my ($class, $path, $base) = @_;
    return $path if defined $path && $path =~ m{^/};
    unless (defined $base) {
        # Real File::Spec::Unix does `require Cwd; Cwd::cwd()`.  lib/Cwd.pm now
        # exists (task #166) so that would work, but it is deliberately NOT
        # used: Cwd::cwd() is itself just the runtime's cwd (spelled CORE::cwd()
        # here and in lib/Cwd.pm: a plain cwd() is a SUB call, #1611), so requiring the
        # module here would only add a load to every base-less rel2abs.
        $base = CORE::cwd();
    }
    # The no-op relative paths give back the BASE itself, not "$base/." —
    # perl canonpaths the result, so rel2abs('.') is '/tmp', not '/tmp/.'.
    # t/op/chdir.t compares abs_path() against catdir(), so a stray "/."
    # here silently fails those rows.
    return $base if !defined $path || $path eq '' || $path eq '.';
    return $base . '/' . $path;
}

sub curdir  { return '.'; }
sub updir   { return '..'; }
sub rootdir { return '/'; }
sub devnull { return '/dev/null'; }

sub tmpdir {
    # File::Spec::Unix prefers $ENV{TMPDIR} (when it is a usable absolute dir),
    # falling back to /tmp.  A simplified, deterministic version is enough here.
    my $t = $ENV{TMPDIR};
    return $t if defined $t && length $t && $t =~ m{^/};
    return '/tmp';
}

sub file_name_is_absolute {
    my ($class, $path) = @_;
    # perl returns the raw match result: 1 or '' (NOT 0) — File::Spec::Unix is
    # literally `$file =~ m{^/}`.  Verified against real File::Spec 5.40.3.
    return (defined $path && $path =~ m{^/}) ? 1 : '';
}

sub no_upwards {
    my $class = shift;
    return grep { $_ ne '.' && $_ ne '..' } @_;
}

sub canonpath {
    # File::Spec::Unix::_pp_canonpath, minus the qnx/nto "//node" branch this
    # Unix-only shim has no use for.  It TIDIES a path textually and resolves
    # nothing: `..` stays put except at the very front of an absolute path,
    # which is the one place perl collapses it (/ has no parent).  The five
    # substitutions and their order are perl's, verbatim.
    #
    # Added s481b (#1607): `Path::Tiny::_path` — the constructor every single
    # Path::Tiny object goes through — calls it, so its absence made all 30 of
    # that dist's test files die at load with "Can't locate object method
    # canonpath via package File::Spec" (perl: 29 PASS, 1779 assertions).
    #
    # FAST PATH (#4985, s540e): a path none of the six substitutions can touch
    # is returned as it is, and so is such a path plus ONE trailing slash with
    # that slash removed -- the shape catdir always hands in (`join('/', @_,
    # '')`).  The test is the six substitutions' own triggers: `//` (1), `/.`
    # (2, and 4 / 5, which need `/..`), a leading `./` (3), a trailing `/`
    # (6).  The prefix it answers for is non-empty, so `/` and `` keep the
    # full body; a `/.` anywhere (also `/.hidden`) takes the full body too.
    my ($class, $path) = @_;
    return unless defined $path;
    my $q = substr($path, -1) eq '/' ? substr($path, 0, -1) : $path;
    return $q if length $q && index($q, '//') < 0 && index($q, '/.') < 0
        && substr($q, 0, 2) ne './' && substr($q, -1) ne '/';
    $path =~ s|/{2,}|/|g;                            # xx////xx  -> xx/xx
    $path =~ s{(?:/\.)+(?:/|\z)}{/}g;                # xx/././xx -> xx/xx
    $path =~ s|^(?:\./)+||s unless $path eq "./";    # ./xx      -> xx
    $path =~ s|^/(?:\.\./)+|/|;                      # /../../xx -> /xx
    $path =~ s|^/\.\.$|/|;                           # /..       -> /
    $path =~ s|/\z|| unless $path eq "/";            # xx/       -> xx
    return $path;
}

sub path {
    return split(/:/, $ENV{PATH} // '');
}

# File::Spec::Unix::abs2rel, with `_same` inlined (Unix compares exactly) and
# Cwd::getcwd() replaced by the runtime's CORE::cwd() the rest of this file uses.
sub abs2rel {
    my ($class, $path, $base) = @_;
    $base = CORE::cwd() if !defined $base || !length $base;
    ($path, $base) = map { __PACKAGE__->canonpath($_) } ($path, $base);
    my ($path_directories, $base_directories);
    if (grep { __PACKAGE__->file_name_is_absolute($_) } ($path, $base)) {
        ($path, $base) = map { __PACKAGE__->rel2abs($_) } ($path, $base);
        $path_directories = (__PACKAGE__->splitpath($path, 1))[1];
        $base_directories = (__PACKAGE__->splitpath($base, 1))[1];
        $base_directories = '/' if !length($base_directories)
                                   && __PACKAGE__->file_name_is_absolute($base);
    }
    else {
        my $wd = (__PACKAGE__->splitpath(CORE::cwd(), 1))[1];
        $path_directories = __PACKAGE__->catdir($wd, $path);
        $base_directories = __PACKAGE__->catdir($wd, $base);
    }
    my @pathchunks = __PACKAGE__->splitdir($path_directories);
    my @basechunks = __PACKAGE__->splitdir($base_directories);
    if ($base_directories eq '/') {
        return '.' if $path_directories eq '/';
        shift @pathchunks;
        return __PACKAGE__->canonpath(__PACKAGE__->catpath('', __PACKAGE__->catdir(@pathchunks), ''));
    }
    my @common;
    while (@pathchunks && @basechunks && $pathchunks[0] eq $basechunks[0]) {
        push @common, shift @pathchunks;
        shift @basechunks;
    }
    return '.' if !@pathchunks && !@basechunks;
    my @reverse_base;
    while (defined(my $dir = shift @basechunks)) {
        if ($dir ne '..') { unshift @reverse_base, '..'; push @common, $dir }
        elsif (@common) {
            if (@reverse_base && $reverse_base[0] eq '..') { shift @reverse_base; pop @common }
            else { unshift @reverse_base, pop @common }
        }
    }
    my $result_dirs = __PACKAGE__->catdir(@reverse_base, @pathchunks);
    return __PACKAGE__->canonpath(__PACKAGE__->catpath('', $result_dirs, ''));
}

sub case_tolerant { return 0 }

# File::Spec::Unix::join: catfile under another name.
sub join {
    my $self = shift;
    return $self->catfile(@_);
}

1;
