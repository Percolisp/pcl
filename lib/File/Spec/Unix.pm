# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package File::Spec::Unix;
use strict;

# perl 5.40.3's File::Spec::Unix (PathTools 3.91): the class that holds every
# File::Spec method on this platform.  File::Spec inherits from it (#7424), and
# programs name it themselves: core Module::Load::Conditional calls
# File::Spec::Unix->catfile, perl's own File::Spec::Win32 / ::Cygwin / ::OS2
# inherit from it.
#
# WHY A SHIM: perl's file binds canonpath / catdir / catfile to Cwd.xs where
# that is loaded and takes the current directory from Cwd.  Here canonpath has
# a fast path of its own (#4985) and the current directory is the runtime's own
# (spelled CORE::cwd(): a plain cwd() is a SUB call, #1611), so nothing else is
# loaded.  The rules are perl's, method for method; every method calls the
# others THROUGH ITS INVOCANT, as perl's do, so a subclass that overrides one
# is honoured (#4582).  Left out: the qnx / nto `//node` rule, the taint
# branches, and the private _pp_* / _fn_* names (perl's hooks between this
# file, Cwd.xs and File::Spec::Functions).
our $VERSION = '3.91';

# canonpath TIDIES a path textually and resolves nothing: `..` stays put except
# at the very front of an absolute path, which is the one place perl collapses
# it (/ has no parent).  The substitutions and their order are perl's.
# (Path::Tiny's constructor calls it for every object, #1607.)
sub canonpath {
    my ($self, $path) = @_;
    return undef if !defined $path;          # undef in a list too, as perl's XS answers
    # FAST PATH (#4985, s540e): a path none of the six substitutions can touch
    # is returned as it is, and so is such a path plus ONE trailing slash with
    # that slash removed -- the shape catdir always hands in (`join('/', @_,
    # '')`).  The test is the six substitutions' own triggers: `//` (1), `/.`
    # (2, and 4 / 5, which need `/..`), a leading `./` (3), a trailing `/`
    # (6).  The prefix it answers for is non-empty, so `/` and `` keep the
    # full body; a `/.` anywhere (also `/.hidden`) takes the full body too.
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

# The TRAILING empty component is perl's; the LEADING one is what says "root":
# catdir("", "tmp") is "/tmp", which File::Temp's tempdir relies on (#2007).
sub catdir {
    my $self = shift;
    return $self->canonpath(CORE::join('/', @_, ''));
}

sub catfile {
    my $self = shift;
    my $file = $self->canonpath(pop @_);
    return $file if !@_;
    my $dir = $self->catdir(@_);
    $dir .= '/' if substr($dir, -1) ne '/';
    return $dir . $file;
}

sub curdir  { '.' }
sub updir   { '..' }
sub rootdir { '/' }
sub devnull { '/dev/null' }

sub case_tolerant { 0 }

# The first of $ENV{TMPDIR} and /tmp that is a writable directory, else the
# current directory; cached until the environment variable changes.
my ($tmpdir, %tmpenv);

sub _cache_tmpdir {
    my ($self, $dir, @vars) = @_;
    @tmpenv{@vars} = @ENV{@vars};
    return $tmpdir = $dir;
}

sub _cached_tmpdir {
    my ($self, @vars) = @_;
    return if grep { ($ENV{$_} // '') ne ($tmpenv{$_} // '') } @vars;
    return $tmpdir;
}

sub _tmpdir {
    my ($self, @dirlist) = @_;
    foreach (@dirlist) {
        next if !defined || !-d || !-w _;
        $tmpdir = $_;
        last;
    }
    $tmpdir = $self->curdir if !defined $tmpdir;
    $tmpdir = $self->canonpath($tmpdir);
    $tmpdir = $self->rel2abs($tmpdir) if !$self->file_name_is_absolute($tmpdir);
    return $tmpdir;
}

sub tmpdir {
    my $self = shift;
    my $cached = $self->_cached_tmpdir('TMPDIR');
    return $cached if defined $cached;
    return $self->_cache_tmpdir($self->_tmpdir($ENV{TMPDIR}, '/tmp'), 'TMPDIR');
}

sub no_upwards {
    my $self = shift;
    return grep { !/^\.{1,2}\z/s } @_;
}

sub file_name_is_absolute {
    my ($self, $file) = @_;
    return scalar($file =~ m{^/}s);
}

sub path {
    return () if !exists $ENV{PATH};
    my @path = split(/:/, $ENV{PATH});
    foreach (@path) { $_ = '.' if $_ eq '' }
    return @path;
}

# catfile under another name.
sub join {
    my $self = shift;
    return $self->catfile(@_);
}

# Unix has no volume; $nofile means the whole path is the directory.  A final
# `.` or `..` belongs to the directory.
sub splitpath {
    my ($self, $path, $nofile) = @_;
    return ('', $path, '') if $nofile;
    $path =~ m{^((?:.*/(?:\.\.?\z)?)?)([^/]*)}s;
    return ('', $1, $2);
}

sub splitdir {
    return split m{/}, $_[1], -1;
}

sub catpath {
    my ($self, $volume, $directory, $file) = @_;
    if ($directory ne '' && $file ne ''
        && substr($directory, -1) ne '/'
        && substr($file, 0, 1) ne '/') {
        $directory .= "/$file";
    } else {
        $directory .= $file;
    }
    return $directory;
}

sub _same { $_[1] eq $_[2] }

sub abs2rel {
    my ($self, $path, $base) = @_;
    $base = CORE::cwd() if !defined $base || !length $base;
    ($path, $base) = map { $self->canonpath($_) } $path, $base;
    my ($path_directories, $base_directories);
    if (grep { $self->file_name_is_absolute($_) } $path, $base) {
        ($path, $base) = map { $self->rel2abs($_) } $path, $base;
        my ($path_volume) = $self->splitpath($path, 1);
        my ($base_volume) = $self->splitpath($base, 1);
        return $path if $path_volume ne $base_volume;
        $path_directories = ($self->splitpath($path, 1))[1];
        $base_directories = ($self->splitpath($base, 1))[1];
        $base_directories = $self->rootdir
            if !length($base_directories) && $self->file_name_is_absolute($base);
    }
    else {
        my $wd = ($self->splitpath(CORE::cwd(), 1))[1];
        $path_directories = $self->catdir($wd, $path);
        $base_directories = $self->catdir($wd, $base);
    }
    my @pathchunks = $self->splitdir($path_directories);
    my @basechunks = $self->splitdir($base_directories);
    if ($base_directories eq $self->rootdir) {
        return $self->curdir if $path_directories eq $self->rootdir;
        shift @pathchunks;
        return $self->canonpath($self->catpath('', $self->catdir(@pathchunks), ''));
    }
    my @common;
    while (@pathchunks && @basechunks && $self->_same($pathchunks[0], $basechunks[0])) {
        push @common, shift @pathchunks;
        shift @basechunks;
    }
    return $self->curdir if !@pathchunks && !@basechunks;
    my @reverse_base;
    while (defined(my $dir = shift @basechunks)) {
        if ($dir ne $self->updir) { unshift @reverse_base, $self->updir; push @common, $dir }
        elsif (@common) {
            if (@reverse_base && $reverse_base[0] eq $self->updir) { shift @reverse_base; pop @common }
            else { unshift @reverse_base, pop @common }
        }
    }
    my $result_dirs = $self->catdir(@reverse_base, @pathchunks);
    return $self->canonpath($self->catpath('', $result_dirs, ''));
}

# A relative PATH is joined to the BASE (no base or '' = the current directory,
# a relative base is made absolute first) and the RESULT IS TIDIED BY canonpath,
# an absolute path too (#7404: rel2abs('./x', '/base') answered /base/./x, and
# rel2abs('/a/') kept its slash).
sub rel2abs {
    my ($self, $path, $base) = @_;
    if (!$self->file_name_is_absolute($path)) {
        $base = !defined $base || $base eq '' ? CORE::cwd() : $self->rel2abs($base);
        $path = $self->catdir($base, $path);
    }
    return $self->canonpath($path);
}

# Internal in perl too, but File::Spec::Win32 calls it: reduce xx/../yy to yy.
sub _collapse {
    my ($self, $path) = @_;
    my ($updir, $curdir) = ($self->updir, $self->curdir);
    my ($vol, $dirs, $file) = $self->splitpath($path);
    my @dirs = $self->splitdir($dirs);
    pop @dirs if @dirs && $dirs[-1] eq '';
    my @collapsed;
    foreach my $dir (@dirs) {
        if ($dir eq $updir && @collapsed && length $collapsed[-1]
            && $collapsed[-1] ne $updir && $collapsed[-1] ne $curdir) {
            pop @collapsed;
        }
        else { push @collapsed, $dir }
    }
    return $self->catpath($vol, $self->catdir(@collapsed), $file);
}

1;
