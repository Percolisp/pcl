#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Tests for __DATA__ and __END__ filehandle support.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

# Transpile and run CL, return output
sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;

    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});

    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;

    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^caught .*\n//gm;
    $output =~ s/^compilation unit.*\n//gm;
    $output =~ s/^\s*Undefined.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^WARNING:.*\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_data {
    my ($name, $code) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $perl_out = `perl $file 2>&1`;
    my $cl_out   = run_cl($code);
    is($cl_out, $perl_out, $name) or diag("Perl: $perl_out\nCL:   $cl_out");
}

plan tests => 12;

# Basic __DATA__ readline
test_data('__DATA__: single line read', <<'PERL');
my $line = <DATA>;
print $line;
__DATA__
hello
PERL

# Multiple reads from __DATA__
test_data('__DATA__: multiple readline calls', <<'PERL');
my $line1 = <DATA>;
my $line2 = <DATA>;
chomp $line1;
chomp $line2;
print "$line1 $line2\n";
__DATA__
foo
bar
PERL

# __DATA__ with while loop
test_data('__DATA__: while loop over all lines', <<'PERL');
my @lines;
while (my $line = <DATA>) {
    chomp $line;
    push @lines, $line;
}
print join(',', @lines), "\n";
__DATA__
alpha
beta
gamma
PERL

# __DATA__ with eof detection
test_data('__DATA__: eof at end of data', <<'PERL');
my @lines;
while (!eof(DATA)) {
    my $line = <DATA>;
    chomp $line;
    push @lines, $line;
}
print scalar(@lines), "\n";
__DATA__
one
two
three
PERL

# __END__ works the same as __DATA__
test_data('__END__: readline from DATA handle', <<'PERL');
my $line = <DATA>;
chomp $line;
print "got: $line\n";
__END__
end-data
PERL

# Read all DATA lines via while loop into array, then process
test_data('__DATA__: read all lines via while loop', <<'PERL');
my @lines;
while (my $line = <DATA>) {
    chomp $line;
    push @lines, $line;
}
print scalar(@lines), "\n";
print join('|', @lines), "\n";
__DATA__
foo
bar
baz
PERL

# Chomp in while loop over __DATA__
test_data('__DATA__: chomp in while loop', <<'PERL');
my @out;
while (my $line = <DATA>) {
    chomp $line;
    push @out, uc($line);
}
print join(',', @out), "\n";
__DATA__
apple
banana
cherry
PERL

# The section must hold EXACTLY what the file holds — no invented line.  PPI's
# tokenization of a trailing __END__/__DATA__ depends on `$/`
# (docs/ppi-upstream-bugs.md §13): with the slurp separator in force it adds a
# newline, which `pl2cl < file` used to do to every program it compiled.  Both
# ends are fixed (the slurp is scoped; _ppi_parse trims an invented tail), and
# this row is what would catch a return of either.
test_data('__DATA__: no invented trailing line (ppi-upstream-bugs.md §13)', <<'PERL');
my @l = <DATA>;
print "count=", scalar(@l), "\n";
print "last=[", $l[-1], "]\n";
__DATA__
alpha
beta
PERL

# The same, through the STDIN path — the one that carried the bug.
{
    my $code = "my \@l = <DATA>;\nprint scalar(\@l), \"\\n\";\n__DATA__\nalpha\nbeta\n";
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl = `$pl2cl < $file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    is($out, "2\n", 'pl2cl < file: DATA has 2 lines, not 3 (the scoped slurp)');
}

# s543z, task #1716: DATA IS THE SOURCE FILE positioned past the marker, so
# tell is a byte offset in the FILE and `seek DATA, 0, 0' rewinds to its first
# byte (the quine idiom; t/re/reg_email.t's rescan for __DATA__).  PCL held
# only the section's text: tell answered 0 and the seek re-read the section.
test_data('#1716 seek DATA, 0, 0 rewinds to the source file; tell is the file offset', <<'PERL');
my $t0 = tell(DATA);
my $first = <DATA>;
seek(DATA, 0, 0);
my $top = <DATA>;
my $n = 1; while (<DATA>) { $n++; last if /^__DATA__/ }
my @rows = <DATA>;
seek(DATA, $t0, 0); my $again = <DATA>;
print "t0=$t0 first=$first", "top=$top", "rescan=$n rows=", scalar(@rows), " again=$again";
__DATA__
row one
row two
PERL

test_data('#1716 binmode DATA reaches the file handle; CRLF data lines stay raw', <<"PERL");
my \$a = <DATA>; binmode(DATA, ":utf8"); my \$b = <DATA>; chomp \$b;
print length(\$a), " ", length(\$b), " ", (eof(DATA) ? "eof" : "more"), "\\n";
__END__
x1\r
\xc3\xa9t\xc3\xa9
PERL

{
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    mkdir "$dir/Kd";
    open my $m, '>', "$dir/Kd/Mod.pm" or die;
    print $m "package Kd::Mod;\nsub rd { scalar <DATA> }\nsub tl { tell(DATA) }\nsub rw { seek(DATA, 0, 0); scalar <DATA> }\n1;\n__DATA__\nmodline\n";
    close $m;
    open my $e, '>', "$dir/Kd/End.pm" or die;
    print $e "package Kd::End;\nsub rd { my \$l = <DATA>; defined \$l ? \$l : \"undef\\n\" }\n1;\n__END__\npodline\n";
    close $e;
    test_data('#1716 a module\'s __DATA__ is its file (tell / seek); a module\'s __END__ opens no DATA', <<"PERL");
use lib '$dir';
use Kd::Mod; use Kd::End;
print "tl=", Kd::Mod::tl(), " rd=", Kd::Mod::rd(), "rw=", Kd::Mod::rw(), "end=", Kd::End::rd();
PERL
}
