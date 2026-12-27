# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the base class of a Test:: helper module, over the Test::Builder PCL's TAP layer supplies (cl/pcl-test.lisp).

# Test::Builder::Module -- what a test module inherits (`use base
# 'Test::Builder::Module'`): an import that sets the plan and exports by
# Exporter's rules, and ->builder, the one Test::Builder object (#6627).
#
# perl's own file is a front of the Test2 stack: its import calls
# Test2::API::test2_load, which here would start a SECOND test layer beside
# the one that holds the plan and the counter.  The interface is perl's
# (perldoc Test::Builder::Module); the builder it answers with is PCL's.

package Test::Builder::Module;

use strict;

use Test::Builder;
require Exporter;

our @ISA     = qw(Exporter);
our $VERSION = '1.302199';

# `use Your::Module tests => 23, import => [qw(this that)]`: the import lists
# go to Exporter, every other argument to the builder's plan.
sub import {
    my ($class, @args) = @_;
    return 1 if $class eq __PACKAGE__;    # the base class exports nothing

    my $test = $class->builder;
    $test->exported_to(scalar caller);
    $class->import_extra(\@args);
    my @names = $class->_strip_imports(\@args);
    $test->plan(@args);

    # No names: all of @EXPORT.  Its scalars (Test::More's $TODO) are given here,
    # because one of them in the list makes Exporter load Exporter::Heavy.
    my $to = caller;
    no strict 'refs';
    if (!@names && !@{"$class\::EXPORT_FAIL"}) {
        my @all = @{"$class\::EXPORT"};
        @names = grep { !m{^\$} } @all;
        if (@names) {
            for (@all) { *{"$to\::$1"} = \${"$class\::$1"} if m{^\$(\w+)\z} }
        }
    }
    local $Exporter::ExportLevel = $Exporter::ExportLevel + 1;
    $class->Exporter::import(@names);
}

# Takes every `import => [LIST]` pair out of @$args and returns the names.
sub _strip_imports {
    my ($class, $args) = @_;
    my (@names, @rest);
    while (@$args) {
        my $arg = shift @$args;
        if (defined $arg && $arg eq 'import') { push @names, @{ shift @$args } }
        else                                  { push @rest, $arg }
    }
    @$args = @rest;
    return @names;
}

# A module's own hook: it may take arguments of its own out of the list.
sub import_extra { }

sub builder { return Test::Builder->new }

1;
