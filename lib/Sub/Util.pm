# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

#
# Pure-Perl shim for Sub::Util.  The real module is XS (it borrows
# List::Util's compiled core).  PCL cannot rename a compiled CL closure;
# prototypes ARE tracked (the runtime registry behind __pcl_set_prototype /
# CORE::prototype), and the *return contract* of these functions is what
# callers depend on:
#
#   set_subname / set_prototype return the SAME code ref back, so they can be
#   chained (`set_subname name => set_prototype '&@' => sub {...}`).
#
# Critically, merely *defining* set_subname here flips Sub::Defer's
# `_CAN_SUBNAME` to true, which makes defer_sub use its pure-Perl anonymous
# closure branch instead of the string-eval branch.  PCL's string eval runs
# in a subprocess and cannot capture the enclosing lexicals
# ($undeferred / $deferred_info), so the eval branch silently produces a
# broken deferred stub.  The closure branch captures them correctly, which is
# what makes Moo's lazy/sub-classed constructor bootstrap work.

package Sub::Util;
use strict;
use warnings;
use Exporter 'import';

our @EXPORT_OK = qw(
    prototype set_prototype
    subname set_subname
);

our $VERSION = "1.63";

sub prototype {
    my ($code) = @_;
    return CORE::prototype($code);
}

sub set_prototype {
    my ($proto, $code) = @_;
    # The XS dies on a bad code argument, as Scalar::Util's does (s502e review).
    if (!ref $code) { require Carp; Carp::croak("set_prototype: not a reference") }
    if (builtin::reftype($code) ne 'CODE') { require Carp; Carp::croak("set_prototype: not a subroutine reference") }
    return CORE::__pcl_set_prototype($code, $proto);
}

# subname / set_subname (#3529): the sub's NAME is ONE runtime record -- the
# one `sub NAME` writes and B's GV reads (builtin::sub_name); set_subname
# rewrites it (builtin::set_sub_name), as perl gives the CV a new GV.  It does
# NOT install the sub anywhere.  subname reads it through B's own reader, so
# the two cannot disagree: a named sub's 'Pkg::name', an anonymous sub's
# 'Pkg::__ANON__' (its compiling package).  `caller' answers the same record
# (#8653); an anonymous sub that reads no frame is no level of its walk (#233).
sub subname {
    my ($code) = @_;
    if (!ref $code || builtin::reftype($code) ne 'CODE') {
        require Carp; Carp::croak("Not a subroutine reference");
    }
    require B;
    my ($stash, $name) = B::svref_2object($code)->_name_parts;
    defined $stash
        or die "PCL: Sub::Util::subname: this sub has no recorded name or package\n";
    # perl 5.40.3's subname formats the name as a C string: it ENDS at a
    # NUL (set_subname("main::x\0y", ...) answers main::x; B's GV keeps it).
    (my $full = "${stash}::$name") =~ s/\0.*//s;
    return $full;
}

sub set_subname {
    my ($name, $code) = @_;
    # A GLOB value stands for its sub, and is the answer as given
    # (ListUtil.xs set_subname; Role::Tiny hands Moo the value of
    # `*{"${to}::DOES"} = $sub`, #7440).
    my $sub = $code;
    if (ref(\$code) eq "GLOB") {
        no strict "refs";
        if (!defined &$code) { require Carp; Carp::croak("Undefined subroutine $code") }
        $sub = \&$code;
    }
    if (!ref $sub || builtin::reftype($sub) ne "CODE") {
        require Carp; Carp::croak("set_subname: not a subroutine reference");
    }
    # perl's qualification: a name with no package is in main; a leading
    # `::` is main's; the old `'` package separator is `::` (5.38 / 5.40).
    $name = "$name";
    $name =~ s/'/::/g;
    $name = "main$name" if $name =~ /\A::/;
    $name = "main::$name" if $name !~ /::/;
    builtin::set_sub_name($sub, $name);
    return $code;
}

1;
