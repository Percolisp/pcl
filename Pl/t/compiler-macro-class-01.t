#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# compiler-macro-class-01.t -- a compiler macro of the runtime may only SAVE
# TIME; one that changes what the call MEANS is behind %p-define-rewritten-call
# (#8235).
#
# SBCL's EVAL applies a call of a global function directly and never asks its
# compiler macro, and EVAL is what runs a program's file-level statements on
# its first run, every statement of a string eval, of `do FILE' and of
# `pcl -e'.  Four rewrites changed the answer (`map { $_ .= 1 } $h{a}',
# `grep', `undef @h{LIST}', `\(@h{LIST})'), so the same line was right in a sub
# and wrong at file level.  %p-define-rewritten-call makes such a name a MACRO,
# which every road expands.
#
# A NEW compiler macro fails row 2.  Ask: does the FUNCTION, called with the
# same arguments evaluated, give the same answer?  Yes: add the name to
# %SPEED_ONLY with the reason.  No (the rewrite passes a place, a box or a
# context the function cannot recover): define the call with
# %p-define-rewritten-call, and add no name here.

use strict;
use warnings;
use Test::More;
use FindBin qw($RealBin);

my $PEEK = 'reads a growing buffer live instead of through its snapshot: the same text';
my %SPEED_ONLY = (
    'pcl p-true-p'          => 'a comparison\'s truth twin, or the peek: the same truth',
    'pcl ,name'             => "string comparisons (%def-overloaded-str-cmp): $PEEK",
    'pcl ,truth'            => "their truth twins: $PEEK",
    'pcl p-length'          => $PEEK,
    'pcl p-defined'         => $PEEK,
    'pcl p-index'           => $PEEK,
    'pcl p-rindex'          => $PEEK,
    'pcl p-str-cmp'         => $PEEK,
    'pcl p-!'               => $PEEK,
    'pcl p-not'             => $PEEK,
    'pcl p-substr'          => "extraction only: $PEEK",
    'pcl p-substr-bytes'    => "extraction only: $PEEK",
    'pcl p-vec'             => $PEEK,
    'pcl p-=~'              => "a match without /g: $PEEK",
    'bytes pl-length'       => $PEEK,
    'pcl p-gethash'         => 'asks a stash for one key instead of building its view',
    'pcl p-delete'          => 'asks a stash for one key; a delete through the view writes through too',
    'pcl p-exists'          => 'asks a stash for one key instead of building its view',
    'pcl p-print'           => 'a fixed-arity entry of the same writer',
    'pcl p-say'             => 'a fixed-arity entry of the same writer',
    'pcl p-join'            => 'a slice read as values, not as cells: join keeps neither',
    'pcl builtin::pl-libm'  => 'a typed foreign call instead of the dispatched one',
);

# (defined, rewritten): two hashes "PKG NAME" => "FILE:LINE" for the given
# (label, text) pairs: names with a compiler macro (or an SBCL source
# transform, the same fault), names behind %p-define-rewritten-call.
sub scan {
    my @src = @_;
    my (%defined, %rewritten);
    while (my ($label, $text) = splice @src, 0, 2) {
        my ($pkg, $line) = ('pcl', 0);
        for (split /\n/, $text) {
            $line++;
            $pkg = lc $1 if /^\(in-package :?"?([^\s")]+)/;
            next if /^\s*;/;
            $defined{"$pkg $1"}   = "$label:$line" if /\((?:sb-c:+)?(?:define-compiler-macro|define-source-transform|deftransform)\s+(\S+)/;
            $rewritten{"$pkg $1"} = "$label:$line" if /^\(%p-define-rewritten-call\s+(\S+)/;
        }
    }
    return (\%defined, \%rewritten);
}

# 1: the scanner itself (a row that could never fail would prove nothing).
my ($d, $r) = scan('a', "(define-compiler-macro p-x (&whole f a) f)\n;; (define-compiler-macro p-no (a) a)\n"
                      . "  (define-compiler-macro ,name (a) a)\n(%p-define-rewritten-call p-x (a) %p-x-f \"d\")\n"
                      . "(in-package :bytes)\n(define-compiler-macro pl-y (a) a)\n");
is_deeply([$d, $r],
          [{ 'pcl p-x' => 'a:1', 'pcl ,name' => 'a:3', 'bytes pl-y' => 'a:6' }, { 'pcl p-x' => 'a:4' }],
          'the scanner finds a compiler macro and a rewritten call, by package, not in a comment');

# 2-4: the runtime as it is.
my @src;
for my $f (sort glob "$RealBin/../../cl/*.lisp") {
    open my $h, '<', $f or die "$f: $!";
    local $/;
    (my $label = $f) =~ s{^.*/}{};
    push @src, $label, scalar <$h>;
}
($d, $r) = scan(@src);
is_deeply([map { "$_ at $d->{$_}" } grep { !$SPEED_ONLY{$_} && !$r->{$_} } sort keys %$d], [],
          'every compiler macro only saves time (%SPEED_ONLY) or is behind %p-define-rewritten-call');
is_deeply([grep { !$d->{$_} } sort(keys %SPEED_ONLY, keys %$r)], [],
          'every listed name and every rewritten call still has a compiler macro');
is_deeply([grep { $r->{$_} } sort keys %SPEED_ONLY], [], 'no name is in both groups');

done_testing;
