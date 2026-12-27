#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# op-alias.pl -- every operator of op-matrix.pl as a `foreach' item that the
# loop writes to: is the item a copy, a variable, or read-only?  One question
# with one answer an operator, so it is a table of its own and small (batch
# s556m, #8539; in op-matrix.pl it would repeat #1391 in every operator).
#
#   op-alias.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
use strict;
use warnings;
use FindBin;
use lib $FindBin::Bin, "$FindBin::Bin/../lib";
use ClosedSet;
use OpMatrix;

ClosedSet::cli('op-alias', \&OpMatrix::alias_cells);
