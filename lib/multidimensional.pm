# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

# `no multidimensional;` makes perl reject (or warn about), at compile time, the $h{1,2} spelling of a
# multidimensional hash (`use multidimensional` allows it again).
# The real module is an op checker in XS.  PCL compiles valid Perl and does not
# check it (CLAUDE.md, design principle 9), so a program the module accepts runs
# the same with both methods doing nothing; one it rejects is accepted.  The
# file exists since task #6842: `no multidimensional` LOADS its module, as perl's does.

package multidimensional;
use strict;
use warnings;

our $VERSION = '0.014';

sub import   { return }
sub unimport { return }

1;
