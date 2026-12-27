# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- as lib/Test/More.pm: perl's interface over lib/Test/Builder.pm.

package Test::Simple;

use strict;
use warnings;

use Test::Builder::Module;

our $VERSION = '1.302199';
our @ISA     = qw(Test::Builder::Module);
our @EXPORT  = qw(ok);

sub ok ($;$) {
    return Test::Simple->builder->ok(@_);
}

1;
