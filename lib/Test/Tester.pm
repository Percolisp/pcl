# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- as lib/Test/Builder/Tester.pm: perl's own module over perl's own Test::Builder (#6260).

package Test::Tester;

use strict;
use warnings;

our $VERSION = '1.302199';

use Test2::API ();

our @EXPORT = qw(run_tests check_tests check_test cmp_results show_space);

builtin::load_displaced('Test/Tester.pm');

1;
