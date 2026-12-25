# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- perl's own Test::Builder::Tester drives the Test2 stack under Test::Builder; loading that stack first gives it perl's own Test::Builder (#6260).

package Test::Builder::Tester;

use strict;
use warnings;

our $VERSION = '1.302199';

use Test2::API ();

our @EXPORT = qw(test_out test_err test_fail test_diag test_test line_num);

builtin::load_displaced('Test/Builder/Tester.pm');

1;
