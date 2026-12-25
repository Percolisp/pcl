# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- perl's own Test2::API, run as it is; this file only tells PCL's Test::Builder that the Test2 stack is there.

# ONE COUNTER (#7563).  PCL's Test::Builder (lib/Test/Builder.pm) writes through
# the TAP kernel, which is much faster to start than the Test2 stack.  A program
# that loads the Test2 stack itself has a second counter then, so from here on
# its Test::Builder is perl's own, which writes through the top hub -- whichever
# of the two was loaded first.

package Test2::API;

use strict;
use warnings;

our $VERSION = '1.302199';

# What the parse of a caller must know (perl's file has the bodies).
sub context_do(&;@);
sub no_context(&;$);
sub intercept(&);
sub intercept_deep(&);
sub release($;$);

builtin::load_displaced('Test2/API.pm');
Test::Builder->_move_to_test2
  if $INC{'Test/Builder.pm'} && Test::Builder->can('_move_to_test2');

1;
