# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package File::Spec;
use strict;

# perl's shape (#7424): File::Spec is a thin class that inherits every method
# from the platform's class, and PCL's platforms are all File::Spec::Unix
# (lib/File/Spec/Unix.pm, where the methods and their notes are).  A program
# may read the platform out of @File::Spec::ISA.  perl's own file asks a table
# keyed on $^O and requires "File/Spec/$module.pm"; its other platform classes
# load by name from perl's library, as they do under perl.
our $VERSION = '3.91';

require File::Spec::Unix;
our @ISA = ('File::Spec::Unix');

1;
