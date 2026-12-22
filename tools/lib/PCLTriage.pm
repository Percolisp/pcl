# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLTriage;

# PCLTriage -- the ONE reading of a task's "marked silent wrong" label, shared
# by tools/task-triage.pl (exit criterion 1's count, whose header states the
# rule) and tools/where-we-are.pl (the same count over time).

use strict;
use warnings;
use Exporter 'import';
our @EXPORT_OK = qw(silent_marked);

# Is the task marked silent wrong by its CURRENT label: the subject first, then
# the newest `LABEL:` line, and only a description with no LABEL line whole.
sub silent_marked {
    my ($subject, $desc) = @_;
    return 1 if $subject =~ /silent[- ]wrong/i;
    my @labels = $desc =~ /^LABEL:[ \t]*(.*)$/mg;
    return $labels[-1] =~ /^silent\b/i ? 1 : 0 if @labels;
    return $desc =~ /SILENT[- ]WRONG/ ? 1 : 0;
}

1;
