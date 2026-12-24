#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/ns-ids.pl --examples: the example program of each entry of the published
# list, for a script to run (the audit, docs/not-supported-audit-s555.md).  Run
# it directly:   prove tools/t/ns-ids.t
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);

my $tool = "$RealBin/../ns-ids.pl";
my $dir  = tempdir(CLEANUP => 1);

sub run_on {
  my ($name, $text) = @_;
  open my $fh, '>:raw', "$dir/$name" or die "$dir/$name: $!";
  print $fh $text;
  close $fh or die "$dir/$name: $!";
  my $out = `$^X $tool --examples --file $dir/$name 2>&1`;
  return ($out, $? >> 8);
}

my ($out, $rc) = run_on('ok.md', <<'MD');
<a id="ns-line"></a>
## An Example: line wins over the block above it

```perl
print "the block\n";
```

Example: ``print `echo x`, "a\\n";`` -- perl `x`, PCL `y`.

<a id="ns-block"></a>
## The first perl block

```
not perl
Example: not a line of the text
```

```perl
print 1;
print "\n";
```

```perl
print 2;
```

<a id="ns-none"></a>
## No example

Text.
MD
is($rc, 0, '--examples exits 0');
is($out, "ns-line\tprint `echo x`, \"a\\\\\\\\n\";\\n\n"
       . "ns-block\tprint 1;\\nprint \"\\\\n\";\\n\n",
   'the Example: line, else the first perl block, one line each, escaped; an entry with neither is absent');

($out, $rc) = run_on('bad.md', "<a id=\"ns-x\"></a>\n## X\n\nExample: print 1;\n");
isnt($rc, 0, 'an Example: line without its double backquotes is an error, not an entry without an example');
like($out, qr/line 4: an Example: line without/, '... that names the line');

$out = `$^X $tool --examples 2>&1`;
is($? >> 8, 0, 'the published list itself reads');
like($out, qr/^ns-\S+\t\S/, '... and holds an example');

done_testing();
