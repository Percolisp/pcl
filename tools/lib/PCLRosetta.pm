# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLRosetta;
# PCLRosetta -- the HELD-OUT CORPORA's RULES, in one place (task #2104, s543o;
# the second corpus s544c; the third, a second KIND of program, s545d; the
# fourth, a third kind -- CPAN distributions' own tests -- s547a;
# docs/rosetta-plan.md sections 2, 7, 8 and 9).
# tools/rosetta-corpus is the ONE recipe that applies them (`--corpus
# rosetta|pwc|pwcin|pwcz|pwcfed|pwcb|cpanr|cpand|cpanrb|cpanrc|cpanrd|cpanre|cpandb|cpandc|cpandd|cpanx|cpanxb|cpanxc`, default rosetta); Pl/t/verdict-register-01.t reads the
# class list, the corpora and their manifests from here; tools/t/rosetta-corpus.t
# drives them on synthetic trees.
#
# FOUR CORPORA, ONE RECIPE (rule 11): a corpus is a DESCRIPTOR (corpus($name),
# below) -- its upstream and pinned commit, its candidate rule, its order, its
# STATIC SELECTION (the word filter, or the kind it picks out), its selection
# (every candidate, or a WALK to a sample size under an author cap), its cache
# directory and its three files in baselines/.  The admission, the drift pass,
# the manifest, verify, run, classify and reduce are the same code for all.
#
# LICENCE, A HARD RULE: Rosetta Code's text is GFDL 1.2, and the Perl Weekly
# Challenge solutions are their authors' text.  No program text and no
# expected output is ever checked into the repository -- only these rules, the
# MANIFEST (names and digests), the CAUSE TABLE and the HISTORY of the number.
use strict;
use warnings;
use Exporter 'import';
use Digest::SHA ();
use PCLDistPrereq ();   # @UNBUILT_REFUSALS (s553x)
use PCLFaces ();   # the abort text of the EXHAUSTED class (s550c, #6372)
our @EXPORT_OK = qw(static_refusal static_words input_kind_refusal name_kind_refusal @INPUT_WORDS @INPUT_VECTORS
                    task_of program_id class_of read_manifest
                    @CLASSES $UPSTREAM $PINNED $AREA $SPARSE
                    $PERL_TIMEOUT $REBUILD_TIMEOUT $MAX_OUTPUT $ADDRESS_SPACE_KB $FILE_BLOCKS
                    corpus corpora pwc_candidate pwc_program_id order_key in_half plan_chunk
                    cpan_dist_name cpan_author cpanr_frame board_dist_names cpanr_unpack cpanr_kind
                    tree_digest @CPANR_KINDS @CPANR_FILE_REASONS cpanr_dist_reason
                    cpand_dep_facts);

# ── THE SOURCE ─────────────────────────────────────────────────────────────
# The pinned commit of the s493 clone (2026-09-20): every name and digest in
# the manifest is a fact of THIS commit.  A new commit is a new corpus, with a
# new manifest and a history that restarts -- never a silent refresh.
our $UPSTREAM = 'https://github.com/acmeism/RosettaCodeData';
our $PINNED   = '1d475861d7141ef2fafff293d9339f56e4b0f5db';
our $AREA     = 'rosetta';          # DIR/corpus/rosetta/NNNN-task.pl
our $SPARSE   = '/Task/*/Perl/*';   # the only paths the checkout needs (non-cone)

# ── THE STATIC SELECTION (verbatim from the s493 select.pl) ─────────────────
# A program is a candidate only if its text names nothing that touches a file,
# a process, the network, the clock or chance.  A crude word filter on
# purpose: it throws away good programs (any `open`, a `time` in a comment),
# never keeps a program whose answer depends on the world.  The NUMBER in a
# program's name is its place among the candidates in sorted path order, so
# changing this regex renumbers the corpus: it is part of the corpus's
# identity, like the commit.
my $STATIC_REFUSE = qr/\b(?:system|exec|fork|unlink|rmdir|rename|socket|kill|chmod|chown|truncate|mkdir|symlink|sleep|alarm|rand|srand|time|localtime|gmtime|times|threads|STDIN|ARGV|getc|readline|opendir|glob|open|sysopen|select|wait|waitpid|dump|syscall|ioctl|shm\w+|msg\w+|sem\w+)\b|`|<>|\$\$|\$0|%ENV|\bqx\b|IO::|Net::|LWP|HTTP|Socket|Tk\b|Gtk|SDL|Win32|Imager|GD\b|DBI|Time::|File::|Term::|Curses|OpenGL|Inline|FFI|XS\b/;

# The first word of the static filter a program's text matches, or undef.
sub static_refusal {
    my ($code) = @_;
    return $code =~ $STATIC_REFUSE ? $& : undef;
}

# EVERY word of the static filter a program's text matches (s545d), in text
# order: the filter's own match at each position of the text where it matches
# (a look-ahead scan, so a match that begins inside another is seen too) --
# empty exactly when static_refusal is undef.  The filter is NOT changed: it
# is part of every corpus's identity.
sub static_words {
    my ($code) = @_;
    my @w;
    push @w, $1 while $code =~ /(?=($STATIC_REFUSE))/g;
    return @w;
}

# ── THE THIRD CORPUS'S KIND: SCRIPTS THAT REFER TO INPUT (s545d; the rule of
# the draw in briefs-and-rules-for-claude-subagents/s545/s545d-prompt.md,
# fixed before anything was read; docs/rosetta-plan.md section 8) ──────────
# The fresh sample (pwc) refused every candidate whose text names `@ARGV`,
# STDIN or `<>` -- reading input is what most real scripts do.  The INPUT
# words of the filter's list: ARGV (also @ARGV, $ARGV: the filter matches the
# bare word), STDIN, `<>` (also `<<>>`), readline, getc.  A bare `shift` at
# file level is not in the list and does not count.
our @INPUT_WORDS = ('ARGV', 'STDIN', '<>', 'readline', 'getc');
my %INPUT_WORD = map { ($_ => 1) } @INPUT_WORDS;

# input_kind_refusal($code) -> undef when the text is of the INPUT kind: the
# static filter refuses it AND every word of the list it matches is an input
# word.  Otherwise why not: the FIRST other word it matches (a file, a
# process, the network, the clock, chance, `$0` -- refused as before, counted
# by that word), or 'unrefused' (the filter keeps it: the first sample's kind,
# not this one).
sub input_kind_refusal { my ($code) = @_; return _kind_refusal($code, \%INPUT_WORD) }

# name_kind_refusal($code) (s554d, the fresh draw of the first kind): the same
# question with the ONE word `$0` -- the text names its own script and nothing
# else the filter lists.
sub name_kind_refusal { my ($code) = @_; return _kind_refusal($code, { '$0' => 1 }) }

sub _kind_refusal {
    my ($code, $words) = @_;
    my @w = static_words($code);
    return 'unrefused' if !@w;
    my ($other) = grep { !$words->{$_} } @w;
    return $other;
}

# THE INPUT VECTORS of the fed draw of the second kind (s554d, #6881; RULED in
# briefs-and-rules-for-claude-subagents/s554/s554d-prompt.md so that nobody
# chooses an input per program): V1..V5, tried in this order.  A program's
# input is the FIRST under which perl admits it with an output that is not its
# output with no input.  They are part of the corpus's identity, like the filter.
our @INPUT_VECTORS = (
    { args => [qw(3 1 4 1 5 9 2 6)],       stdin => "3 1 4 1 5 9 2 6\n" },
    { args => ['5'],                       stdin => "5\n" },
    { args => [qw(perl weekly challenge)], stdin => "perl weekly challenge\n" },
    { args => [],                          stdin => "3 1 4 1 5 9 2 6\nperl weekly challenge\n5\n" },
    { args => ['10 20 30'],                stdin => '' },
);

# The task of a candidate path RELATIVE to the clone ("Task/<task>/Perl/...pl"),
# or undef for a path of any other shape (the sparse checkout holds no other).
sub task_of {
    my ($rel) = @_;
    return $rel =~ m{^Task/([^/]+)/Perl/.*\.pl$}s ? $1 : undef;
}

# NNNN-task: the candidate's number, then its task with every run of
# non-alphanumerics made one `-`, cut to 40 bytes (the s493 spelling).
sub program_id {
    my ($n, $task) = @_;
    (my $t = $task) =~ s/[^A-Za-z0-9]+/-/g;
    return sprintf("%04d-%s", $n, substr($t, 0, 40));
}

# ── THE DYNAMIC ADMISSION (tools/rosetta-corpus build) ─────────────────────
# tools/everyday-smoke.pl --bless-expect is THE admission (three perl runs,
# one a copy at another path from another cwd, all agreeing in STDOUT and
# status), run with these two limits; then two rules of the s493 selection
# that the runner does not have: there must be output, and not too much.
our $PERL_TIMEOUT     = 8;           # seconds per perl run
our $ADDRESS_SPACE_KB = 4_000_000;   # `ulimit -v` per perl run (the s493 limit)
our $MAX_OUTPUT       = 200_000;     # bytes of STDOUT, at most
our $FILE_BLOCKS      = 262_144;     # `ulimit -f` per perl run (s544c): 128 MB in dash's 512-byte blocks, 256 MB in
                                     # bash's -- a program cannot fill the disk (or a RAM /tmp) in its eight seconds
#
# THE CLOCK IS DECIDED ONCE.  The 8 s limit is a WALL-CLOCK rule, so a program
# near it is admitted on a quiet box and refused on a loaded or slower one
# (the first s543o build, at load 15, refused 0478-Fibonacci-word for time: it
# runs 7.8 s here at load 9 -- s493 and the 2026-11-24 bless admitted it).  A
# rebuild therefore does not re-decide it: when the manifest describes the
# commit being built, the programs it names are admitted at the runner's
# default timeout, and only the other candidates face the 8 s rule.  Every
# other rule (completion, three agreeing runs, the other path, output, size)
# is re-checked for every program; a corpus DEFINED fresh (no manifest for its
# commit) is defined by the 8 s rule alone.
our $REBUILD_TIMEOUT  = 60;          # tools/everyday-smoke.pl's default, the 2026-11-24 bless's

# ── THE CLASSES (docs/rosetta-plan.md section 3) ───────────────────────────
# A differing program's FIRST-COMPLAINT class: where the narrowing starts, not
# a cause.  The order of the tests IS the rule (the s543 classify.pl, with a
# timeout read from the runner's verdict).
our @CLASSES = qw(SILENT LOUD NOT-SUPPORTED DROPPED MODULE-MISSING NOTICE TIMEOUT EXHAUSTED);

# class_of($verdict, $rc, $want_rc, $err) -> a class, or undef for `same`.
sub class_of {
    my ($verdict, $rc, $want_rc, $err) = @_;
    return undef if $verdict eq 'same';
    $err = '' if !defined $err;
    return 'TIMEOUT'        if $verdict eq 'TIMEOUT';
    return 'DROPPED'        if $err =~ /statement dropped|PCL: refused|PCL: unsupported/;
    return 'NOT-SUPPORTED'  if $err =~ /not supported|not-supported/i;
    return 'MODULE-MISSING' if $err =~ /Can't locate|loadable object/;
    return 'EXHAUSTED'      if $err =~ $PCLFaces::EXHAUSTED_RE;   # the ONE abort test (s550c)
    return 'LOUD'           if $rc != $want_rc && $rc != 0;
    return 'NOTICE'         if $err =~ /\S/;
    return 'SILENT';
}

# ── THE SECOND CORPUS: THE PERL WEEKLY CHALLENGE (s544c; docs/rosetta-plan.md
# section 7, "The fresh sample") ─────────────────────────────────────────────
# THE RULE OF THE SAMPLE was fixed in s544/s544c-prompt.md BEFORE the fetch
# (nine clauses; clauses 5-8 as the reviewing session ruled them on
# 2026-12-01, before any program was seen).  In code:
#   1  the source and its pin: corpus('pwc')->{upstream} / {pinned} -- the
#      head of the default branch at the fetch; every name and digest is a
#      fact of that commit
#   2  a CANDIDATE is a path matching pwc_candidate(); its AUTHOR is the
#      second path component
#   3  the ORDER is the hex SHA-256 of "<commit>:<path>", ascending (order_key)
#   4  the static filter is static_refusal(), verbatim (the Rosetta rule)
#   5  the admission is exactly the Rosetta admission (a non-zero exit is
#      refused unless the program declares `# expect-rc: N`)
#   6  at most FIVE ADMITTED programs per author in a sample: a candidate whose
#      author already has five admitted is skipped as `author-cap`, never read
#      or run; a refusal uses up nothing
#   7  SAMPLE A = the HALF of the order whose key begins 0-7 (in_half): the
#      first 500 admitted of it, walked in the order by PREFIX chunks
#      (plan_chunk) -- or, when the half runs out first, EVERYTHING it admits
#      (not an error: the build's count is the N of `PWC-A: n of N`)
#   8  SAMPLE B = the other half (keys 8-f), its own cap: RESERVED, never
#      read, built, run or named until the exit
#   THE RESET (s544c, 2026-12-01 18:3x, before any program was read or run):
#   the brief said 1,000 at three per author, A a prefix and B what follows;
#   the pinned commit has 19,315 candidates of only 215 authors, so three per
#   author held at most 576 -- the reviewing session reset 6-8 from path
#   counts alone (docs/rosetta-plan.md section 7).
#   9  nothing of a program enters the repository
our $PWC_UPSTREAM = 'https://github.com/manwar/perlweeklychallenge-club';
# THE PIN (s544c member 1): `git ls-remote <upstream> HEAD` at 2026-12-01
# 18:16:18 EET, taken ONCE before anything of the repository was seen; never
# moved.  A new commit is a new sample with a new manifest and history.
our $PWC_PINNED = 'a0c5b7336f19f646f5f6a5dd45ea704d2c1db21b';

# The candidate rule of clause 2, on a path RELATIVE to the clone:
# (challenge number as written, author, file) or the empty list.
sub pwc_candidate {
    my ($rel) = @_;
    return $rel =~ m{^challenge-(\d+)/([^/]+)/perl/([^/]+)\.pl\z}s ? ($1, $2, $3) : ();
}

# The ORDER of clause 3: nobody chose it and nobody can tune it.
sub order_key {
    my ($commit, $rel) = @_;
    return Digest::SHA::sha256_hex("$commit:$rel");
}

# The HALF of clauses 7-8 (N1): is an order KEY in the sample's half -- its
# first hex digit one of the half's?  A half is { name, first, other,
# other_first } of a descriptor; first and other_first together are the
# sixteen hex digits, so every key is in exactly one half.
sub in_half {
    my ($half, $key) = @_;
    my $d = substr($key, 0, 1);
    die "in_half: '$key' is not a hex order key\n" if $d !~ /^[0-9a-f]\z/;
    return index($half->{first}, $d) >= 0 ? 1 : 0;
}

# A pwc program's NAME: its 1-based POSITION in the order of clause 3 among
# all the candidates (so the corpus sorted by name IS the sample's order),
# then c<challenge>-<author>-<file> with every run of other characters made
# one `-`, cut to 64 bytes.  The position alone identifies the program at
# the pinned commit; the rest is for a reader.
sub pwc_program_id {
    my ($pos, $challenge, $author, $file) = @_;
    die "pwc_program_id: position $pos does not fit five digits\n" if $pos > 99_999;
    (my $tail = "c$challenge-$author-$file") =~ s/[^A-Za-z0-9]+/-/g;
    return substr(sprintf("%05d-%s", $pos, $tail), 0, 64);
}

# plan_chunk -- the next admission CHUNK of a WALK (clauses 6-7 as ruled):
# a PREFIX of the remaining order, so that a walk in chunks admits exactly the
# set a strictly sequential walk admits.
#
#   plan_chunk(\@cands, $i, \%admitted_by_author, $admitted, $sample, $cap, $static)
#     @cands     the candidates in order: { author => ..., ... }
#     $i         the index of the first candidate without a verdict
#                (one with {by_name} is refused `static` with that word before the
#                cap is asked: it is never read and never uses up a place, s556d)
#     $static    a code ref: candidate -> undef (it passes) or the refusal
#                (the word, or 'unreadable'); called ONLY for a candidate the
#                sequential walk would read
#   -> ($j, \@verdicts, \@pending)
#     $j         the index after the chunk
#     @verdicts  [ index, 'author-cap' | 'static', detail ] for the candidates
#                decided while planning (in order)
#     @pending   the indexes the admission must decide, in order
#
# The chunk is cut (a) after the pending candidate that makes the pending
# count equal to the programs still needed (if all were admitted, the walk
# would stop exactly there -- nothing after it is read), and (b) BEFORE the
# first candidate whose cap status is undecided: its author's admitted count
# plus the author's pending candidates in this chunk reach the cap.  A
# candidate whose author already HAS the cap admitted is decided (author-cap)
# and costs nothing.  The caller applies the admission's verdicts in order and
# calls again with $j until $admitted == $sample or the candidates run out.
sub plan_chunk {
    my ($cands, $i, $by_author, $admitted, $sample, $cap, $static) = @_;
    my $need = $sample - $admitted;
    die "plan_chunk: nothing is needed ($admitted of $sample admitted)\n" if $need <= 0;
    my (@verdicts, @pending, %pend);
    my $j = $i;
    while ($j < @$cands) {
        if (defined $cands->[$j]{by_name}) { push @verdicts, [$j, 'static', $cands->[$j]{by_name}]; $j++; next }
        my $au   = $cands->[$j]{author};
        my $have = $by_author->{$au} // 0;
        if (defined $cap && $have >= $cap) { push @verdicts, [$j, 'author-cap', '']; $j++; next }
        last if defined $cap && $have + ($pend{$au} // 0) >= $cap;    # (b): undecided -- the next chunk starts here
        my $why = $static->($cands->[$j]);
        if (defined $why) { push @verdicts, [$j, 'static', $why]; $j++; next }
        push @pending, $j;
        $pend{$au}++;
        $j++;
        last if @pending == $need;                                    # (a)
    }
    return ($j, \@verdicts, \@pending);
}

# ── THE FOURTH CORPUS, THE THIRD KIND: A RANDOM SAMPLE OF PURE-PERL CPAN
# DISTRIBUTIONS' OWN TESTS (s547a; the rule of the draw in
# briefs-and-rules-for-claude-subagents/s547/s547a-prompt.md, FIXED there
# before anything was fetched; docs/rosetta-plan.md section 9) ─────────────
# In code:
#   1  THE FRAME: the CPAN index 02packages.details.txt.gz, fetched ONCE; its
#      SHA-256 and its `Last-Updated:` line are the pin.  A CANDIDATE is a
#      distribution NAME (cpan_dist_name: column 3's path without its author
#      directories, its version and its archive suffix); a name under several
#      paths takes the path with the most package lines, ties by the greater
#      path in string order (cpanr_frame)
#   2  THE ORDER: ascending SHA-256 of "cpanr-s547:<name>" (order_key with the
#      salt as its first part); HALF A = first hex digit 0-7; half B is never
#      fetched, read, run, counted by name or listed
#   3  refused by name before any fetch: a CPAN board distribution (`board`,
#      board_dist_names), perl itself (`perl-core`)
#   4  THE WALK (tools/rosetta-corpus build): each candidate in the order
#      fetched (one request at a time, retried once, else `fetch`), unpacked
#      into its own new empty directory (cpanr_unpack; an entry with an
#      absolute path or a `..` component refuses the whole archive: `unpack`),
#      judged by 5, admitted by 6; the first 150 admitted, or all admitted among
#      the first 1,500 walked; at most TWO admitted per author directory
#   5  THE KIND, static, the first reason that applies (cpanr_kind): xs,
#      no-lib, no-tests, pcl-ships-it, no-meta, non-core-dep (its modules recorded)
#   6  ADMISSION per test file, perl only, confined: the runner's --bless-expect
#      in the dist layout (three runs, two in place and one in a copy of the
#      whole distribution at another path; exit 0; 60 s; the 64 MB cap) and not a
#      `1..0` skip-all; a distribution is admitted with its first 20 admitted
#      files in name order (`file-cap` counts the rest), or refused by its
#      files' most frequent reason (cpanr_dist_reason)
#   7  THE NUMBER counts distributions (the runner's dist layout): IDENTICAL =
#      every admitted file gives perl's STDOUT and status
#   8  every execution of a fetched file confined, one PCL process at a time
our $CPANR_MIRROR = 'https://cpan.metacpan.org';
our $CPANR_FRAME  = 'modules/02packages.details.txt.gz';   # under the mirror
our $CPANR_SALT   = 'cpanr-s547';                          # the order: sha256("cpanr-s547:<name>")
# The archive suffixes of clause 1: every suffix the frame at the pin holds
# (measured 2026-12-05: .tar.gz 272,937 package lines, .tgz 1,766, .zip 705,
# .tar.bz2 92, .pm.gz 31).  A path with none of them is not a name the rule
# can make: cpan_dist_name dies (rule 12) -- at the pin there is none.
my $ARCHIVE_SUFFIX = qr/(?:\.tar\.gz|\.tgz|\.tar\.bz2|\.zip|\.pm\.gz)\z/;

# The NAME of clause 1: the path's last component without its archive suffix
# and its version (`-v?[0-9][0-9a-z._]*`, then an optional `-TRIAL`, up to the
# suffix).  A path whose last component carries no such version keeps it all.
sub cpan_dist_name {
    my ($path) = @_;
    my ($b) = $path =~ m{([^/]+)\z} or die "cpan_dist_name: '$path' is not a path\n";
    $b =~ s/$ARCHIVE_SUFFIX// or die "cpan_dist_name: '$path' has no archive suffix the rule knows\n";
    $b =~ s/-v?[0-9][0-9a-z._]*(?:-TRIAL)?\z//;
    die "cpan_dist_name: '$path' makes no name\n" if !length $b;
    return $b;
}

# The AUTHOR DIRECTORY of a frame path (A/AU/AUTHOR/...): its third component.
sub cpan_author {
    my ($path) = @_;
    my @c = split m{/}, $path;
    die "cpan_author: '$path' is not A/AU/AUTHOR/...\n" if @c < 4;
    return $c[2];
}

# cpanr_frame(TEXT of 02packages.details.txt) ->
#   ({ name => { name, path, packages, author } }, { header line key => value }, package lines,
#    { package => its path } (s551f: the fifth corpus resolves a module to its distribution by it))
# Clause 1's tie rule: the path with the MOST package lines, ties by the
# GREATER path in string order.
sub cpanr_frame {
    my ($text) = @_;
    my ($head, $body) = split /\r?\n\r?\n/, $text, 2;
    die "cpanr_frame: no blank line after the header: not an 02packages file\n" if !defined $body;
    my %h = map { /^([A-Za-z-]+):\s*(.*?)\s*$/ ? ($1 => $2) : () } split /\r?\n/, $head;
    my (%count, $lines, %pkg);
    for my $l (split /\r?\n/, $body) {
        next if $l !~ /\S/;
        my @f = split ' ', $l;
        die "cpanr_frame: a package line without three columns: '$l'\n" if @f != 3;
        $count{ $f[2] }++;
        $lines++;
        $pkg{ $f[0] } = $f[2];
    }
    my %by;
    push @{ $by{ cpan_dist_name($_) } }, $_ for keys %count;
    my %c;
    for my $n (keys %by) {
        my ($best) = sort { $count{$b} <=> $count{$a} || $b cmp $a } @{ $by{$n} };
        $c{$n} = { name => $n, path => $best, packages => $count{$best}, author => cpan_author($best),
                   paths => scalar @{ $by{$n} } };
    }
    return (\%c, \%h, $lines // 0, \%pkg);
}

# The CPAN board's distribution NAMES (clause 3), from its list
# (baselines/cpan-board-dists.tsv: a build directory `Name-VERSION-N` or a
# path ending in `Name-VERSION`): the CPAN shell's `-N` build suffix off, then
# the name rule.
sub board_dist_names {
    my ($file) = @_;
    open my $fh, '<:raw', $file or die "board_dist_names: $file: $!\n";
    my %n;
    while (defined(my $l = <$fh>)) {
        next if $l =~ /^\s*#/ || $l !~ /\S/;
        my ($d) = split /\t/, $l;
        my ($b) = $d =~ m{([^/]+?)/*\z};
        $b =~ s/(-v?[0-9][0-9a-z._]*)-\d+\z/$1/;    # Algorithm-Diff-1.201-0 -> Algorithm-Diff-1.201
        $b =~ s/-v?[0-9][0-9a-z._]*\z//;
        $n{$b} = 1;
    }
    close $fh;
    return \%n;
}

# cpanr_unpack(ARCHIVE, DEST) -> (ROOT, undef) or (undef, why): clause 4's
# unpack INTO ITS OWN NEW EMPTY DIRECTORY DEST (created here; it must not
# exist).  An entry with an absolute path or a `..` component -- a link's
# TARGET included: a link is an entry that names a second path -- refuses the
# whole archive, before anything is written.  The ROOT is the archive's one
# top-level directory when every entry lies inside it (the CPAN convention),
# else DEST.  A .tar.gz / .tgz / .tar.bz2 is read by core Archive::Tar; a .zip
# is listed and checked by `unzip -Z1`, extracted by `unzip` (which makes links
# only after every file), and its links' targets are checked after it.
sub _bad_path { my ($p) = @_; return $p =~ m{^/} || grep({ $_ eq '..' } split m{/+}, $p) ? 1 : 0 }
sub cpanr_unpack {
    my ($archive, $dest) = @_;
    die "cpanr_unpack: $dest exists: an archive is unpacked into a NEW empty directory\n" if -e $dest || -l $dest;
    require File::Path;
    File::Path::make_path($dest);
    my @names;
    if ($archive =~ /\.(?:tar\.gz|tgz|tar\.bz2)\z/) {
        require Archive::Tar;
        my $tar = Archive::Tar->new;
        no warnings q(once);
        local $Archive::Tar::WARN = 0;
        local $Archive::Tar::CHMOD = 0;   # the archive's modes are not copied: a read-only directory would stop the extraction (and the cleanup)
        $tar->read($archive) or return (undef, 'unpack: the archive cannot be read: ' . (Archive::Tar->error // 'no error text'));
        my @e = $tar->get_files;
        for my $e (@e) {
            my $p = $e->full_path;
            return (undef, "unpack: an entry with an absolute path or a .. component: $p") if _bad_path($p);
            return (undef, "unpack: a link entry whose target has an absolute path or a .. component: $p -> " . $e->linkname)
                if ($e->is_symlink || $e->is_hardlink) && _bad_path($e->linkname);
        }
        for my $e (@e) {
            (my $p = $e->full_path) =~ s{^(?:\./)+}{};
            next if !length $p || $p eq '.';
            if ($e->is_hardlink) {   # a second name of a file already written: its bytes, copied inside DEST
                (my $t = $e->linkname) =~ s{^(?:\./)+}{};
                require File::Copy; require File::Basename;
                File::Path::make_path(File::Basename::dirname("$dest/$p"));
                File::Copy::copy("$dest/$t", "$dest/$p") or return (undef, "unpack: the hard link $p -> $t cannot be copied: $!");
                next;
            }
            $tar->extract_file($e, "$dest/$p") or return (undef, "unpack: extracting $p failed: " . ($tar->error // ''));
        }
        @names = map { $_->full_path } @e;
    } elsif ($archive =~ /\.zip\z/) {
        my @list = `unzip -Z1 -- \Q$archive\E 2>/dev/null`;
        return (undef, 'unpack: the archive cannot be read (unzip -Z1 exit ' . ($? >> 8) . ')') if $? != 0;
        chomp @list;
        for my $p (@list) { return (undef, "unpack: an entry with an absolute path or a .. component: $p") if _bad_path($p) }
        system({ 'unzip' } 'unzip', '-qq', '-o', $archive, '-d', $dest) == 0
            or return (undef, 'unpack: unzip exit ' . ($? >> 8));
        require File::Find;
        my $bad;
        File::Find::find({ no_chdir => 1, wanted => sub { $bad //= $_ if -l $_ && _bad_path(readlink($_) // '') } }, $dest);
        return (undef, "unpack: a link whose target has an absolute path or a .. component: $bad") if defined $bad;
        @names = @list;
    } else {
        return (undef, 'unpack: not an archive (a single compressed file)');
    }
    my %top = map { m{^(?:\./)*([^/]+)} ? ($1 => 1) : () } grep { length && $_ ne '.' && $_ ne './' } @names;
    my @top = keys %top;
    return (@top == 1 && -d "$dest/$top[0]" && !-l "$dest/$top[0]") ? ("$dest/$top[0]", undef) : ($dest, undef);
}

# Every file below ROOT, relative, sorted (File::Find, links not followed;
# a link is listed as a file).
sub _tree_files {
    my ($root) = @_;
    require File::Find;
    my @f;
    File::Find::find({ no_chdir => 1, wanted => sub {
        return if $_ eq $root;
        push @f, substr($_, length($root) + 1) if -l $_ || -f _;
    } }, $root);
    return sort @f;
}

# THE KIND of clause 5 (static, on the unpacked tree): -> (undef, []) when the
# distribution is of the kind, else (the FIRST reason that applies, \@modules)
# -- the modules only for non-core-dep.  pcl_lib => { 'Foo/Bar.pm' => 1 }: the
# checkout's lib/ files (relative); perl => the perl version whose core counts
# (default $], this box's perl).
our @CPANR_KINDS = qw(xs no-lib no-tests pcl-ships-it no-meta non-core-dep);
sub cpanr_kind {
    my ($root, %a) = @_;
    my @files = _tree_files($root);
    for my $f (@files) {
        my ($top) = $f =~ m{^([^/]+)/};
        next if defined $top && ($top eq 't' || $top eq 'xt');
        return ('xs', []) if $f =~ /\.(?:xs|c|cc|cpp|h)\z/;
    }
    my @pm = grep { m{^lib/.+\.pm\z} } @files;
    return ('no-lib', []) if !@pm;
    return ('no-tests', []) if !grep { m{^t/[^/]+\.t\z} } @files;
    return ('pcl-ships-it', []) if grep { $a{pcl_lib}{ substr($_, 4) } } @pm;
    require CPAN::Meta;
    my $meta;
    for my $m ('META.json', 'META.yml') {
        next if !-f "$root/$m";
        $meta = eval { CPAN::Meta->load_file("$root/$m") };
        last if $meta;
    }
    return ('no-meta', []) if !$meta;
    require Module::CoreList;
    my $perl = $a{perl} // $];
    no warnings q(once);
    my $core = $Module::CoreList::version{$perl} or die "cpanr_kind: Module::CoreList does not know perl $perl\n";
    my $req = $meta->effective_prereqs->merged_requirements([qw(runtime build test)], ['requires']);
    my @bad;
    for my $m (sort $req->required_modules) {
        if ($m eq 'perl') { push @bad, 'perl' if !$req->accepts_module('perl', $perl); next }
        if (!exists $core->{$m}) { push @bad, $m; next }
        push @bad, $m if !$req->accepts_module($m, $core->{$m} // 0);
    }
    return ('non-core-dep', \@bad) if @bad;
    return (undef, []);
}

# ── THE FIFTH CORPUS, THE FOURTH KIND: CPAN DISTRIBUTIONS WHOSE WHOLE
# DEPENDENCY CLOSURE IS PURE PERL (s551f; the rule of the draw in
# briefs-and-rules-for-claude-subagents/s551/s551f-prompt.md, FIXED there
# before anything was fetched; docs/rosetta-plan.md section 10) ─────────────
# In code (the closure itself: PCLDistPrereq::closure):
#   1  the frame and the order are the fourth corpus's (its pinned index, NOT
#      re-fetched; sha256 of "cpanr-s547:<name>", half A); a CANDIDATE is a
#      distribution kind 3's walk classified non-core-dep (its journal, its
#      kept tarballs); past kind 3's 1,500 walked the walk goes on in the same
#      order, fetching, each position judged by kind 3's static kind
#      (cpanr_kind), to at most 4,000 walked.  A distribution on the CPAN board
#      or in the CPAN-R corpus is refused by name (`board`, `cpanr`)
#   2  the closure: the candidate's runtime, test and build requires; a module
#      core in perl 5.40.3 at the required version adds nothing; any other is
#      resolved through the pinned index and its distribution's RUNTIME
#      requires followed, to the fixed point
#   3  the closure is refused by the first reason that applies
#      (PCLDistPrereq::@CLOSURE_REFUSALS); a dependency's static facts are
#      cpand_dep_facts below
#   4  the strata: M = a closure holding the distribution Moo, O = the rest;
#      the first 60 admitted of each, at most two per author directory within
#      a stratum
#   5  a dependency's tarball by the index's path, one request at a time,
#      retried once, its sha256 kept; unpacked by cpanr_unpack; its tests never run
#   6  THE ONE @INC RULE: -I t/lib -I lib of the candidate, then the lib/ of
#      every closure distribution in closure order, perl's side and PCL's alike
#   7  admission per test file: kind 3's, the address space at 256 MB
#   8  THE NUMBER: CPAN-D: n of N distributions identical to perl, files: f of F,
#      M: n of N, O: n of N
#   9  every execution of a fetched file confined, one PCL process at a time
#
# cpand_dep_facts(ROOT) -> { xs => [FILE...], build => WHY | undef }: a
# dependency distribution's static facts (clause 3) on its unpacked tree.
#   xs     its .xs / .c / .h files -- outside t/ and xt/, kind 3's reading of
#          "anywhere" (a test's helper is not the module's)
#   build  why it cannot be loaded from its lib/ without a build step: no lib/
#          holding a .pm (its modules at the root by the classic layout, or
#          none), a module GENERATED at build time (a `*.PL` under lib/, a
#          `*.pm.PL` anywhere outside t/ and xt/), or a Makefile.PL / Build.PL
#          that lists a non-empty PL_FILES / PL_files
sub cpand_dep_facts {
    my ($root) = @_;
    my @files = _tree_files($root);
    my (@xs, @pl);
    for my $f (@files) {
        my ($top) = $f =~ m{^([^/]+)/};
        next if defined $top && ($top eq 't' || $top eq 'xt');
        push @xs, $f if $f =~ /\.(?:xs|c|h)\z/;
        push @pl, $f if $f =~ m{^lib/.+\.PL\z} || $f =~ /\.pm\.PL\z/;
    }
    my $listed;
    for my $b ('Makefile.PL', 'Build.PL') {
        next if !-f "$root/$b" || -l "$root/$b";
        open my $fh, '<:raw', "$root/$b" or next;
        my $t = do { local $/; <$fh> } // '';
        close $fh;
        $listed //= "its $b lists $1" if $t =~ /\b(PL_FILES|PL_files)\b\s*=>\s*\{\s*[^\s}]/;
    }
    my $build = !grep({ m{^lib/.+\.pm\z} } @files) ? 'no lib/ holding a .pm'
              : @pl                                ? "a module generated at build time ($pl[0])"
              :                                      $listed;
    return { xs => \@xs, build => $build };
}

# A distribution tree's DIGEST (the manifest's per-distribution line, so
# `verify` sees every file of it, not only the test files): SHA-256 over the
# sorted "relative path NUL sha256-of-content (a link: 'link:' its target)"
# lines, the corpus's own expectation files left out (skip => CODE(rel)).
sub tree_digest {
    my ($root, %a) = @_;
    my $d = Digest::SHA->new(256);
    for my $f (_tree_files($root)) {
        next if $a{skip} && $a{skip}->($f);
        my $h = -l "$root/$f" ? 'link:' . (readlink("$root/$f") // '')
                              : Digest::SHA->new(256)->addfile("$root/$f", 'b')->hexdigest;
        $d->add("$f\0$h\n");
    }
    return $d->hexdigest;
}

# Clause 6's FILE reasons, in the order the brief lists them (a distribution
# none of whose files is admitted is refused by its files' most frequent
# reason; a tie goes to the reason listed first -- the rule names no tie, this
# order is the brief's own); huge-output is the runner's 64 MB cap.
our @CPANR_FILE_REASONS = qw(perl-fails nondeterministic timeout skip-all huge-output);
sub cpanr_dist_reason {
    my ($by) = @_;    # { reason => files }
    my %rank = map { ($CPANR_FILE_REASONS[$_] => $_) } 0 .. $#CPANR_FILE_REASONS;
    for my $r (keys %$by) { die "cpanr_dist_reason: '$r' is not a file reason of clause 6\n" if !exists $rank{$r} }
    my ($r) = sort { $by->{$b} <=> $by->{$a} || $rank{$a} <=> $rank{$b} } keys %$by;
    return $r;
}

# ── THE CORPORA ─────────────────────────────────────────────────────────────
# corpus($name) -> the descriptor, or undef for an unknown name.
#   name      the --corpus word
#   label     the result line's name (`ROSETTA: N of M ...`, `PWC-A: ...`)
#   area      DIR/corpus/<area>/<name>.pl, and the manifest's key prefix
#   upstream / pinned / clone / sparse
#             the source, the pinned commit (undef: not pinned yet -- build
#             refuses without --commit), the clone's directory under DIR/work,
#             the non-cone sparse-checkout patterns
#   select    'all'  -- every candidate the static filter keeps, numbered in
#                       sorted path order (Rosetta, s493)
#             'walk' -- the order of `order_key`, a PREFIX-chunk walk to
#                       `sample` admitted programs under `cap` per author;
#                       `candidate` (path -> challenge, author, file) and
#                       `program_id` (position, those three -> the name)
#   half      (walk) the sample's HALF of the order: { name, first (the hex
#             digits a key of the half begins with), other, other_first };
#             only the half is walked, the other is never read (in_half)
#   run_out   (walk) 'all': a half that runs out before `sample` admitted
#             gives everything it admits (N3); absent: running out dies
#   dir_fn    the PCLPaths function that names the corpus's home (DIR)
#   manifest / causes / history / outdir
#             paths relative to the checkout
#   title     the manifest's first header line; licence: its licence line
#   confine   1: every execution of a program of the corpus (admission, drift,
#             run) is CONFINED (tools/lib/PCLConfine.pm; the runner's --confine
#             with PCLPaths::confined_dir as the cache root); absent = unconfined
#             (Rosetta: its programs were never vetted either, but have run on
#             this box since s493; `run --confine` confines one run of it)
#   static    the STATIC SELECTION (s545d): code -> undef (a candidate of the
#             corpus) or the refusal, counted by that word -- static_refusal
#             for rosetta and pwc, input_kind_refusal for pwcin
#   kind      (optional) the kind of program the static selection keeps, one
#             line for BUILD-INFO and the manifest's sample line
#   clone_dir_fn  (optional, s545d) the PCLPaths function naming the home of
#             ANOTHER corpus whose clone this one shares (pwcin reads pwc's:
#             the same repository at the same pin -- one fetch serves both);
#             absent = the clone lives under the corpus's own home
#   as        (optional, s554d) the ONE script name every execution of a program
#             starts it under (the runner's --as), so that `$0` is one text on both sides
#   seen_in   (optional, s554d; walk) corpora of the same order whose programs
#             are not unread: a candidate one of their manifests names is `seen`
#   seen_first  (optional, s556d) 1: `seen` is asked by NAME before the author cap
#             and before the text is read (the set admitted is the same; the counts
#             say how many the earlier samples took); absent = after the kind test
#   vectors   (optional, s554d; walk) the input vectors a program is admitted
#             under, the first that it READS; its number is the manifest's fifth column
#   apart     (optional, s554d) a corpus of the same order whose programs are
#             counted apart in the run (the runner's --strata): `not-in-NAME` / `also-in-NAME`
my %PWC_HALF_A = (name => 'A', first => '01234567', other => 'B', other_first => '89abcdef');
my %CORPUS = (
    rosetta => {
        name => 'rosetta', label => 'ROSETTA', area => $AREA,
        upstream => $UPSTREAM, pinned => $PINNED, clone => 'RosettaCodeData', sparse => [$SPARSE],
        select => 'all', dir_fn => 'rosetta_dir', static => \&static_refusal,
        manifest => 'baselines/rosetta-corpus.tsv', causes => 'baselines/rosetta-causes.tsv',
        history  => 'baselines/rosetta-history.tsv', outdir => '.rosetta',
        title    => 'the MANIFEST of the Rosetta corpus (tools/rosetta-corpus; docs/rosetta-plan.md section 2)',
        licence  => "Rosetta Code's text is GFDL 1.2",
    },
    pwc => {
        name => 'pwc', label => 'PWC-A', area => 'pwc',
        upstream => $PWC_UPSTREAM, pinned => $PWC_PINNED, clone => 'perlweeklychallenge-club',
        sparse => ['/challenge-*/*/perl/*.pl'],
        select => 'walk', sample => 500, cap => 5, dir_fn => 'pwc_dir', static => \&static_refusal,
        half => { %PWC_HALF_A },
        run_out => 'all',   # a half that runs out before the sample size gives ALL it admits (N3)
        confine  => 1,    # the 2026-12-01 18:4x ruling: not vetted -- every execution under PCLConfine
        candidate => \&pwc_candidate, program_id => \&pwc_program_id, order_key => \&order_key,
        manifest => 'baselines/pwc-corpus.tsv', causes => 'baselines/pwc-causes.tsv',
        history  => 'baselines/pwc-history.tsv', outdir => '.pwc',
        title    => 'the MANIFEST of the fresh sample, Perl Weekly Challenge sample A (tools/rosetta-corpus --corpus pwc; docs/rosetta-plan.md section 7)',
        licence  => "The Perl Weekly Challenge solutions are their authors' text",
    },
    # THE SECOND KIND (s545d): scripts that REFER TO INPUT -- the candidates of
    # the SAME half A, at the same pin and in the same order, that the static
    # filter refuses ONLY for input words (input_kind_refusal), admitted by the
    # same admission (no arguments, an empty STDIN: does a script written to
    # take input do what perl does when it gets none), five per author (a cap of
    # its own), the first 500 or all.  A program's NAME is the one it has in
    # the whole order, as in pwc.
    pwcin => {
        name => 'pwcin', label => 'PWC-IN', area => 'pwcin',
        upstream => $PWC_UPSTREAM, pinned => $PWC_PINNED, clone => 'perlweeklychallenge-club',
        sparse => ['/challenge-*/*/perl/*.pl'], clone_dir_fn => 'pwc_dir',
        select => 'walk', sample => 500, cap => 5, dir_fn => 'pwcin_dir', static => \&input_kind_refusal,
        kind => 'scripts that refer to input: the static filter refuses the text and every word of its list the text'
              . ' matches is an input word (' . join(' ', @INPUT_WORDS) . '); run with no arguments and an empty STDIN',
        half => { %PWC_HALF_A },
        run_out => 'all', confine => 1,
        candidate => \&pwc_candidate, program_id => \&pwc_program_id, order_key => \&order_key,
        manifest => 'baselines/pwcin-corpus.tsv', causes => 'baselines/pwcin-causes.tsv',
        history  => 'baselines/pwcin-history.tsv', outdir => '.pwcin',
        title    => 'the MANIFEST of the second kind of program, scripts that refer to input: Perl Weekly Challenge half A (tools/rosetta-corpus --corpus pwcin; docs/rosetta-plan.md section 8)',
        licence  => "The Perl Weekly Challenge solutions are their authors' text",
    },
    # THE THIRD KIND (s547a): a RANDOM sample of pure-Perl CPAN DISTRIBUTIONS'
    # own tests -- the walk FETCHES (the frame, then each candidate's tarball),
    # a program is a distribution's test file and its GROUP is the distribution
    # (layout 'dist'; tools/everyday-smoke.pl --layout dist), the number counts
    # distributions.  select 'dists': the fetching walk of clauses 1-6.
    #   mirror / frame / salt   where the index and the tarballs come from, the
    #                           index's path under it, the order's salt
    #   walk_max                clause 4: everything admitted among the first N walked
    #   file_cap                clause 6: the first N admitted files of a distribution
    #   admit_timeout           clause 6: seconds per perl run
    #   amendment               the rule's amendments in force (1: the taint switch of a test
    #                           file's first line is passed, PCLDistPrereq::dist_perl_switches);
    #                           a walk's journal is bound to it (work/params.json)
    cpanr => {
        name => 'cpanr', label => 'CPAN-R', area => 'cpanr',
        upstream => $CPANR_MIRROR, mirror => $CPANR_MIRROR, frame => $CPANR_FRAME, salt => $CPANR_SALT,
        select => 'dists', layout => 'dist', sample => 150, walk_max => 1500, cap => 2, file_cap => 20,
        admit_timeout => 60, amendment => 1, half => { %PWC_HALF_A }, confine => 1, dir_fn => 'cpanr_dir',
        kind => 'the test files of pure-Perl CPAN distributions that need NOTHING but core perl (no XS; lib/ and t/*.t;'
              . ' every requires of runtime, build and test core in this perl) -- no Makefile.PL / Build.PL is run;'
              . ' each test file run from its distribution\'s root with the taint switch of its first line (as `make test`),'
              . ' -I t/lib -I lib, no arguments, an empty STDIN',
        manifest => 'baselines/cpanr-corpus.tsv', causes => 'baselines/cpanr-causes.tsv',
        history  => 'baselines/cpanr-history.tsv', outdir => '.cpanr',
        title    => 'the MANIFEST of the third kind of program, a random sample of pure-Perl CPAN distributions\' own tests (tools/rosetta-corpus --corpus cpanr; docs/rosetta-plan.md section 9)',
        licence  => "CPAN distributions are their authors' text under their own licences",
    },
    # THE FRESH DRAW OF THE THIRD KIND (s553d;
    # briefs-and-rules-for-claude-subagents/s553/s553d-prompt.md): THE SAME RULE
    # over the SAME frame and order, on a part nobody had read -- B1, first hex
    # digit 8-b (cpanr walked 0-7); B2 (c-f) stays reserved for the next fresh
    # draw.  Made from the cpanr descriptor below the table (rule 11), so only
    # what differs is written there:
    #   frame_from      as cpand's: the frame is READ from cpanr's home, by the
    #                   sha256 cpanr's manifest pins, never fetched
    #   refuse_deps_of  the third refusal by name (`seen-as-dep`): a distribution
    #                   the named corpus's manifest (each of a list's: s555c) lists as a dependency (`# dep:`)
    #                   has run under PCL and is not an unread unit
    #   half{word}      what the messages call the piece of the order (default `half`)
    # THE FOURTH KIND (s551f): CPAN distributions whose WHOLE dependency closure
    # is pure Perl, their own tests run with the closure on @INC.  select
    # 'closure': the walk of clauses 1-7 above (cpand_dep_facts) over kind 3's
    # candidates.  Beside the cpanr keys:
    #   frame_from        the corpus whose pinned frame (checked against its
    #                     manifest's header), journal and kept tarballs this one reads
    #   walk_max          clause 1: at most N positions of the half walked
    #   strata            clause 4: [NAME, the distribution a closure must hold], ...,
    #                     [NAME] (every other admitted candidate)
    #   stratum_size      clause 4: the first N admitted of each stratum; cap is per
    #                     author directory WITHIN a stratum
    #   max_closure       clause 3: `too-large` above N distributions
    #   address_space_kb  clause 7: `ulimit -v` of the admission's and the drift
    #                     pass's perl runs (kind 3 ran at $ADDRESS_SPACE_KB)
    cpand => {
        name => 'cpand', label => 'CPAN-D', area => 'cpand',
        upstream => $CPANR_MIRROR, mirror => $CPANR_MIRROR, frame => $CPANR_FRAME, salt => $CPANR_SALT, frame_from => 'cpanr',
        select => 'closure', layout => 'dist', walk_max => 4000, cap => 2, file_cap => 20,
        strata => [['M', 'Moo'], ['O']], stratum_size => 60, max_closure => 40, address_space_kb => 262_144,
        admit_timeout => 60, amendment => 1, half => { %PWC_HALF_A }, confine => 1, dir_fn => 'cpand_dir',
        kind => 'the test files of CPAN distributions whose whole dependency closure is pure Perl (kind 3\'s non-core-dep'
              . ' candidates; every runtime, build and test requires not core in this perl resolved through the pinned index,'
              . ' each dependency\'s runtime requires followed: no XS, a lib/, no build step, a META, at most 40 distributions,'
              . ' no perl above this one) -- dependencies unpacked, nothing built, no Makefile.PL / Build.PL is run;'
              . ' each test file run from its distribution\'s root with the taint switch of its first line (as `make test`),'
              . ' -I t/lib -I lib, then the lib/ of every closure distribution in closure order, no arguments, an empty STDIN',
        manifest => 'baselines/cpand-corpus.tsv', causes => 'baselines/cpand-causes.tsv',
        history  => 'baselines/cpand-history.tsv', outdir => '.cpand',
        title    => 'the MANIFEST of the fourth kind of program, CPAN distributions whose whole dependency closure is pure Perl (tools/rosetta-corpus --corpus cpand; docs/rosetta-plan.md section 10)',
        licence  => "CPAN distributions are their authors' text under their own licences",
    },
);
$CORPUS{cpanrb} = {
    %{ $CORPUS{cpanr} },
    name => 'cpanrb', label => 'CPAN-R2', area => 'cpanrb', frame_from => 'cpanr', refuse_deps_of => 'cpand',
    half => { name => 'B1', word => 'part', first => '89ab', other => 'B2', other_first => 'cdef' }, dir_fn => 'cpanrb_dir',
    manifest => 'baselines/cpanrb-corpus.tsv', causes => 'baselines/cpanrb-causes.tsv',
    history  => 'baselines/cpanrb-history.tsv', outdir => '.cpanrb',
    title    => 'the MANIFEST of the FRESH DRAW of the third kind of program, a random sample of pure-Perl CPAN distributions\' own tests from a part of the order no corpus had read (tools/rosetta-corpus --corpus cpanrb; docs/rosetta-plan.md section 9)',
};
# THE SECOND FRESH DRAW OF THE THIRD KIND (s555c;
# briefs-and-rules-for-claude-subagents/s555/s555c-prompt.md): cpanrb's rule on
# the next part, B2a = first hex digit c, d; B2b (e, f) stays reserved.  The third
# refusal reads the CPAN-X closures' dependencies as well.
$CORPUS{cpanrc} = {
    %{ $CORPUS{cpanrb} },
    name => 'cpanrc', label => 'CPAN-R3', area => 'cpanrc', refuse_deps_of => ['cpand', 'cpanx'],
    half => { name => 'B2a', word => 'part', first => 'cd', other => 'B2b', other_first => 'ef' }, dir_fn => 'cpanrc_dir',
    manifest => 'baselines/cpanrc-corpus.tsv', causes => 'baselines/cpanrc-causes.tsv',
    history  => 'baselines/cpanrc-history.tsv', outdir => '.cpanrc',
    title    => 'the MANIFEST of the SECOND FRESH DRAW of the third kind of program, a random sample of pure-Perl CPAN distributions\' own tests from a part of the order no corpus had read (tools/rosetta-corpus --corpus cpanrc; docs/rosetta-plan.md section 9)',
};
# DRAW ROUND 1 OF THE BUDGET, THE THIRD KIND (s556r1;
# briefs-and-rules-for-claude-subagents/s556/s556r1-prompt.md): cpanrc's rule on
# the next part, B2b1 = first hex digit e; B2b2 (f) stays reserved.  The third
# refusal reads the two later closure corpora's dependencies as well (cpanrc's
# own manifest lists none: its kind has no dependency but core perl).
$CORPUS{cpanrd} = {
    %{ $CORPUS{cpanrc} },
    name => 'cpanrd', label => 'CPAN-R4', area => 'cpanrd', refuse_deps_of => ['cpand', 'cpanx', 'cpandb', 'cpanxb'],
    half => { name => 'B2b1', word => 'part', first => 'e', other => 'B2b2', other_first => 'f' }, dir_fn => 'cpanrd_dir',
    manifest => 'baselines/cpanrd-corpus.tsv', causes => 'baselines/cpanrd-causes.tsv',
    history  => 'baselines/cpanrd-history.tsv', outdir => '.cpanrd',
    title    => 'the MANIFEST of DRAW ROUND 1 of the third kind of program, a random sample of pure-Perl CPAN distributions\' own tests from a part of the order no corpus had read (tools/rosetta-corpus --corpus cpanrd; docs/rosetta-plan.md section 9)',
};
# DRAW ROUND 2 OF THE BUDGET, THE THIRD KIND (s558r1;
# briefs-and-rules-for-claude-subagents/s558/s558r1-prompt.md): cpanrd's rule on
# the last part, B2b2 = first hex digit f; no part of the order stays reserved
# (other_first is empty).  The third refusal reads CPAN-D3's dependencies as well.
$CORPUS{cpanre} = {
    %{ $CORPUS{cpanrd} },
    name => 'cpanre', label => 'CPAN-R5', area => 'cpanre', refuse_deps_of => ['cpand', 'cpanx', 'cpandb', 'cpanxb', 'cpandc'],
    half => { name => 'B2b2', word => 'part', first => 'f', other => 'none', other_first => '' }, dir_fn => 'cpanre_dir',
    manifest => 'baselines/cpanre-corpus.tsv', causes => 'baselines/cpanre-causes.tsv',
    history  => 'baselines/cpanre-history.tsv', outdir => '.cpanre',
    title    => 'the MANIFEST of DRAW ROUND 2 of the third kind of program, a random sample of pure-Perl CPAN distributions\' own tests from a part of the order no corpus had read (tools/rosetta-corpus --corpus cpanre; docs/rosetta-plan.md section 9)',
};
# THE FRESH DRAW OF THE FOURTH KIND (s555d; the rule in
# briefs-and-rules-for-claude-subagents/s555/s555d-prompt.md; docs/rosetta-plan.md
# section 10): THE SAME RULE over the same frame and order, on the part B1 cpanrb
# walked.  Made from the cpand descriptor; what differs:
#   walk_from         the corpus whose journal says which positions are candidates
#                     (its non-core-dep) and whose kept tarballs hold them; absent = frame_from
#   refuse_dists_of   the corpora whose admitted distributions are refused by name
#                     (`cpanr`); absent = frame_from
#   refuse_deps_of    as cpanrb's, a list: the corpora whose dependencies are `seen-as-dep`
#   kept_from         more kept tarball stores a dependency is looked up in before it is fetched
$CORPUS{cpandb} = {
    %{ $CORPUS{cpand} },
    name => 'cpandb', label => 'CPAN-D2', area => 'cpandb', dir_fn => 'cpandb_dir', half => { %{ $CORPUS{cpanrb}{half} } },
    walk_from => 'cpanrb', refuse_dists_of => ['cpanr', 'cpanrb'], refuse_deps_of => ['cpand', 'cpanx'], kept_from => ['cpanr', 'cpand'],
    manifest => 'baselines/cpandb-corpus.tsv', causes => 'baselines/cpandb-causes.tsv',
    history  => 'baselines/cpandb-history.tsv', outdir => '.cpandb',
    title    => 'the MANIFEST of the FRESH DRAW of the fourth kind of program, CPAN distributions whose whole dependency closure is pure Perl, from a part of the order no closure walk had read (tools/rosetta-corpus --corpus cpandb; docs/rosetta-plan.md section 10)',
};
# THE SECOND FRESH DRAW OF THE FOURTH KIND (s556r2, draw round 1 of the details
# plan's budget; briefs-and-rules-for-claude-subagents/s556/s556r2-prompt.md):
# cpandb's rule on the part B2a (c, d) cpanrc walked; B2b (e, f) is not touched here.
# The refusals by name read every earlier corpus's manifest.
$CORPUS{cpandc} = {
    %{ $CORPUS{cpandb} },
    name => 'cpandc', label => 'CPAN-D3', area => 'cpandc', dir_fn => 'cpandc_dir', half => { %{ $CORPUS{cpanrc}{half} } },
    walk_from => 'cpanrc', refuse_dists_of => ['cpanr', 'cpanrb', 'cpanrc'], refuse_deps_of => ['cpand', 'cpandb', 'cpanx', 'cpanxb'],
    kept_from => ['cpanr', 'cpand', 'cpanrb', 'cpandb'],
    manifest => 'baselines/cpandc-corpus.tsv', causes => 'baselines/cpandc-causes.tsv',
    history  => 'baselines/cpandc-history.tsv', outdir => '.cpandc',
    title    => 'the MANIFEST of the SECOND FRESH DRAW of the fourth kind of program, CPAN distributions whose whole dependency closure is pure Perl, from a part of the order no closure walk had read (tools/rosetta-corpus --corpus cpandc; docs/rosetta-plan.md section 10)',
};
# DRAW ROUND 2 OF THE BUDGET, THE FOURTH KIND (s558r2;
# briefs-and-rules-for-claude-subagents/s558/s558r2-prompt.md): cpandb's rule on
# the part B2b1 (e) cpanrd walked; B2b2 (f) is not touched here.  The refusals by
# name read every earlier corpus's manifest.
$CORPUS{cpandd} = {
    %{ $CORPUS{cpandc} },
    name => 'cpandd', label => 'CPAN-D4', area => 'cpandd', dir_fn => 'cpandd_dir', half => { %{ $CORPUS{cpanrd}{half} } },
    walk_from => 'cpanrd', refuse_dists_of => ['cpanr', 'cpanrb', 'cpanrc', 'cpanrd'],
    refuse_deps_of => ['cpand', 'cpandb', 'cpandc', 'cpanx', 'cpanxb'],
    kept_from => ['cpanr', 'cpand', 'cpanrb', 'cpandb', 'cpanrc', 'cpandc'],
    manifest => 'baselines/cpandd-corpus.tsv', causes => 'baselines/cpandd-causes.tsv',
    history  => 'baselines/cpandd-history.tsv', outdir => '.cpandd',
    title    => 'the MANIFEST of DRAW ROUND 2 of the fourth kind of program, CPAN distributions whose whole dependency closure is pure Perl, from a part of the order no closure walk had read (tools/rosetta-corpus --corpus cpandd; docs/rosetta-plan.md section 10)',
};

# THE FIFTH KIND (s553x; the rule in briefs-and-rules-for-claude-subagents/s553/
# s553x-prompt.md with the reviewing session's rulings; docs/rosetta-plan.md
# section 11): the candidates kind 4 refused `xs-dep`, their closures unpacked
# and NOTHING BUILT; perl decides which of them need compiled code.  Made from
# the cpand descriptor; what differs:
#   candidates_from   [CORPUS, VERDICT]: the candidates are the positions that
#                     corpus's journal gives that verdict, from its kept tarballs;
#                     walk_max then counts CANDIDATES
#   refusals          PCLDistPrereq::closure's (an XS distribution is no refusal);
#                     a candidate every file of which perl fails is `needs-xs` or
#                     `perl-fails-other` (unbuilt_failure)
#   sample            the first N admitted over ALL strata, cap per author over all:
#                     the stratum is then a column, not a size
#   hide_compiled     perl's side sees no compiled module beside its own core
#                     (PCLConfine::compiled_inc_dirs)
#   switches          the modules' own plain-Perl switches, for the second
#                     perl-only pass (`switched`): never set in the walk or a run
$CORPUS{cpanx} = {
    %{ $CORPUS{cpand} },
    name => 'cpanx', label => 'CPAN-X', area => 'cpanx', dir_fn => 'cpanx_dir', walk_max => 600, sample => 100,
    candidates_from => ['cpand', 'xs-dep'], refusals => \@PCLDistPrereq::UNBUILT_REFUSALS, hide_compiled => 1,
    switches => 'baselines/cpanx-switches.tsv',
    kind => 'the test files of CPAN distributions whose dependency closure holds a distribution with C files (kind 4\'s xs-dep'
          . ' refusals), the closure unpacked and NOTHING BUILT: admitted when perl passes them with no compiled code beyond its own core;'
          . ' each test file run from its distribution\'s root with the taint switch of its first line (as `make test`),'
          . ' -I t/lib -I lib, then the lib/ of every closure distribution in closure order, no arguments, an empty STDIN',
    manifest => 'baselines/cpanx-corpus.tsv', causes => 'baselines/cpanx-causes.tsv',
    history  => 'baselines/cpanx-history.tsv', outdir => '.cpanx',
    title    => 'the MANIFEST of the fifth kind of program, CPAN distributions whose closure reaches XS, nothing built (tools/rosetta-corpus --corpus cpanx; docs/rosetta-plan.md section 11)',
};

# THE FRESH DRAW OF THE FIFTH KIND (s555x; the rule in
# briefs-and-rules-for-claude-subagents/s555/s555x-prompt.md, fixed before
# anything was fetched; docs/rosetta-plan.md section 11g): THE SAME RULE over the
# SAME candidate list, from the first position cpanx's walk did not judge.  Made
# from the cpanx descriptor; what differs:
#   after           the corpus whose journal's positions are taken out of the candidates
#   refuse_deps_of  (a list here) a distribution one of these corpora's manifests lists as
#                   a dependency is refused by name, `seen-as-dep`, before its closure is built
$CORPUS{cpanxb} = {
    %{ $CORPUS{cpanx} },
    name => 'cpanxb', label => 'CPAN-X2', area => 'cpanxb', dir_fn => 'cpanxb_dir',
    after => 'cpanx', refuse_deps_of => ['cpand', 'cpanx'],
    manifest => 'baselines/cpanxb-corpus.tsv', causes => 'baselines/cpanxb-causes.tsv',
    history  => 'baselines/cpanxb-history.tsv', outdir => '.cpanxb',
    title    => 'the MANIFEST of the FRESH DRAW of the fifth kind of program, CPAN distributions whose closure reaches XS, nothing built (tools/rosetta-corpus --corpus cpanxb; docs/rosetta-plan.md section 11g)',
};

# THE SECOND FRESH DRAW OF THE FIFTH KIND (s558x;
# briefs-and-rules-for-claude-subagents/s558/s558x-prompt.md; section 11h):
# cpanxb's rule after BOTH earlier walks (`after` is a list), the dependencies of
# every earlier closure corpus refused by name.
$CORPUS{cpanxc} = {
    %{ $CORPUS{cpanxb} },
    name => 'cpanxc', label => 'CPAN-X3', area => 'cpanxc', dir_fn => 'cpanxc_dir',
    after => ['cpanx', 'cpanxb'], refuse_deps_of => ['cpand', 'cpandb', 'cpandc', 'cpanx', 'cpanxb'],
    manifest => 'baselines/cpanxc-corpus.tsv', causes => 'baselines/cpanxc-causes.tsv',
    history  => 'baselines/cpanxc-history.tsv', outdir => '.cpanxc',
    title    => 'the MANIFEST of the SECOND FRESH DRAW of the fifth kind of program, CPAN distributions whose closure reaches XS, nothing built (tools/rosetta-corpus --corpus cpanxc; docs/rosetta-plan.md section 11h)',
};

# THE FRESH DRAW OF THE FIRST KIND (s554d, #6881; the rule in
# briefs-and-rules-for-claude-subagents/s554/s554d-prompt.md, fixed before
# anything was read or run; docs/rosetta-plan.md section 7): the scripts of half
# A the filter refuses for `$0` ALONE, the widened clause being that both sides
# start them under one script name.  Made from the pwcin descriptor.
$CORPUS{pwcz} = {
    %{ $CORPUS{pwcin} },
    name => 'pwcz', label => 'PWC-Z', area => 'pwcz', dir_fn => 'pwcz_dir', half => { %PWC_HALF_A },
    static => \&name_kind_refusal, as => 'prog.pl', seen_in => ['pwc', 'pwcin'],
    kind => 'scripts that name $0: the static filter refuses the text and the only word of its list the text matches is $0;'
          . ' every execution starts the program as prog.pl, from its own directory, on both sides; no arguments, an empty STDIN',
    manifest => 'baselines/pwcz-corpus.tsv', causes => 'baselines/pwcz-causes.tsv',
    history  => 'baselines/pwcz-history.tsv', outdir => '.pwcz',
    title    => 'the MANIFEST of the FRESH DRAW of the first kind of program, scripts that name $0: Perl Weekly Challenge half A (tools/rosetta-corpus --corpus pwcz; docs/rosetta-plan.md section 7)',
};

# THE FRESH DRAW OF THE SECOND KIND, FED (s554d, #6881; the same brief;
# docs/rosetta-plan.md section 8): the pwcin descriptor -- the same kind test --
# with the widened clause that a program is given the first input vector it
# reads.  A program of pwcin may be here too (another run of it): counted apart.
$CORPUS{pwcfed} = {
    %{ $CORPUS{pwcin} },
    name => 'pwcfed', label => 'PWC-FED', area => 'pwcfed', dir_fn => 'pwcfed_dir', half => { %PWC_HALF_A },
    vectors => \@INPUT_VECTORS, seen_in => ['pwc'], apart => 'pwcin',
    kind => 'scripts that refer to input, FED: the static filter refuses the text and every word of its list the text'
          . ' matches is an input word (' . join(' ', @INPUT_WORDS) . '); run with the first of the ' . @INPUT_VECTORS
          . ' input vectors (arguments, a STDIN file) under which perl admits it and its output is not its output with no input',
    manifest => 'baselines/pwcfed-corpus.tsv', causes => 'baselines/pwcfed-causes.tsv',
    history  => 'baselines/pwcfed-history.tsv', outdir => '.pwcfed',
    title    => 'the MANIFEST of the FRESH DRAW of the second kind of program, scripts that refer to input, FED: Perl Weekly Challenge half A (tools/rosetta-corpus --corpus pwcfed; docs/rosetta-plan.md section 8)',
};

# THE FRESH DRAW OF THE FIRST KIND THAT CAN BE READ (s556d, #8458; the rule in
# briefs-and-rules-for-claude-subagents/s556/s556d-prompt.md, fixed before
# anything was read or run; docs/rosetta-plan.md section 7j): the FIRST sample's
# descriptor -- its kind, half, order, admission -- behind its author cap: no
# program an earlier sample names, a cap of TWO of its own, 300 or all.
$CORPUS{pwcb} = {
    %{ $CORPUS{pwc} },
    name => 'pwcb', label => 'PWC-A2', area => 'pwcb', dir_fn => 'pwcb_dir', clone_dir_fn => 'pwc_dir', half => { %PWC_HALF_A },
    sample => 300, cap => 2, seen_in => ['pwc', 'pwcin', 'pwcz', 'pwcfed'], seen_first => 1,
    manifest => 'baselines/pwcb-corpus.tsv', causes => 'baselines/pwcb-causes.tsv',
    history  => 'baselines/pwcb-history.tsv', outdir => '.pwcb',
    title    => 'the MANIFEST of the FRESH DRAW of the first kind of program, behind the first sample\'s author cap: Perl Weekly Challenge half A (tools/rosetta-corpus --corpus pwcb; docs/rosetta-plan.md section 7j)',
};

# unbuilt_failure(STDERR, CODE(MODULE) -> the distribution's name | undef,
#   { xs-unbuilt distribution => 1 }) -> (1, DISTRIBUTION | MODULE | '') when a
# failing file's STDERR names a loadable object (clause 3 of the fifth kind) --
# the FIRST such line decides and names the culprit --, else (0).
sub unbuilt_failure {
    my ($err, $dist_of, $unbuilt) = @_;
    my $who = sub { my ($m) = @_; return $dist_of->($m) // $m };
    for my $l (split /\n/, $err // '') {
        return (1, $who->($1)) if $l =~ /Can't locate loadable object for module (\S+)/;
        if ($l =~ m{Can't locate (\S+)\.pm in \@INC}) {
            (my $m = $1) =~ s{/}{::}g;
            my $d = $dist_of->($m);
            return (1, $d) if defined $d && $unbuilt->{$d};
            next;
        }
        return (1, $who->($1)) if $l =~ /^(\w+(?:::\w+)*) object version \S+ does not match bootstrap parameter/;
        return (1, '') if $l =~ /XSLoader|DynaLoader|bootstrap/;
    }
    return (0);
}

sub corpus { my ($name) = @_; return defined $name ? $CORPUS{$name} : undef }
sub corpora { return sort keys %CORPUS }

# ── THE MANIFEST (baselines/rosetta-corpus.tsv, baselines/pwc-corpus.tsv) ───
#   area/name <TAB> sha256 of the .pl <TAB> sha256 of the .expect <TAB> exit status
# (s554d: a corpus with input vectors has a fifth column, `V<n>`, the program's vector -> {vector} = n)
# read_manifest($path) -> ({ key => { pl, expect, rc } }, \%header, undef)
#                      or (undef, undef, "why")
# The header facts are `# key: value` comment lines (source, commit, perl,
# programs; a walked corpus adds sample; a corpus of a KIND adds kind; the
# CPAN-R corpus (s547a) adds frame, frame-updated, distributions and one
#   # dist: <Name> TAB <frame path> TAB <tarball sha256> TAB <tree digest>
# line per admitted distribution, read into $head{dist}{Name}; the CPAN-D corpus
# (s551f) adds dependencies and, per dependency distribution and per admitted
# distribution's closure,
#   # dep: <directory> TAB <frame path> TAB <tarball sha256> TAB <tree digest> [TAB seen-as-dep]
#   # closure: <Name> TAB <stratum> TAB <directory> <directory> ... (closure order)
# read into $head{dep}{directory} and $head{closure}{Name} = { stratum, deps }).
# `seen-as-dep` MARKS a dependency whose distribution lies in the RESERVED
# half of the order (the reviewing session's ruling, s552: a dependency in
# half B is fetched and loaded, and marked, so that a later fresh draw from
# half B can flag a distribution whose code this corpus already ran).

sub read_manifest {
    my ($path) = @_;
    open my $fh, '<:raw', $path or return (undef, undef, "cannot read the manifest $path: $!");
    my (%rows, %head);
    while (defined(my $l = <$fh>)) {
        chomp $l;
        if ($l =~ /^#\s*dist:\s*(\S+)\t(\S+)\t([0-9a-f]{64})\t([0-9a-f]{64})\s*$/) {
            return (undef, undef, "$path line $.: the distribution $1 is listed twice") if $head{dist}{$1};
            $head{dist}{$1} = { path => $2, tarball => $3, tree => $4 };
            next;
        }
        return (undef, undef, "$path line $.: a `# dist:` line needs Name, path, tarball sha256 and tree digest, TAB-separated")
            if $l =~ /^#\s*dist:/;
        # (s551f, the fifth corpus) a dependency distribution and a candidate's closure
        if ($l =~ /^#\s*dep:\s*(\S+)\t(\S+)\t([0-9a-f]{64})\t([0-9a-f]{64})(\tseen-as-dep)?\s*$/) {
            return (undef, undef, "$path line $.: the dependency $1 is listed twice") if $head{dep}{$1};
            $head{dep}{$1} = { path => $2, tarball => $3, tree => $4, seen_as_dep => $5 ? 1 : 0 };
            next;
        }
        return (undef, undef, "$path line $.: a `# dep:` line needs its directory, path, tarball sha256 and tree digest,"
                              . " TAB-separated (then `seen-as-dep` for a distribution of the reserved half)")
            if $l =~ /^#\s*dep:/;
        if ($l =~ /^#\s*closure:\s*(\S+)\t(\S+)\t([^\t]*?)(?:\txs-unbuilt: ([^\t]*?))?\s*$/) {
            return (undef, undef, "$path line $.: the closure of $1 is listed twice") if $head{closure}{$1};
            $head{closure}{$1} = { stratum => $2, deps => [split ' ', $3], xs_unbuilt => [split ' ', $4 // ''] };
            next;
        }
        return (undef, undef, "$path line $.: a `# closure:` line needs Name, stratum and its dependencies (space-separated), TAB-separated")
            if $l =~ /^#\s*closure:/;
        if ($l =~ /^#\s*(source|commit|perl|programs|kind|sample|frame|frame-updated|distributions|dependencies|seen-as-dep):\s*(.*?)\s*$/) { $head{$1} = $2; next }
        next if $l =~ /^\s*#/ || $l !~ /\S/;
        my @f = split /\t/, $l, -1;
        my $vector = @f == 5 && $f[4] =~ /^V([1-9]\d*)\z/ ? $1 : undef;
        pop @f if defined $vector;
        return (undef, undef, "$path line $.: expected 4 tab-separated fields, got " . scalar(@f))
            if @f != 4 || $f[1] !~ /^[0-9a-f]{64}$/ || $f[2] !~ /^[0-9a-f]{64}$/ || $f[3] !~ /^\d+$/;
        return (undef, undef, "$path line $.: $f[0] is listed twice") if $rows{ $f[0] };
        $rows{ $f[0] } = { pl => $f[1], expect => $f[2], rc => $f[3], (defined $vector ? (vector => $vector) : ()) };
    }
    close $fh;
    return (\%rows, \%head, undef);
}

1;
