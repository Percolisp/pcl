# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLRosetta;
# PCLRosetta -- the HELD-OUT CORPORA's RULES, in one place (task #2104, s543o;
# the second corpus s544c; the third, a second KIND of program, s545d;
# docs/rosetta-plan.md sections 2, 7 and 8).
# tools/rosetta-corpus is the ONE recipe that applies them (`--corpus
# rosetta|pwc|pwcin`, default rosetta); Pl/t/verdict-register-01.t reads the
# class list, the corpora and their manifests from here; tools/t/rosetta-corpus.t
# drives them on synthetic trees.
#
# THREE CORPORA, ONE RECIPE (rule 11): a corpus is a DESCRIPTOR (corpus($name),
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
our @EXPORT_OK = qw(static_refusal static_words input_kind_refusal @INPUT_WORDS
                    task_of program_id class_of read_manifest
                    @CLASSES $UPSTREAM $PINNED $AREA $SPARSE
                    $PERL_TIMEOUT $REBUILD_TIMEOUT $MAX_OUTPUT $ADDRESS_SPACE_KB $FILE_BLOCKS
                    corpus corpora pwc_candidate pwc_program_id order_key in_half plan_chunk);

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
sub input_kind_refusal {
    my ($code) = @_;
    my @w = static_words($code);
    return 'unrefused' if !@w;
    my ($other) = grep { !$INPUT_WORD{$_} } @w;
    return $other;
}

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
    return 'EXHAUSTED'      if $err =~ /Heap exhausted|Control stack exhausted|Binding stack/i;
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
);
sub corpus { my ($name) = @_; return defined $name ? $CORPUS{$name} : undef }
sub corpora { return sort keys %CORPUS }

# ── THE MANIFEST (baselines/rosetta-corpus.tsv, baselines/pwc-corpus.tsv) ───
#   area/name <TAB> sha256 of the .pl <TAB> sha256 of the .expect <TAB> exit status
# read_manifest($path) -> ({ key => { pl, expect, rc } }, \%header, undef)
#                      or (undef, undef, "why")
# The header facts are `# key: value` comment lines (source, commit, perl,
# programs; a walked corpus adds sample; a corpus of a KIND adds kind).
sub read_manifest {
    my ($path) = @_;
    open my $fh, '<:raw', $path or return (undef, undef, "cannot read the manifest $path: $!");
    my (%rows, %head);
    while (defined(my $l = <$fh>)) {
        chomp $l;
        if ($l =~ /^#\s*(source|commit|perl|programs|kind|sample):\s*(.*?)\s*$/) { $head{$1} = $2; next }
        next if $l =~ /^\s*#/ || $l !~ /\S/;
        my @f = split /\t/, $l, -1;
        return (undef, undef, "$path line $.: expected 4 tab-separated fields, got " . scalar(@f))
            if @f != 4 || $f[1] !~ /^[0-9a-f]{64}$/ || $f[2] !~ /^[0-9a-f]{64}$/ || $f[3] !~ /^\d+$/;
        return (undef, undef, "$path line $.: $f[0] is listed twice") if $rows{ $f[0] };
        $rows{ $f[0] } = { pl => $f[1], expect => $f[2], rc => $f[3] };
    }
    close $fh;
    return (\%rows, \%head, undef);
}

1;
