# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::InterpScan;

# InterpScan — THE variable-reference event scanner for interpolating text
# (task #237, shape ruled `docs/fable-answers-s378.md` §3 = (b′); design
# `docs/var-handling-review-s379.md` §4).  One scanner answers "where does
# this text mention a variable, and how far does the reference extend?" for
# every consumer: the dq-string/heredoc parser (StringInterpolation.pm), the
# regex-pattern interpolator (ExprToCL::_gen_interp_regex_pattern — whose
# private walk this scanner exists to DELETE), and the rename/requalify
# machinery (through TokenUtils::interp_uses, which the binder reads
# too, s557m; VarAnnotator's quote scans).  Per the s379 standing rule (§8): new
# interpolation behavior is implemented HERE or not at all.
#
# The grammar is perl's own tokenizer (toke.c, read from the 5.40.3 source):
# scan_const's reference-start rules, scan_ident's name forms, and — the
# #237 heart — S_intuit_more + Perl_regcurly deciding whether a bracket
# group after a variable in a PATTERN is a subscript or regex syntax.
# `intuit_more`/`regcurly` below are line-faithful ports and share their
# names with toke.c/regcomp.c for greppability.  Where StringInterpolation.pm
# is narrower than perl, the scanner follows PERL; the divergence table in
# `docs/interp-scan.md` names every such spot for the consumer-wiring
# sessions (probe-and-guard per entry).  Verified against live perl by the
# probe table in Pl/t/interp-scan-01.t.
#
# ── The event ──────────────────────────────────────────────────────────────
# scan()/scan_one() return hashrefs:
#   sigil     '$' | '@' | '$#'
#   form      'plain'  $x, @x, $Foo::bar, $::x        (name = identifier)
#             'braced' ${x}, @{x}, $#{x}, ${ x }      (identifier in braces)
#             'magic'  $1, $!, $^W, ${^NAME}, @{^NAME}, $$, @-, $#-
#                                                    (non-identifier name)
#             'deref'  $$x, @$x, $#$x, $$$x, $${x}    (name = the ref SCALAR,
#                      the innermost; `casts` = how many times it is
#                      dereferenced, 1 for $$x)
#             'expr'   ${ EXPR }, @{ EXPR }, $#{EXPR} (no name; see expr_span)
#             A braced NAME of any kind ('braced' and the braced 'magic'
#             spellings) CLOSES the reference; a braced EXPRESSION does not
#             — it takes a chain like `$name[` does.  Both probed; see
#             _scan_braced_dollar.
#   name      the bare name ('x', 'Foo::bar', '::x', '1', '!', '^W', '$');
#             undef for form 'expr'
#   canon     the container the reference READS, in source spelling:
#             '$x' | '@x' | '%x' ($x[i]→@x, $x{k}→%x, $#x→@x, @x{..}→%x,
#             $x->[i]→$x, $$r→$r); undef for magic/expr and all-digit names.
#             This is the join key for the rename machinery.
#   span      [start, end)  the whole reference: sigil through last chain
#             group / postderef.  end is where scanning resumes.
#   name_span [start, end)  the bare name only — the splice target for a
#             rename; undef for form 'expr'
#   expr_span [start, end)  form 'expr'/braced-$#: the text inside the braces
#   slice     1 when an '@'-sigil reference took a subscript group
#   chain     [ { open=>'['|'{', arrow=>0|1, span=>[s,e), guts_span=>[s,e) },
#               ... ]  subscript groups, in order (slices: at most one)
#   postderef undef | { what=>'$*'|'$#*'|'@*'|'@['|'@{', span=>[s,e),
#                       guts_span=>[s,e)|undef }
#   gap       only when white space stands between the `$` and the rest
#             (`$ {x}`, `$ x`): its [start, end).  Every other field reads as
#             if it were not there; ref_text() is the reference without it.
#
# ── Options (both entry points) ────────────────────────────────────────────
#   in_regex     => 0|1   pattern context: perl's start rules ($ before
#                         `()| \r\n\t`/end is an anchor; @ only before
#                         \w : { $; @+/@- never interpolate) and the
#                         intuit_more classifier on the FIRST bracket group
#   x            => 0|1   the pattern's EXTENDED flag (the op's trailing /x or
#                         /xx; never an inline (?x)): a `#` outside a character
#                         class starts a comment to the end of the line, which
#                         holds no reference (task #3856; `(?#...)` is a comment
#                         in every pattern).  Read by scan()/comment_spans() only:
#                         scan_one() is asked at a sigil its caller already chose.
#   postderef_qq => 0|1   accept ->$* ->$#* ->@* ->@[..] ->@{..}
#   known_name   => sub($name)->bool   the weigher's gv_fetchpvn_flags hook:
#                         "is NAME a package glob already known?"  Default:
#                         always false (the more subscript-leaning answer is
#                         -100 vs -10, so false only ever leans toward
#                         charclass, matching perl on an empty stash).
#
# Deliberate v1 non-goals (regex mode), each recorded in docs/interp-scan.md:
# (?{..}) code blocks and the removed-in-5.38 $pkg'var spelling are scanned as
# ordinary text.  Pattern COMMENTS are NOT a non-goal any more (task #3856, the
# s529 ruling): `(?#...)` and /x `#`-comments are skipped, with toke.c's
# charclass state tracked for that purpose only (see _walk).

use v5.20;
use strict;
use warnings;
use Exporter 'import';
our @EXPORT_OK = qw(scan scan_one comment_spans code_spans intuit_more regcurly
                    ref_text ungap);

# perl 5.40.3's always-on keyword set (keywords.h minus the 19
# feature-gated entries keywords.c guards with FEATURE_*_IS_ENABLED —
# say/fc/isa/try/... — which Perl_keyword(name, len, FALSE) reports as
# non-keywords when the feature is off, the state intuit_more runs in for
# plain code).  Consulted only by the weigher's "two alphas spell a
# keyword" rule.
my %KEYWORDS = map { $_ => 1 } qw(
  AUTOLOAD BEGIN CHECK DESTROY END INIT UNITCHECK __DATA__ __END__ __FILE__
  __LINE__ __PACKAGE__ abs accept alarm and atan2 bind binmode bless caller
  chdir chmod chomp chop chown chr chroot close closedir cmp connect
  continue cos crypt dbmclose dbmopen defined delete die do dump each else
  elsif endgrent endhostent endnetent endprotoent endpwent endservent eof
  eq eval exec exists exit exp fcntl fileno flock for foreach fork format
  formline ge getc getgrent getgrgid getgrnam gethostbyaddr gethostbyname
  gethostent getlogin getnetbyaddr getnetbyname getnetent getpeername
  getpgrp getppid getpriority getprotobyname getprotobynumber getprotoent
  getpwent getpwnam getpwuid getservbyname getservbyport getservent
  getsockname getsockopt glob gmtime goto grep gt hex if index int ioctl
  join keys kill last lc lcfirst le length link listen local localtime lock
  log lstat lt m map mkdir msgctl msgget msgrcv msgsnd my ne next no not
  oct open opendir or ord our pack package pipe pop pos print printf
  prototype push q qq qr quotemeta qw qx rand read readdir readline
  readlink readpipe recv redo ref rename require reset return reverse
  rewinddir rindex rmdir s scalar seek seekdir select semctl semget semop
  send setgrent sethostent setnetent setpgrp setpriority setprotoent
  setpwent setservent setsockopt shift shmctl shmget shmread shmwrite
  shutdown sin sleep socket socketpair sort splice split sprintf sqrt srand
  stat study sub substr symlink syscall sysopen sysread sysseek system
  syswrite tell telldir tie tied time times tr truncate uc ucfirst umask
  undef unless unlink unpack unshift untie until use utime values vec wait
  waitpid wantarray warn while write x xor y
);

# ── THE PUNCTUATION VARIABLES ────────────────────────────────────────────────
# Which single character behind a sigil is a NAME, per kind of text (#2741 #5232
# #7650 #8400): the one list, read from toke.c 5.40.3 and probed for every
# character (docs/interp-scan.md "The punctuation variables").  S_scan_ident
# takes any graphic ASCII character but `{'; S_scan_const says before which ones
# the text is interrupted at all: a pattern's `$' before `(', `)' or `|' is the
# anchor, and a `@' interpolates only before the few below.  (`$*' and `$#' are
# fatal in perl; `"$*[1]"' and `"$#[1]"', elements of `@*' and `@#', are not.)
# `$#X' is the last index of `@X' for the names of the third row.
my $GRAPH = join '', grep { !/[\w\{]/ } map { chr } 0x21 .. 0x7E;
my %PUNCT_NAME = (
  '$'  => { text => $GRAPH,   pattern => $GRAPH =~ tr/()|//dr },
  '@'  => { text => q{:$'+-}, pattern => q{:$'} },
  '$#' => { text => '$:+-@',  pattern => '$:+-@' },
);
# The character behind `$^' that makes it a control variable (`$^W', `$^]'):
# toke.c isCONTROLVAR.  Before anything else `$^' is a name of its own.
my $CARET = qr/[A-Z\[\\\]^_?]/;

sub _punct_name {
  my ($sigil, $c, $opt) = @_;
  return $c ne '' && index($PUNCT_NAME{$sigil}{ $opt->{in_regex} ? 'pattern' : 'text' }, $c) >= 0;
}

# Does a name of the main package start at $at (`::x', or its old spelling `'x')?
sub _main_name { return substr($_[0], $_[1], 3) =~ /\A(?:::|'[^\W\d])/ ? 1 : 0 }

# The event of the punctuation variable whose name stands at $at, LEN long.  A
# subscript behind it binds as behind any name (`$,[1]' is an element of `@,').
sub _punct_event {
  my ($text, $pos, $at, $len, $sigil, $opt) = @_;
  my $ev = _ev(sigil => $sigil, form => 'magic', name => substr($text, $at, $len),
               canon => undef, name_span => [$at, $at + $len], span => [$pos, $at + $len]);
  _scan_chain($text, $ev, $opt, $sigil eq '@' ? 1 : undef) if $sigil ne '$#';
  return $ev;
}

# ── THE IDENTIFIER-CHARACTER PREDICATE (task #5470) ──────────────────────────
# Which characters continue a NAME depends on the unit's SOURCE regime, as in
# perl's toke.c (parse_ident): without `use utf8` the source is octets and an
# identifier is ASCII `\w` -- a byte >= 0x80 ENDS it, so `"$x²"` in a UTF-8
# file is `$x` followed by the two bytes C2 B2; under `use utf8` an identifier
# character is isIDCONT_utf8: XID_Continue within `\w` (probed 5.40.3: U+00B7
# and U+1369 are XIDC but not `\w`, U+200D and U+2E2F are `\w` but not XIDC --
# each ENDS the name).  This module runs under `use v5.20`, whose
# `unicode_strings` gave a plain `\w` Unicode rules on the octets too (byte
# C2 read as the letter Â: `$xÂ`).  Every name scan below asks `_idc` -- one
# predicate, the regime as its argument; on ASCII text both answers are `\w`.
# The regime is the compiling unit's: Pl::Parser2::parse sets it (`local`)
# from the same `use utf8` statement test that decides the source decode.
our $UTF8_SOURCE;   # (no initialiser: a lazy load must not reset a `local` already in force)
my $IDC_ASCII = qr/[A-Za-z0-9_]/;
my $IDC_UTF8  = qr/(?=\w)\p{XIDC}/;
sub _idc { return $UTF8_SOURCE ? $IDC_UTF8 : $IDC_ASCII }
# The same predicate for a consumer that runs its OWN narrower name scan over
# interpolating text (VarAnnotator's quote-leaf USE scan): one character
# class, asked here, so the two scans cannot disagree about where a name ends.
sub ident_char_rx { return _idc() }

# White space behind a `$` (#7402; the rule is at _scan_after_gap): toke.c's
# skipspace, which takes a `#` comment to the end of its line with it.
my $SPACE     = qr/[ \t\n\r\f\x0B]/;
my $GAP       = qr/$SPACE(?:$SPACE|#[^\n]*(?:\n|\z))*+/;

# ── Whole-text driver ──────────────────────────────────────────────────────
# Walk $text emitting an event per variable reference.  Escape skipping
# mirrors the tokenizer: a backslash hides the next char from reference
# detection; in dq text \cX also hides the X (toke's string-mode \c eats
# its char), while in a PATTERN \c passes through and the char after it can
# still start an interpolation (scan_const's inpat branch — probed:
# qr/\c$x/ interpolates $x).
sub scan {
  my ($text, %opt) = @_;
  return (_walk($text, %opt))[0];
}

# The CODE an event carries -- the text perl compiles as an EXPRESSION, not
# interpolates: a braced expression's inside (`@{[ … ]}`, `${\ …}`), each
# subscript's guts (`$x[$i+1]`), a postfix deref's guts -- as [start, end)
# spans of the scanned text, in order.  The one reading of "which text of an
# interpolation is code", for the binder's refs and the rename fixer's
# whole-hash arm (#4822: `%h` names the hash there, while "100%h" is text).
sub code_spans {
  my ($ev) = @_;
  my @code;
  push @code, $ev->{expr_span} if $ev->{expr_span};
  push @code, $_->{guts_span} for grep { $_->{guts_span} } @{ $ev->{chain} || [] };
  push @code, $ev->{postderef}{guts_span} if $ev->{postderef} && $ev->{postderef}{guts_span};
  return @code;
}

# The PATTERN COMMENTS of $text, as [start, end) spans: the regions perl's
# lexer copies through UNINTERPOLATED (task #3856).  Exported for a consumer
# that runs its own narrower name scan over a pattern (VarAnnotator's
# quote-leaf USE scan): it skips these spans, so it and scan() cannot disagree
# about what a comment is -- both read it off the one walk below.
sub comment_spans {
  my ($text, %opt) = @_;
  return (_walk($text, %opt))[1];
}

# THE walk: events, plus the comment spans it skipped.  toke.c S_scan_const,
# in a pattern (in_regex), keeps `in_charclass` -- an unescaped `[` enters a
# character class, an unescaped `]` leaves it -- and, NOT in a class, copies
# through uninterpolated
#   * `(?#` ... up to (not including) the next `)`, in any pattern;
#   * `#` ... up to (not including) the end of the line, when the pattern has
#     the EXTENDED flag (opt x => 1: the op's trailing /x or /xx -- an inline
#     `(?x)` is the regex compiler's, which runs after interpolation, so it
#     does not count).
# No event is emitted inside such a region: `/ q # ${ ... } /x` is a literal
# comment, not a reference (perl), and `# @{[ f() ]}` never calls f.
# in_charclass is a local of scan_const, which RETURNS at each interpolated
# variable and is re-entered after it, so the state starts over after every
# event: `/^[$x#]$y/x` reads `#]$y` as a comment (probed perl 5.40.3:
# "ab" =~ /^[$x#]$y/x with $x="a", $y="b" does not match).  toke.c's own
# logic, no `[]...]` refinement.
sub _walk {
  my ($text, %opt) = @_;
  my (@events, @skips);
  my ($i, $n) = (0, length $text);
  my $rx = $opt{in_regex};
  my $in_class = 0;
  while ($i < $n) {
    my $c = substr($text, $i, 1);
    if ($c eq '\\') {
      $i += escape_skip($text, $i, %opt);
      next;
    }
    if ($rx && $in_class) {
      $in_class = 0 if $c eq ']';
    } elsif ($rx) {
      if ($c eq '[') { $in_class = 1; $i++; next }
      my $end = _comment_end($text, $i, $opt{x});
      if (defined $end) { push @skips, [$i, $end]; $i = $end; next }
    }
    if ($c eq '$' || $c eq '@') {
      my $ev = scan_one($text, $i, %opt);
      if ($ev) {
        push @events, $ev;
        $i = $ev->{span}[1];
        $in_class = 0;
        next;
      }
    }
    $i++;
  }
  return (\@events, \@skips);
}

# The end of a pattern comment starting at $pos, or undef when none starts
# there (see _walk; the caller has already established "not in a class").
sub _comment_end {
  my ($text, $pos, $x) = @_;
  my $c = substr($text, $pos, 1);
  if ($c eq '(' && substr($text, $pos, 3) eq '(?#') {
    my $e = index($text, ')', $pos + 3);
    return $e < 0 ? length $text : $e;
  }
  if ($c eq '#' && $x) {
    my $e = index($text, "\n", $pos + 1);
    return $e < 0 ? length $text : $e;
  }
  return undef;
}

# THE escape rule, as one step: given that $text[$pos] is a backslash, how
# many characters does it hide from reference detection?  A backslash hides
# the next character; in dq text `\cX` also hides the X (toke's string-mode
# `\c` eats its char), while in a PATTERN `\c` passes through and the char
# after it can still start an interpolation.  Exported because a consumer
# that runs its OWN narrower name scan (VarAnnotator's quote-leaf USE scan)
# must decide "is this sigil escaped?" the same way this scanner does —
# one definition, per the §8 standing rule.
sub escape_skip {
  my ($text, $pos, %opt) = @_;
  return (!$opt{in_regex} && substr($text, $pos + 1, 1) eq 'c') ? 3 : 2;
}

# THE TEXT of a delimited literal as perl READS it (toke.c scan_str; #8810,
# #2704): the backslash before the literal's own delimiter goes while the
# literal is read -- before interpolation, before any escape, before the
# regex compiler -- so `m|\||' is an alternation and `s/x/$y\/2/e' divides.
# Every other backslash pair stays as written (`\\' included: `/a\\\/b/' is
# a\\/b).  Of a BRACKETED literal both brackets lose it, except in a PATTERN
# (keep_brackets => 1: `qr{a\}b}' is a\}b), where the regex compiler reads it.
# Not a here-doc's: it has no delimiter.
sub undelimit { return (undelimit_places(@_))[0] }

# The same reading, and where it dropped a backslash: (the text read, [the
# positions in it before which one source character is gone]).  A consumer that
# WRITES in the source (TokenUtils::interp_uses) turns a position of the text
# read into one of the text written.
sub undelimit_places {
  my ($text, $open, $close, %opt) = @_;
  return ($text, []) if index($text, '\\') < 0 || $open eq '\\';
  return ($text, []) if $opt{keep_brackets} && $open ne $close;
  my @cut;
  $text =~ s/\\(.)/$1 eq $open || $1 eq $close ? do { push @cut, $-[0] - @cut; $1 } : "\\$1"/gse;
  return ($text, \@cut);
}

# THE VALUE of a single-quoted body (`'…'', `q{…}', a word of `qw', `qx'…'',
# an s''' replacement): the text as read, then a backslash pair is one
# backslash and every other backslash stays (toke.c tokeq; #8620).  A NESTED
# unescaped bracket pair is text as it stands.  Not a here-doc's (`<<'E'' has
# no escapes) and not a pattern's.
sub single_quoted_value {
  my $body = undelimit(@_[0 .. 2]);
  $body =~ s/\\\\/\\/g;
  return $body;
}

# The inverse: TEXT as a '…' source that single_quoted_value reads back.
sub single_quoted_source {
  my ($text) = @_;
  $text =~ s/([\\'])/\\$1/g;
  return "'$text'";
}

# ── Single-reference entry (for callers that run their own outer loop,
#    e.g. StringInterpolation's literal/case-mod walk) ─────────────────────
# $pos must be at the sigil.  Returns the event, or undef when the text at
# $pos is not a variable reference (caller treats the sigil as literal).
sub scan_one {
  my ($text, $pos, %opt) = @_;
  my $n = length $text;
  my $sigil = substr($text, $pos, 1);
  return undef unless $sigil eq '$' || $sigil eq '@';
  my $next = $pos + 1 < $n ? substr($text, $pos + 1, 1) : '';
  return undef if $next eq '';
  if ($opt{in_regex}) {
    if ($sigil eq '$') {
      # "$ might be tail anchor": before ( ) | whitespace or at pattern end
      return undef if index("()| \r\n\t", $next) >= 0;
    } else {
      my $idc = _idc();
      return undef if $next !~ /\A(?:$idc|\{)/ && !_punct_name('@', $next, \%opt);
    }
  }
  return _scan_snail($text, $pos, \%opt) if $sigil eq '@';
  return _scan_after_gap($text, $pos, \%opt) if $next =~ /\A$SPACE/;
  return _scan_dollar($text, $pos, \%opt);
}

# WHITE SPACE AFTER THE `$` (#7402).  toke.c S_scan_ident starts with
# `if (isSPACE(*s)) s = skipspace(s)`, so in dq text `$ {x}`, `$ x`, `$ $r` and
# `$ x[0]` are the references `${x}`, `$x`, `$$r` and `$x[0]`; skipspace takes a
# `#` comment to the end of its line with it.  Not after `@` (scan_const wants a
# name right behind it), not between the two sigils of `$$` / `$#` (they are
# read before the skip), and hardly ever in a pattern, where `$` before a blank
# is the anchor (the start rules above).
# The reference at $pos read as if the gap were not there, its positions then
# put back: every coordinate behind the `$` moves by the gap's length.
sub _scan_after_gap {
  my ($text, $pos, $opt) = @_;
  my $at = $pos + 1;
  return undef if substr($text, $at) !~ /\A($GAP)./s;   # nothing behind it: perl's syntax error
  my $len  = length $1;
  my $flat = $text;
  substr($flat, $at, $len) = '';
  my $ev = _scan_dollar($flat, $pos, $opt) or return undef;
  my $moved = sub { $_[0] && [map { $_ >= $at ? $_ + $len : $_ } @{ $_[0] }] };
  $ev->{$_} = $moved->($ev->{$_}) for qw(span name_span expr_span);
  for my $g (@{ $ev->{chain} }, $ev->{postderef} || ()) {
    $g->{$_} = $moved->($g->{$_}) for qw(span guts_span);
  }
  $ev->{gap} = [$at, $at + $len];
  return $ev;
}

# The source text of an event's reference, without its gap -- what a consumer
# compiles as code or asks "is it braced?".
sub ref_text {
  my ($text, $ev) = @_;
  my ($s, $e) = @{ $ev->{span} };
  my $src = substr($text, $s, $e - $s);
  substr($src, $ev->{gap}[0] - $s, $ev->{gap}[1] - $ev->{gap}[0]) = '' if $ev->{gap};
  return $src;
}

# Where that text stands: its first character, or the gap's end, for the line
# of the code behind the gap.
sub ref_at {
  my ($ev) = @_;
  return $ev->{gap} ? $ev->{gap}[1] - 1 : $ev->{span}[0];
}

# Where the code of a cast block (`@{ EXPR }', `${ EXPR }') has its first TERM:
# the line perl gives the block's statement.  undef for any other reference --
# a subscript is no block and runs at the statement's line -- for a block that
# is one plain variable (the dereference comes after it), and for one without a
# term.
sub block_term_at {
  my ($text, $ev) = @_;
  return undef if $ev->{form} ne 'expr';
  my ($s, $e) = @{ $ev->{expr_span} };
  my $guts = substr($text, $s, $e - $s);
  return undef if $guts =~ /\A\s*\$\w+\s*\z/;
  return $guts =~ /\A(?:[^\w\$\@%&"'`<#]|#[^\n]*\n)*+(?=[^#])/ ? $s + $+[0] : undef;
}

# $text with every gap that may stand before a name taken out: for a consumer
# that only COLLECTS names from a text, deliberately wide (a veto), with a
# regular expression of its own.  Not for a position, and not for a pattern's
# reading: there `$ x` is an anchor and a blank.
sub ungap {
  my ($text) = @_;
  $text =~ s/\$\K$GAP(?=[\w\$\{:])//g if $text =~ /\$$SPACE/;
  return $text;
}

# Identifier at $pos: \w+ with :: continuations (a qualified name is ONE
# name — the s378 lesson).  Digit-led names are digits-only: perl reads
# "$12abc" as ${12} . "abc" (StringInterpolation's \w+ grab is wider —
# divergence table).  A dangling "::" (not followed by \w) is swallowed
# into the SPAN but not the name: probed, "a$Foo::.b" prints "a.b" — perl
# consumes the colons as part of the reference.  Returns
# (name, name_end, span_end) or the empty list.
sub _scan_name {
  my ($text, $pos) = @_;
  my $rest = substr($text, $pos);
  my $idc = _idc();
  my $name;
  if    ($rest =~ /^([0-9]+)/)                       { $name = $1 }
  elsif ($rest =~ /^((?:$idc)+(?:::(?:$idc)+)*)/)  { $name = $1 }
  else                                               { return () }
  my $name_end = $pos + length $name;
  my $span_end = $name_end;
  $span_end += 2 if substr($text, $name_end, 2) eq '::';
  return ($name, $name_end, $span_end);
}

# All-digit names are magic ($1, $0, ${12}) — form 'magic', canon undef,
# never rename targets.
sub _digits { return $_[0] =~ /^[0-9]+$/ }

# The body of a `${…}` / `@{…}` that names a MAGIC variable rather than an
# identifier or an expression: a caret name (`^CAPTURE`, `^TAINT`) or a
# single punctuation character (`@{+}` is `@+`, `@{-}` is `@-` — the
# spelling re/pat_rt_report.t uses, #314).  `+` alone is not an expression,
# so the reading is unambiguous.  Returns the bare name or ().
# The punctuation rule is Pl::PExpr::braced_punct_magic_name's, which the
# TOKEN-level pre-pass `_fold_braced_punct_magic` applies to the same
# spelling in code — one rule, asked at both levels.
sub _braced_magic_name {
  my ($guts) = @_;
  return $1 if $guts =~ /^(\^\w+)$/;
  return $1 if $guts =~ /^\s*([^\w\s])\s*$/;
  return ();
}

# Parse "{ blank* ident blank* }" with the brace at $pos.  Returns
# (name, name_span, after) for an identifier body, (undef, undef, after)
# for an expression body, or () when the brace is unbalanced.  What an
# identifier vs an expression MEANS is the caller's per-sigil decision.
sub _braced_ident {
  my ($text, $pos) = @_;
  my $after = _match_bracket($text, $pos);
  return () unless $after;
  my $guts_start = $pos + 1;
  my $guts = substr($text, $guts_start, $after - 1 - $guts_start);
  my $idc = _idc();
  # (Without `use utf8` a lone Latin-1 GRAPHIC byte in braces is a one-
  # character name, toke.c's VALID_LEN_ONE_IDENT: `"${\xE9}"` reads the
  # variable named "\xE9"; two such bytes, `"${\xC3\xA9}"`, are perl's syntax
  # error.)
  if ($guts =~ /^(\s*)((?:$idc)+(?:::(?:$idc)+)*)(\s*)$/
      || (!$UTF8_SOURCE && $guts =~ /^(\s*)([\x{A1}-\x{AC}\x{AE}-\x{FF}])(\s*)$/)) {
    my ($lead, $name) = ($1, $2);
    my $ns = $guts_start + length $lead;
    return ($name, [$ns, $ns + length $name], $after);
  }
  return (undef, undef, $after);
}

sub _ev {
  my (%f) = @_;
  return { sigil => $f{sigil}, form => $f{form}, name => $f{name},
           canon => $f{canon}, span => $f{span}, name_span => $f{name_span},
           expr_span => $f{expr_span}, slice => 0, chain => [],
           postderef => undef };
}

# The close of the bracket at $pos, in the CODE of an interpolation: the index
# one past it, or 0 when it has none.  Counting the pair answers for code that
# holds no literal; a bracket inside a quote, a pattern or a comment is no
# bracket (#9084), so code that may hold one is read by PPI's tokenizer.  Where
# PPI finds no close the count stands.
my $LITERAL = qr{['"`/]|(?<!\$)\#|<<[~\w]|(?<![\$\@%&\w:>])(?:q[qrwx]?|[msy]|tr)(?![\w:])\s*+(?!=>|[\s,;)\]\}=]|\z)};
sub _match_bracket {
  my ($text, $pos) = @_;
  my $open  = substr($text, $pos, 1);
  my $close = $open eq '[' ? ']' : $open eq '{' ? '}' : return 0;
  my $n = length $text;
  my ($depth, $i) = (1, $pos + 1);
  while ($i < $n && $depth > 0) {
    my $ch = substr($text, $i, 1);
    $depth++ if $ch eq $open;
    $depth-- if $ch eq $close;
    $i++;
  }
  my $end  = $depth == 0 ? $i : 0;
  my $code = substr($text, $pos, $i - $pos);
  return $end if $code !~ $LITERAL
              || $code =~ /\A\{\s*[^\w\s]\s*\}\z/ && _before($text, $pos) =~ /(?<!->)[\$\@#]\z/;   # `${'}' is a name
  $code =~ s/'[^'\\\[\]{}]*'|"[^"\\\[\]{}]*"/0/g;                             # a quote without a bracket
  return $end if $code !~ $LITERAL;
  return _lexed_close($text, $pos, $close, 2 * ($i - $pos) + 200) // $end;
}

# The (at most) three characters before $pos.
sub _before { return $_[1] > 3 ? substr($_[0], $_[1] - 3, 3) : substr($_[0], 0, $_[1]) }

# The same by PPI's tokenizer; undef when it finds no close.  It is given a piece
# of the text, and twice as much until it finds one (the tokenizer cuts all it
# gets into lines: a text of N blocks would cost N x N).  What stands before the
# bracket goes with it: PPI reads `/' and a word by what is on their left.
sub _lexed_close {
  my ($text, $pos, $close, $size) = @_;
  local $_;                                 # (PPI::Tokenizer writes it)
  $size = length($text) - $pos if $size > length($text) - $pos;
  require Pl::VendorPPI;
  require PPI::Document;                     # (lazy: most units never come here)
  my ($lead) = _before($text, $pos) =~ /(\$#|[\$\@])\z/ ? $1 : '$x';
  my $src = $lead . substr($text, $pos, $size);
  my $lex = eval { PPI::Tokenizer->new(\$src, keep_line_endings => 1) } or return undef;
  my ($at, $depth, $bodies) = (0, 0, 0);
  while (my $t = eval { $lex->get_token }) {
    my $c = $t->content;
    $at += length $c;
    if ($t->isa('PPI::Token::HereDoc')) { $bodies += 1 + $t->heredoc }
    elsif ($bodies && $c =~ /\n/) {          # the lines of the bodies owed stand behind this newline
      my $rest = substr($src, $at - length($c) + $+[0]);
      $at += length $1 if $rest =~ /\A((?:[^\n]*\n){$bodies})/;
      $bodies = 0;
    }
    next if !$t->isa('PPI::Token::Structure');
    $depth++ if $c =~ /\A[\[{(]\z/;
    next if $c !~ /\A[\]})]\z/ || --$depth;
    return $pos + $at - length $lead if $c eq $close && substr($src, $at - 1, 1) eq $close;
    last;
  }
  return $size < length($text) - $pos ? _lexed_close($text, $pos, $close, 2 * $size) : undef;
}

# ONE "read the NAME after a sigil and build its event" (#387 family 38 — the
# scanner's own four copies, a deref one and a plain one per sigil).  START is
# where the name begins, POS where the event's span does.  DEREF ($$name,
# @$name) names the SCALAR that holds the reference, so its canon carries a
# '$' whatever the outer sigil is; otherwise an all-digit name ($1, @1) is
# magic and has no canon.  Binding a subscript chain or a postderef to the
# event afterwards is the caller's business — the two sigils differ there.
sub _name_event {
  my ($text, $pos, $start, $sigil, $deref) = @_;
  # `$::x`, `@::x`, `$$::x`: the main-package spelling; the source spelling is
  # the name, and a bare `::` names nothing.  `$'x` is its old spelling.
  my $lead = substr($text, $start, 3) =~ /\A(::|'(?=[^\W\d]))/ ? $1 : '';
  my ($name, $name_end, $span_end) = _scan_name($text, $start + length $lead);
  return undef unless defined $name;
  $name = ($lead && '::') . $name;
  return _ev(sigil => $sigil,
             form  => ($deref ? 'deref' : _digits($name) ? 'magic' : 'plain'),
             name  => $name,
             canon => ($deref ? '$' . $name
                              : _digits($name) ? undef : $sigil . $name),
             name_span => [$start, $name_end],
             span      => [$pos, $span_end]);
}

# Is the `$` at $p a CAST -- the dereference of the scalar that starts right
# after it?  toke.c S_scan_ident's one rule: `$` before an identifier start, a
# digit, `$`, `{` or `::` ends the name search there, so in `$$r`, `$$$r`,
# `$${r}`, `@$$r` every such `$` dereferences; before anything else `$$` is the
# process id.  (`$::` with no name after it stays the pid here.)
sub _cast_at {
  my ($text, $p) = @_;
  my $c = substr($text, $p + 1, 1);
  return 1 if $c eq '$' || $c eq '{';
  $c = substr($text, $p + 3, 1) if substr($text, $p + 1, 2) eq '::';
  my $idc = _idc();
  return $c =~ /\A$idc/ ? 1 : 0;
}

# The event of a DEREFERENCE whose outer sigil starts at $pos and whose `$`
# run starts at $p: `$$r`, `$$$r`, `@$$r`, `$#$$r`, `$${r}`, `$${ EXPR }`,
# `$$::r` (#7570: a run of any length; the scanner used to read `$$` of `$$$r`
# as the pid).  The innermost scalar is the event's name; `casts` counts the
# dereferences.  Undef when the `$` at $p is no cast (a bare `$$`: the pid).
sub _deref_event {
  my ($text, $pos, $p, $sigil, $opt, $max) = @_;
  my $casts = 1;
  return undef unless _cast_at($text, $p);
  my $pid;
  while (!$pid && substr($text, $p + 1, 1) eq '$') {
    $p++;
    if (_cast_at($text, $p)) { $casts++ } else { $pid = 1 }
  }
  my $ev;
  if ($pid) {                                # `$$$ ', `@$$|': the deref of `$$' (#7650)
    $ev = _ev(sigil => $sigil, form => 'expr', expr_span => [$p - 1, $p + 1], span => [$pos, $p + 1]);
  } elsif (substr($text, $p + 1, 1) eq '{') {
    $ev = _scan_braced_dollar($text, $p, {}, 1) or return undef;
    # `$${^NAME}`, `$${+}`: a braced magic is read as code
    $ev->{form} = defined $ev->{canon} ? 'deref' : 'expr';
    if ($ev->{form} eq 'expr') {
      $ev->{expr_span} = [$p, $ev->{span}[1]] if !$ev->{expr_span};
      $ev->{name} = $ev->{name_span} = undef;
    }
    $ev->{sigil}   = $sigil;
    $ev->{span}[0] = $pos;
    # a braced NAME closes the reference here too ("$${s}[0]" is $$s . "[0]")
    $max = 0 if $ev->{form} eq 'deref';
  } else {
    $ev = _name_event($text, $pos, $p + 1, $sigil, 1) or return undef;
  }
  $ev->{casts} = $casts;
  return $ev if $sigil eq '$#' || (defined $max && !$max);
  _scan_chain($text, $ev, $opt, $max);      # "$$r[0]" is $r->[0] (probed)
  _scan_postderef($text, $ev, $opt) if $sigil eq '$';
  return $ev;
}

# Do the braces of the `expr' event hold a NAME and its subscript (`"${h{k}}"',
# `"@{a[0,1]}"')?  Such a reference is complete: `"${h{k}}[1]"' is the element
# and the text `[1]' (S_scan_ident; probed, an arrow is text too, #9270).
sub _is_element {
  my ($text, $ev) = @_;
  my ($s, $e) = @{ $ev->{expr_span} };
  return substr($text, $s, $e - $s) =~ /\A\s*(?!sub\b)[^\W\d][\w:]*\s*[\[\{]/ ? 1 : 0;
}

# ── $-sigil forms ──────────────────────────────────────────────────────────
sub _scan_dollar {
  my ($text, $pos, $opt) = @_;
  my $next = substr($text, $pos + 1, 1);

  return _scan_braced_dollar($text, $pos, $opt) if $next eq '{';

  # $$name (scalar deref) / bare $$ (pid)
  if ($next eq '$') {
    my $deref = _deref_event($text, $pos, $pos + 1, '$', $opt);
    return $deref if $deref;
    return _punct_event($text, $pos, $pos + 1, 1, '$', $opt);      # the pid
  }

  # $^W caret magic (braced ${^NAME} is above), or `$^' itself: `$^{k}' is %^'s
  return _punct_event($text, $pos, $pos + 1, substr($text, $pos + 2, 1) =~ /\A$CARET/ ? 2 : 1, '$', $opt)
    if $next eq '^';

  if ($next eq '#') { my $last = _scan_array_index($text, $pos, $opt); return $last if $last }

  return _punct_event($text, $pos, $pos + 1, 1, '$', $opt)
    if _punct_name('$', $next, $opt) && !_main_name($text, $pos + 1);

  # Plain $name — the workhorse — and $::name
  my $ev = _name_event($text, $pos, $pos + 1, '$') or return undef;
  _scan_chain($text, $ev, $opt);
  _scan_postderef($text, $ev, $opt);
  return $ev;
}

# ${ ... } family: braced name, braced number, ${^NAME}, or an expression.
# A braced NAME (or caret name) CLOSES the reference — no subscript, no
# postderef, in either mode: probed, "${x}[0]" prints $x then literal "[0]"
# (under strict, "${m}[0]" dies "Global symbol $m" — the SCALAR, never @m),
# "${x}{k}" prints 'SX{k}', "${^CAPTURE}[1]" prints "[1]", and "${ar}->@*"
# stays literal even with postderef_qq on.
#
# A braced EXPRESSION does NOT close it.  `${ EXPR }` is the deref of a
# value and perl continues into a subscript chain exactly as `$name[` does
# — probed on 5.40.3 (s426, task #420): "${$r}[1]" is 20, "${ $r }[1]" is
# 20 with blanks, "${$aoa}[0][1]" is 2, "${$rr}->[1]" takes the explicit
# arrow, and "${\ $x}[0]" dies "Not an ARRAY reference" (it took the
# group, it did not leave it literal).  The asymmetry with the NAME forms
# above is perl's own, not a simplification.
sub _scan_braced_dollar {
  my ($text, $pos, $opt, $no_chain) = @_;   # no_chain: _deref_event binds it
  my ($name, $name_span, $after) = _braced_ident($text, $pos + 1);
  return undef unless $after;
  my $guts_start = $pos + 2;

  # ${^NAME} caret-string magic and ${+}-style punctuation magic
  if (my ($magic) = _braced_magic_name(
        substr($text, $guts_start, $after - 1 - $guts_start))) {
    return _ev(sigil => '$', form => 'magic', name => $magic, canon => undef,
               name_span => [$guts_start, $after - 1],
               span => [$pos, $after]);
  }
  # ${name} / ${ name } — perl's scan_ident allows blanks around the
  # identifier (StringInterpolation requires the bare spelling — table)
  if (defined $name) {
    return _ev(sigil => '$',
               form => (_digits($name) ? 'magic' : 'braced'),
               name => $name,
               canon => (_digits($name) ? undef : '$' . $name),
               name_span => $name_span,
               span => [$pos, $after]);
  }
  # ${ EXPR } — deref of the block's value; consumers re-parse expr_span
  my $ev = _ev(sigil => '$', form => 'expr', name => undef, canon => undef,
               expr_span => [$guts_start, $after - 1],
               span => [$pos, $after]);
  return $ev if $no_chain || _is_element($text, $ev);
  _scan_chain($text, $ev, $opt);          # "${$r}[1]" is $r->[1] (probed)
  _scan_postderef($text, $ev, $opt);
  return $ev;
}

# $#array / $#{array} / $#{EXPR} / $#$ref / $#- / $#+ — last-index family.
# No chain: the value is a scalar and perl attaches no subscript to it
# (probed: `"$#{$r}[0]"` and `"$#$r[0]"` are perl SYNTAX ERRORS).
sub _scan_array_index {
  my ($text, $pos, $opt) = @_;
  my $c2 = substr($text, $pos + 2, 1);
  if ($c2 eq '{') {
    my ($name, $name_span, $after) = _braced_ident($text, $pos + 2);
    return undef unless $after;
    # $#{+} / $#{-}: the braced PUNCTUATION name, the `${…}` and `@{…}` arms'
    # rule (#3982 -- `"$#{+}"` reached the expression path and the lone `+`
    # dropped the statement).  A CARET name (`$#{^CAPTURE}`) keeps the
    # expression path, whose re-parse already reads it right.
    my ($magic) = _braced_magic_name(
      substr($text, $pos + 3, $after - 1 - ($pos + 3)));
    if (defined $magic && $magic !~ /\A\^/) {
      return _ev(sigil => '$#', form => 'magic', name => $magic, canon => undef,
                 name_span => [$pos + 3, $after - 1],
                 span => [$pos, $after]);
    }
    if (defined $name) {
      return _ev(sigil => '$#', form => 'braced', name => $name,
                 canon => (_digits($name) ? undef : '@' . $name),
                 name_span => $name_span,
                 span => [$pos, $after]);
    }
    return _ev(sigil => '$#', form => 'expr', name => undef, canon => undef,
               expr_span => [$pos + 3, $after - 1],
               span => [$pos, $after]);
  }
  if ($c2 eq '$') { my $deref = _deref_event($text, $pos, $pos + 2, '$#', $opt); return $deref if $deref }
  return _punct_event($text, $pos, $pos + 2, 1, '$#', $opt)
    if _punct_name('$#', $c2, $opt) && !_main_name($text, $pos + 2);
  my ($name, $name_end, $span_end) = _scan_name($text, $pos + 2);
  return undef unless defined $name;
  return _ev(sigil => '$#', form => 'plain', name => $name,
             canon => (_digits($name) ? undef : '@' . $name),
             name_span => [$pos + 2, $name_end],
             span => [$pos, $span_end]);
}

# ── @-sigil forms ──────────────────────────────────────────────────────────
sub _scan_snail {
  my ($text, $pos, $opt) = @_;
  my $next = substr($text, $pos + 1, 1);

  # @{name} / @{^NAME} / @{ EXPR } — a braced NAME closes the reference
  # (probed: "@{x}[0]" prints the whole @x then literal "[0]"), and so does
  # a braced CARET name ("@{^CAPTURE}[0]" prints "a b[0]" — task #422.1);
  # a braced EXPRESSION does not, exactly as on the '$' side above
  # ("@{$r}[1]" is 20, "@{$hr}{'a','b'}" is a hash slice, "@{[1,2]}[0]" is
  # 1 — all probed on 5.40.3, s426/#420).  A digit-led body (`@{12}`) is
  # not an array name; it stays on the expression path.
  if ($next eq '{') {
    my ($name, $name_span, $after) = _braced_ident($text, $pos + 1);
    return undef unless $after;
    my $guts_start = $pos + 2;
    if (my ($magic) = _braced_magic_name(
          substr($text, $guts_start, $after - 1 - $guts_start))) {
      return _ev(sigil => '@', form => 'magic', name => $magic, canon => undef,
                 name_span => [$guts_start, $after - 1],
                 span => [$pos, $after]);
    }
    if (defined $name && $name !~ /^[0-9]/) {
      return _ev(sigil => '@', form => 'braced', name => $name,
                 canon => '@' . $name,
                 name_span => $name_span,
                 span => [$pos, $after]);
    }
    my $ev = _ev(sigil => '@', form => 'expr', name => undef, canon => undef,
                 expr_span => [$guts_start, $after - 1],
                 span => [$pos, $after]);
    _scan_chain($text, $ev, $opt, 1) if !_is_element($text, $ev);       # "@{$r}[1]" slices @$r (probed)
    return $ev;
  }

  # @$name — elements of the array referenced by $name
  # ("@$r[0]" slices @$r, probed)
  if ($next eq '$') { my $deref = _deref_event($text, $pos, $pos + 1, '@', $opt, 1); return $deref if $deref }

  # `@$' before no name, `@:', and in text `@-' / `@+': the arrays of those names
  return _punct_event($text, $pos, $pos + 1, 1, '@', $opt)
    if _punct_name('@', $next, $opt) && !_main_name($text, $pos + 1);

  # @name — whole array, or a slice when a group follows
  my $ev = _name_event($text, $pos, $pos + 1, '@') or return undef;
  _scan_chain($text, $ev, $opt, 1);
  return $ev;
}

# ── Subscript chain ────────────────────────────────────────────────────────
# Bind bracket groups after a reference: explicit "->[" / "->{", or a bare
# bracket (implicit arrow after the first group).  In regex mode intuit_more
# classifies the FIRST group ONLY — once a reference has bound a group the
# tokenizer is in expression mode and every further group binds
# unconditionally (probed: /$m[0][abc]/ dies on the bareword and
# /$h2{k}{2,3}/ dies "Not a HASH reference" — perl never re-classifies a
# continuation, not even a regcurly-valid one).
# '@'-sigil callers pass $max=1: a slice takes one group; a further bracket
# after a slice is a perl COMPILE ERROR ("syntax error near ][", probed), so
# leaving it unconsumed loses no legal program.
sub _scan_chain {
  my ($text, $ev, $opt, $max) = @_;
  my $p = $ev->{span}[1];
  my $groups = 0;
  while (!defined $max || $groups < $max) {
    my ($arrow, $bpos);
    if (substr($text, $p, 2) eq '->'
        && substr($text, $p + 2, 1) =~ /^[\[\{]$/) {
      ($arrow, $bpos) = (1, $p + 2);
    } elsif (substr($text, $p, 1) =~ /^[\[\{]$/) {
      ($arrow, $bpos) = (0, $p);
    } else {
      last;
    }
    last if $groups == 0 && $opt->{in_regex}
      && !intuit_more($text, $p, %$opt);
    my $after = _match_bracket($text, $bpos);
    last unless $after;                     # unbalanced: group not taken
    my $open = substr($text, $bpos, 1);
    push @{ $ev->{chain} }, { open => $open, arrow => $arrow,
                              span => [$p, $after],
                              guts_span => [$bpos + 1, $after - 1] };
    if (++$groups == 1) {
      # The FIRST group names the container: $x[i] reads @x, $x{k} reads
      # %x, @x{..} reads %x — but $x->[i] reads the scalar $x itself, and
      # deref/expr forms already name their true base.
      if (!$arrow && defined $ev->{canon}
          && ($ev->{form} eq 'plain' || $ev->{form} eq 'braced')) {
        if ($ev->{sigil} eq '$') {
          substr($ev->{canon}, 0, 1) = $open eq '[' ? '@' : '%';
        } elsif ($ev->{sigil} eq '@' && $open eq '{') {
          substr($ev->{canon}, 0, 1) = '%';
        }
      }
      $ev->{slice} = 1 if $ev->{sigil} eq '@';
    }
    $ev->{span}[1] = $p = $after;
  }
  return;
}

# ── Postfix dereference (postderef_qq) ─────────────────────────────────────
# ->$* ->$#* ->@* ->@[..] ->@{..} after a reference or its chain.  %-forms
# never interpolate.  Gated on the option in BOTH modes (toke gates the
# string and pattern cases on the same lexical feature).
# KEEP IN STEP with intuit_more's ->-branch (the port's approval list).
sub _scan_postderef {
  my ($text, $ev, $opt) = @_;
  return unless $opt->{postderef_qq};
  my $p = $ev->{span}[1];
  return unless substr($text, $p, 2) eq '->';
  my $c2 = substr($text, $p + 2, 1);
  my $c3 = substr($text, $p + 3, 1);
  my ($what, $end, $guts);
  if ($c2 eq '$') {
    if    ($c3 eq '*')                                { ($what, $end) = ('$*', $p + 4) }
    elsif ($c3 eq '#' && substr($text, $p + 4, 1) eq '*') { ($what, $end) = ('$#*', $p + 5) }
    else { return }
  } elsif ($c2 eq '@') {
    if ($c3 eq '*') { ($what, $end) = ('@*', $p + 4) }
    elsif ($c3 eq '[' || $c3 eq '{') {
      my $after = _match_bracket($text, $p + 3);
      return unless $after;                 # unbalanced: stays literal
      ($what, $end) = ('@' . $c3, $after);
      $guts = [$p + 4, $after - 1];
    }
    else { return }
  } else { return }
  $ev->{postderef} = { what => $what, span => [$p, $end],
                       guts_span => $guts };
  $ev->{span}[1] = $end;
  return;
}

# ── S_intuit_more, ported line-for-line from perl 5.40.3 toke.c ───────────
# "This is the one truly awful dwimmer necessary to conflate C and sed."
# $i is the position AFTER the variable/group; returns 1 = subscript (more
# expression), 0 = the bracket is regex syntax.  Outside patterns brackets
# are always subscripts.  The known_name option stands in for
# gv_fetchpvn_flags (symbol-table lookup of a multi-char name).
sub intuit_more {
  my ($text, $i, %opt) = @_;
  my $n = length $text;
  my $c0 = $i < $n ? substr($text, $i, 1) : '';

  # KEEP IN STEP with _scan_postderef: this port answers "does more bind?",
  # the scanner binds it — the two spellings of ->$* ->$#* ->@* ->@[ ->@{
  # must agree or a form would be approved here and dropped there.
  if ($c0 eq '-' && substr($text, $i + 1, 1) eq '>') {
    my $c2 = substr($text, $i + 2, 1);
    return 1 if $c2 eq '[' || $c2 eq '{';
    if ($opt{postderef_qq}) {
      my $c3 = substr($text, $i + 3, 1);
      return 1 if $c2 eq '$'
        && ($c3 eq '*' || ($c3 eq '#' && substr($text, $i + 4, 1) eq '*'));
      return 1 if $c2 eq '@' && $c3 ne '' && index('*[{', $c3) >= 0;
    }
  }
  return 0 if $c0 ne '{' && $c0 ne '[';
  return 1 if !$opt{in_regex};

  # In a pattern, {n,m} shapes are quantifiers, everything else in braces
  # is a subscript
  if ($c0 eq '{') {
    return regcurly($text, $i) ? 0 : 1;
  }

  # '[': maybe a character class — examine the guts
  my $s = $i + 1;
  my $first = $s < $n ? substr($text, $s, 1) : '';
  return 0 if $first eq ']' || $first eq '^';
  my $send = index($text, ']', $s);
  return 1 if $send < 0;                    # no ']': has to be an expression

  # Entirely one or two digits: call it a subscript
  if ($first =~ /[0-9]/ && $send - $s <= 2
      && ($send - $s == 1 || substr($text, $s + 1, 1) =~ /[0-9]/)) {
    return 1;
  }

  # The weigher ("this is terrifying, and it mostly works" — GH #16478)
  my $weight = $first eq '$' ? -1 : 2;
  my %seen;
  my $un = '';
  my $known = $opt{known_name};
  my $first_time = 1;
  for (my $p = $s; $p < $send; $p++, $first_time = 0) {
    my $prev = $un;
    my $ch = substr($text, $p, 1);
    $un = $ch;
    if ($ch eq '@' || $ch eq '&' || $ch eq '$') {
      # repeats of these strongly indicate a subscript; a known multi-char
      # name after one very strongly so
      $weight -= ($seen{$ch} // 0) * 10;
      my $nx = substr($text, $p + 1, 1);
      my $idc = _idc();
      if ($nx =~ /^$idc/) {
        # deliberate second copy of _scan_name's grammar: this function is
        # a self-contained C port (it approximates toke's scan_ident, not
        # the scanner's name rule) — keep the two spellings in step
        my ($ident) = substr($text, $p + 1) =~ /^((?:$idc)+(?:::(?:$idc)+)*)/;
        if (length($ident) > 1 && $known && $known->($ident)) {
          $weight -= 100;
        } else {
          $weight -= 10;
        }
      } elsif ($ch eq '$' && $nx ne ''
               && index('[#!%*<>()-=', $nx) >= 0) {
        # a punctuation variable; next-next closing makes it likelier
        my $c2 = substr($text, $p + 2, 1);
        if ($c2 ne '' && index('])} =', $c2) >= 0) { $weight -= 10 }
        else                                       { $weight -= 1 }
      }
    } elsif ($ch eq '\\') {
      my $nx = substr($text, $p + 1, 1);
      if ($nx ne '') {
        if    (index('wds]', $nx) >= 0)          { $weight += 100 }
        elsif ($seen{"'"} || $seen{'"'})         { $weight += 1 }
        elsif (index('abcfnrtvx', $nx) >= 0)     { $weight += 40 }
        elsif ($nx =~ /[0-9]/) {
          $weight += 40;
          $p++ while substr($text, $p + 1, 1) =~ /[0-9]/;
        }
      } else { $weight += 100 }               # terminal backslash
    } elsif ($ch eq '-') {
      $weight += 50 if substr($text, $p + 1, 1) eq '\\';
      $weight += 30 if !$first_time && $prev ne ''
        && index('aA01! ', $prev) >= 0;
      my $nx = substr($text, $p + 1, 1);
      $weight += 30 if $nx ne '' && index('zZ79~', $nx) >= 0;
      $weight -= 5 if $first_time && ($nx =~ /[0-9]/ || $nx eq '$');
    } else {
      my $nx = substr($text, $p + 1, 1);
      if (($first_time
           || ($prev !~ /\w/ && $prev ne '$' && $prev ne '@' && $prev ne '&'))
          && $ch =~ /[A-Za-z]/ && $nx =~ /[A-Za-z]/) {
        # a run of alphas spelling a keyword is almost never a charclass.
        # NOTE the faithful quirk: the run advance skips the char after it
        # from individual weighing, exactly as the C loop does.
        my $q = $p;
        $q++ while substr($text, $q, 1) =~ /[A-Za-z]/;
        $weight -= 150 if $KEYWORDS{ substr($text, $p, $q - $p) };
        $p = $q;
      }
      $weight += 5 if !$first_time && $prev ne ''
        && ord($ch) == ord($prev) + 1;      # consecutive chars: classier
      $weight -= ($seen{$ch} // 0);         # repeats: subscriptier
    }
    $seen{$un}++;
  }
  return $weight >= 0 ? 0 : 1;              # >= 0: probably a charclass
}

# ── Perl_regcurly, ported from perl 5.40.3 regcomp.c ──────────────────────
# Is the text at $i (which must be '{') syntactically a {m,n} quantifier?
#   \{ blank* digits? blank* ( , blank* digits? blank* )? \}
# with at least one number present ({2} {2,} {2,3} {,3} { 2, 3 } yes;
# {} {,} {k} {$k} no).  Returns the index one past the '}' (truthy), or 0.
sub regcurly {
  my ($text, $i) = @_;
  my $n = length $text;
  return 0 if $i >= $n || substr($text, $i, 1) ne '{';
  my $s = $i + 1;
  my $sawnum = 0;
  $s++ while $s < $n && substr($text, $s, 1) =~ /[ \t]/;
  if (substr($text, $s, 1) =~ /[0-9]/) {
    $sawnum = 1;
    $s++ while $s < $n && substr($text, $s, 1) =~ /[0-9]/;
  }
  $s++ while $s < $n && substr($text, $s, 1) =~ /[ \t]/;
  if (substr($text, $s, 1) eq ',') {
    $s++;
    $s++ while $s < $n && substr($text, $s, 1) =~ /[ \t]/;
    if (substr($text, $s, 1) =~ /[0-9]/) {
      $sawnum = 1;
      $s++ while $s < $n && substr($text, $s, 1) =~ /[0-9]/;
    }
  }
  $s++ while $s < $n && substr($text, $s, 1) =~ /[ \t]/;
  return 0 if $s >= $n || substr($text, $s, 1) ne '}' || !$sawnum;
  return $s + 1;
}

1;
