# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).
#
# Unicode::Normalize without XS (s552d, #6647).  Mojo::Util loads it at compile
# time, so no Mojolicious program loaded.  perl 5.40.3's version (1.32) and
# export lists; the normalization itself is SBCL's own over its Unicode data
# (15.0, the version of perl 5.40.3's tables), reached through three runtime
# primitives (docs/ir-spec.md "Unicode normalization"):
#   builtin::unicode_normalize(FORM, STRING)   FORM NFC NFD NFKC NFKD, any other dies
#   builtin::unicode_combining_class(CODEPOINT)
#   builtin::unicode_composite(CP1, CP2)       the primary composite or undef
# Everything else here is perl's own definition in Perl: decompose is each
# character's full decomposition, reorder the canonical ordering, compose the
# canonical composition (perl's XS pv_utf8_compose, its blocking rule).
#
# The check functions answer YES (1) or NO ("") by comparing the string with
# its normalized form.  perl's checkNFC / checkNFKC answer MAYBE (undef) for a
# string holding a character that may compose with the one before it; this
# shim answers the definite YES or NO there (docs/not-supported.md
# ns-unicode-normalize).  The names whose answers need Unicode data SBCL does
# not expose (the composition-exclusion and quick-check properties, perl's
# getComposite) EXIST, so an import list does not die, and die when CALLED,
# naming themselves.

package Unicode::Normalize;
use strict;
use warnings;
use Carp ();
use Exporter ();
our @ISA = ('Exporter');

our $VERSION = '1.32';
our $PACKAGE = __PACKAGE__;

our @EXPORT = qw( NFC NFD NFKC NFKD );
our @EXPORT_OK = qw(
    normalize decompose reorder compose
    checkNFD checkNFKD checkNFC checkNFKC check
    getCanon getCompat getComposite getCombinClass
    isExclusion isSingleton isNonStDecomp isComp2nd isComp_Ex
    isNFD_NO isNFC_NO isNFC_MAYBE isNFKD_NO isNFKC_NO isNFKC_MAYBE
    FCD checkFCD FCC checkFCC composeContiguous splitOnLastStarter
    normalize_partial NFC_partial NFD_partial NFKC_partial NFKD_partial
);
our %EXPORT_TAGS = (
    all       => [ @EXPORT, @EXPORT_OK ],
    normalize => [ @EXPORT, qw/normalize decompose reorder compose/ ],
    check     => [ qw/checkNFD checkNFKD checkNFC checkNFKC check/ ],
    fast      => [ qw/FCD checkFCD FCC checkFCC composeContiguous/ ],
);

# --- the four forms ------------------------------------------------------------
sub NFD ($)  { builtin::unicode_normalize('NFD',  $_[0]) }
sub NFC ($)  { builtin::unicode_normalize('NFC',  $_[0]) }
sub NFKD ($) { builtin::unicode_normalize('NFKD', $_[0]) }
sub NFKC ($) { builtin::unicode_normalize('NFKC', $_[0]) }

our %formNorm = (
    NFC  => \&NFC,  C  => \&NFC,
    NFD  => \&NFD,  D  => \&NFD,
    NFKC => \&NFKC, KC => \&NFKC,
    NFKD => \&NFKD, KD => \&NFKD,
    FCD  => \&FCD,  FCC => \&FCC,
);

sub normalize ($$) {
    my ($form, $str) = @_;
    return $formNorm{$form}->($str) if exists $formNorm{$form};
    Carp::croak($PACKAGE . "::normalize: invalid form name: $form");
}

# --- the checks: YES / NO by comparison (perl's MAYBE is answered definitely) ----
# (each argument is read ONCE, as perl's XS does: a tied or magical value is
# fetched once per call)
sub checkNFD ($)  { my $s = $_[0]; NFD($s) eq $s }
sub checkNFC ($)  { my $s = $_[0]; NFC($s) eq $s }
sub checkNFKD ($) { my $s = $_[0]; NFKD($s) eq $s }
sub checkNFKC ($) { my $s = $_[0]; NFKC($s) eq $s }

our %formCheck = (
    NFC  => \&checkNFC,  C  => \&checkNFC,
    NFD  => \&checkNFD,  D  => \&checkNFD,
    NFKC => \&checkNFKC, KC => \&checkNFKC,
    NFKD => \&checkNFKD, KD => \&checkNFKD,
    FCD  => \&checkFCD,  FCC => \&checkFCC,
);

sub check ($$) {
    my ($form, $str) = @_;
    return $formCheck{$form}->($str) if exists $formCheck{$form};
    Carp::croak($PACKAGE . "::check: invalid form name: $form");
}

# --- character data --------------------------------------------------------------
sub getCombinClass ($) { builtin::unicode_combining_class($_[0]) }

# The full canonical / compatibility decomposition of one code point, or undef
# when it has none (Hangul syllables decompose algorithmically, as in perl).
sub getCanon ($) {
    my $c = chr $_[0];
    my $d = NFD($c);
    return $d eq $c ? undef : $d;
}
sub getCompat ($) {
    my $c = chr $_[0];
    my $d = NFKD($c);
    return $d eq $c ? undef : $d;
}

# --- decompose / reorder / compose ---------------------------------------------------
# decompose: each character replaced by its full decomposition, NOT reordered
# across characters (perl's decompose; NFD is reorder(decompose(...))).
sub decompose ($;$) {
    my ($str, $compat) = @_;
    my $form = $compat ? 'NFKD' : 'NFD';
    return join '', map { builtin::unicode_normalize($form, $_) } split //, $str;
}

# reorder: the canonical ordering -- each run of non-starters stably sorted by
# its combining class.
sub reorder ($) {
    my @c = split //, $_[0];
    my @cc = map { getCombinClass(ord $_) } @c;
    my $out = '';
    my $i = 0;
    while ($i < @c) {
        if ($cc[$i] == 0) { $out .= $c[$i++]; next }
        my $j = $i;
        $j++ while $j < @c && $cc[$j] != 0;
        $out .= join '', map { $c[$_] } sort { $cc[$a] <=> $cc[$b] || $a <=> $b } $i .. $j - 1;
        $i = $j;
    }
    return $out;
}

# compose: the canonical composition of perl's XS (pv_utf8_compose): a
# character joins the last starter unless a character between them blocks it
# (one of the same class, or of a higher class); composition exclusions never
# compose (the primitive excludes them).  composeContiguous composes only a
# character with nothing left uncomposed between it and the starter.
sub compose ($)           { _compose($_[0], 0) }
sub composeContiguous ($) { _compose($_[0], 1) }
sub _compose {
    my ($str, $contig) = @_;
    my @u = map { ord } split //, $str;
    my $out = '';
    my ($s, $pre, @seq);
    for my $uv (@u) {
        my $cc = getCombinClass($uv);
        if (!defined $s) {
            if ($cc == 0) { ($s, $pre) = ($uv, 0) }
            else          { $out .= chr $uv }
            next;
        }
        if (!(($contig && @seq) || ($cc != 0 && $pre == $cc) || $pre > $cc)) {
            my $comp = builtin::unicode_composite($s, $uv);
            if (defined $comp) { $s = $comp; next }
        }
        $pre = $cc;
        if ($cc != 0) { push @seq, $uv; next }
        $out .= chr($s) . join('', map { chr } @seq);
        @seq = ();
        ($s, $pre) = ($uv, 0);
    }
    $out .= chr($s) . join('', map { chr } @seq) if defined $s;
    return $out;
}

# --- FCD / FCC (perl's :fast) ------------------------------------------------------
# checkFCD is perl's XS loop: the class of each character's first decomposed
# character may not be below the class of the previous one's last.  checkFCC
# answers by comparison, like the four checks.
sub checkFCD ($) {
    my $pre = 0;
    for my $c (split //, $_[0]) {
        my $d = getCanon(ord $c);
        $d = $c if !defined $d;
        my $cur = getCombinClass(ord substr($d, 0, 1));
        return !!0 if $cur != 0 && $cur < $pre;
        $pre = getCombinClass(ord substr($d, -1));
    }
    return !!1;
}
sub FCD ($)      { my $s = $_[0]; checkFCD($s) ? $s : NFD($s) }
sub FCC ($)      { composeContiguous(reorder(decompose($_[0]))) }
sub checkFCC ($) { my $s = $_[0]; FCC($s) eq $s }

# --- the partial forms -------------------------------------------------------------
# splitOnLastStarter is perl's XS loop: the string up to its last character of
# combining class 0, and the rest from there.  normalize_partial is perl's Perl.
sub splitOnLastStarter {
    my $s = $_[0];
    my $i = length $s;
    while ($i > 0) {
        $i--;
        last if getCombinClass(ord substr($s, $i, 1)) == 0;
    }
    return (substr($s, 0, $i), substr($s, $i));
}
sub normalize_partial ($$) {
    if (exists $formNorm{$_[0]}) {
        my $n = normalize($_[0], $_[1]);
        my ($p, $u) = splitOnLastStarter($n);
        $_[1] = $u;
        return $p;
    }
    Carp::croak($PACKAGE . "::normalize_partial: invalid form name: $_[0]");
}
sub NFD_partial ($)  { return normalize_partial('NFD',  $_[0]) }
sub NFC_partial ($)  { return normalize_partial('NFC',  $_[0]) }
sub NFKD_partial ($) { return normalize_partial('NFKD', $_[0]) }
sub NFKC_partial ($) { return normalize_partial('NFKC', $_[0]) }

# --- the names that need data SBCL does not expose: they die when CALLED ---------
# (perl's prototypes kept, so a call parses as under perl)
sub _unsupported {
    Carp::croak("Unicode::Normalize::$_[0] is not supported by PCL"
                . " (docs/not-supported.md ns-unicode-normalize)");
}
sub getComposite ($$)   { _unsupported('getComposite') }
sub isExclusion ($)     { _unsupported('isExclusion') }
sub isSingleton ($)     { _unsupported('isSingleton') }
sub isNonStDecomp ($)   { _unsupported('isNonStDecomp') }
sub isComp2nd ($)       { _unsupported('isComp2nd') }
sub isComp_Ex ($)       { _unsupported('isComp_Ex') }
sub isNFD_NO ($)        { _unsupported('isNFD_NO') }
sub isNFC_NO ($)        { _unsupported('isNFC_NO') }
sub isNFC_MAYBE ($)     { _unsupported('isNFC_MAYBE') }
sub isNFKD_NO ($)       { _unsupported('isNFKD_NO') }
sub isNFKC_NO ($)       { _unsupported('isNFKC_NO') }
sub isNFKC_MAYBE ($)    { _unsupported('isNFKC_MAYBE') }

1;
