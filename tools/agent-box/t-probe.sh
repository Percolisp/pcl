#!/bin/bash
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# t-probe.sh [PROBE [HEAVY]]   tests of probe.sh and heavy.sh beside this file (s557t, #8900); about 2.5 minutes.
# The reference is probe.sh.s556 (the version before the relay): whatever a caller can see must be the same, but for the hang.
# heavy.sh runs in a scratch HEAVY_DIR: the real queue is never touched.
here="$(cd "$(dirname "$0")" && pwd)"
P="${1:-$here/probe.sh}"; H="${2:-$here/heavy.sh}"; O="$here/probe.sh.s556"
T="$(mktemp -d)"; trap 'rm -rf "$T"' EXIT
bad=0; n=0
is() { n=$((n + 1)); if [ "$2" = "$3" ]; then echo "ok $n - $1"; else bad=$((bad + 1)); echo "not ok $n - $1"; printf '  got  %.400s\n  want %.400s\n' "$2" "$3"; fi; }

# the hang: a survivor that holds the pipe (its own session, so timeout's group kill misses it); in the background meanwhile
( s=$SECONDS; r=$("$P" perl -e 'use POSIX; if (!fork) { POSIX::setsid(); exec "sleep", "300" } print "main\n"; exit 4' | tail -5); echo "$((SECONDS - s)) $r" > "$T/hang" ) & h1=$!
( s=$SECONDS; r=$(PROBE_TAIL=5 "$P" perl -e 'use POSIX; if (!fork) { POSIX::setsid(); exec "sleep", "300" } print "main\n"; exit 4'; echo "rc $?"); echo "$((SECONDS - s)) $r" > "$T/hang2" ) & h2=$!
( s=$SECONDS; "$P" sleep 300 | cat; echo "$((SECONDS - s)) ${PIPESTATUS[0]}" > "$T/limit" ) & h3=$!
( s=$SECONDS; "$P" sh -c 'trap "" TERM; while :; do sleep 1; done' | cat; echo "$((SECONDS - s)) ${PIPESTATUS[0]}" > "$T/kill" ) & h4=$!

# old = new, for each way a caller reads: both streams in one pipe, each in its own, stdout piped and stderr a file, files
cmp_all() { # NAME CMD...
  local name="$1" w a b; shift
  for w in one two outpipe errpipe file; do
    for v in O P; do
      case $w in
        one)     "${!v}" "$@" 2>&1 < "$T/in" | cat > "$T/$v.1"; echo "${PIPESTATUS[0]}" >> "$T/$v.1";;
        two)     { { "${!v}" "$@" < "$T/in" 2>&3 | cat > "$T/$v.1"; } 3>&1 >&4 | cat > "$T/$v.2"; } 4>/dev/null; cat "$T/$v.2" >> "$T/$v.1";;
        outpipe) "${!v}" "$@" 2> "$T/$v.2" < "$T/in" | cat > "$T/$v.1"; echo "${PIPESTATUS[0]}" >> "$T/$v.1"; cat "$T/$v.2" >> "$T/$v.1";;
        errpipe) { "${!v}" "$@" 2>&1 > "$T/$v.1" < "$T/in"; echo "rc $?" >&2; } 2>"$T/$v.3" | cat > "$T/$v.2"; cat "$T/$v.2" "$T/$v.3" >> "$T/$v.1";;
        file)    "${!v}" "$@" > "$T/$v.1" 2>&1 < "$T/in"; echo "rc $?" >> "$T/$v.1";;
      esac
    done
    is "$name ($w)" "$(md5sum < "$T/P.1") $(head -c 300 "$T/P.1" | tr -d "\0")" "$(md5sum < "$T/O.1") $(head -c 300 "$T/O.1" | tr -d "\0")"
  done
}
printf 'l1\nl2\n' > "$T/in"
for rc in 0 1 3 124 137 255; do cmp_all "exit status $rc" sh -c "echo out; echo err >&2; exit $rc"; done
for s in KILL TERM SEGV ABRT PIPE; do cmp_all "killed by $s" perl -e "\$| = 1; print qq{x\\n}; kill $s, \$\$; sleep 1"; done
cmp_all '100,000 lines' perl -e 'print "line $_\n" for 1 .. 100_000'
cmp_all 'stdin' cat
cmp_all 'bytes' perl -e 'binmode STDOUT; print map(chr, 0 .. 255), "no newline"'
cmp_all 'interleaving' perl -e '$| = 1; for (1 .. 300) { print "o$_\n"; print STDERR "e$_\n" }'
cmp_all 'no such command' ./no-such-command
cmp_all 'late output of a child' perl -e 'if (!fork) { sleep 1; print "late\n"; exit } print "main\n"'
sleep 2    # the last of them writes into its file after the probe
export PERL5LIB=/x/y PERL5OPT=-Mstrict PERL_UNICODE=SA PERL_BADLANG=1 LC_ALL=xx_XX WITH_NL=$'a\nb=c'
cmp_all 'the environment' sh -c 'env -0 | sort -z | tr "\0" "\n" | grep -vE "^(INVOCATION_ID|CLAUDE)"'
unset PERL5LIB PERL5OPT PERL_UNICODE PERL_BADLANG LC_ALL WITH_NL
cmp_all 'the environment, bare' sh -c 'env -0 | sort -z | tr "\0" "\n" | grep -vE "^(INVOCATION_ID|CLAUDE)"'
cmp_all 'descriptors, directory, ignored signals' sh -c 'for f in /proc/self/fd/*; do echo ${f##*/}; done; pwd; grep -E "Sig(Ign|Blk)" /proc/self/status; ulimit -a'
cmp_all 'odd arguments' perl -e 'print map "<$_>", @ARGV' -- '' 'a b' $'n\nl' '-x' '--' '*'
# what a perl caller sees in $?, and the order of two probes in one pipe
for c in 'exit 3' 'kill KILL => $$' 'kill TERM => $$' 'kill SEGV => $$'; do
  for v in O P; do perl -e 'my $o = `"$ARGV[0]" perl -e "$ARGV[1]" 2>&1`; print $?' "${!v}" "${c//\$/\\\$}" > "$T/$v.q"; done
  is "\$? of a perl caller: $c" "$(cat "$T/P.q")" "$(cat "$T/O.q")"
done
is 'the order of two probes and the text between' "$( (for i in 1 2 3 4 5; do "$P" echo "a$i"; echo "b$i"; done) | tr '\n' ' ')" 'a1 b1 a2 b2 a3 b3 a4 b4 a5 b5 '
# a caller that stops its probe; a probe into head
for sig in TERM INT KILL; do
  for v in O P; do
    { "${!v}" sh -c "echo \$\$ > $T/$v.pid; exec sleep 77" & echo $! > "$T/$v.top"; wait $!; echo "$?" > "$T/$v.rc"; } 2>/dev/null | cat &
    w=$!; sleep 1.5; kill -$sig "$(cat "$T/$v.top")"; wait $w 2>/dev/null; sleep 0.3
    kill -0 "$(cat "$T/$v.pid")" 2>/dev/null && { echo alive; kill -9 "$(cat "$T/$v.pid")"; } > "$T/$v.alive" || echo gone > "$T/$v.alive"
  done
  is "the caller sends $sig: the status" "$(cat "$T/P.rc")" "$(cat "$T/O.rc")"
  if [ $sig = KILL ]; then is "$sig: the command is gone (with the old script it lived on)" "$(cat "$T/P.alive")" gone
  else is "$sig: the command" "$(cat "$T/P.alive")" "$(cat "$T/O.alive")"; fi
done
s=$SECONDS; r=$("$P" yes | head -2 | tr '\n' ' '); is 'yes | head ends at once' "$r $((SECONDS - s < 10))" 'y y  1'
s=$SECONDS; "$P" perl -e 'use POSIX; if (!fork) { POSIX::setsid(); open STDOUT, ">", "/dev/null"; open STDERR, ">", "/dev/null"; sleep 20; exit } print "m\n"' 2>&1 | cat > "$T/d"
is 'a survivor that let go of the pipe delays nobody' "$(cat "$T/d") $((SECONDS - s < 10))" 'm 1'
# PROBE_TAIL
is 'PROBE_TAIL=3' "$(PROBE_TAIL=3 "$P" seq 1 100000)" "$(printf '99998\n99999\n100000')"
is 'PROBE_TAIL, no newline at the end' "$(PROBE_TAIL=2 "$P" printf 'a\nb\nc')" "$(printf 'b\nc')"
is 'PROBE_TAIL past the whole' "$(PROBE_TAIL=9 "$P" printf '\na\n'; echo .)" "$(printf '\na\n.')"
is 'PROBE_TAIL: status, and the variable is not the command'\''s' "$(PROBE_TAIL=3 "$P" sh -c 'echo "[$PROBE_TAIL]"; exit 5'; echo $?)" "$(printf '[]\n5')"
is 'PROBE_TAIL=x is refused' "$(PROBE_TAIL=x "$P" true 2>/dev/null; echo $?)" 64
is 'no command: usage' "$("$P" 2>/dev/null; echo $?)" 64

# heavy.sh, in a directory of its own
export HEAVY_DIR="$T/heavy" HEAVY_BOUNDED=1; mkdir "$HEAVY_DIR"
printf '#!/bin/sh\necho precious\n' > "$T/gate.sh"; chmod +x "$T/gate.sh"; cp "$T/gate.sh" "$T/gate.copy"
r=$("$H" t leg "$T/gate.sh" "$T/gate.copy" 2>&1); rc=$?
is 'heavy.sh refuses an executable LOG' "$rc $(ls "$HEAVY_DIR" | wc -l) $(cmp "$T/gate.sh" "$T/gate.copy" && echo untouched)" '64 0 untouched'
is '... and says so in one line' "$(printf '%s\n' "$r" | grep -c "gate.sh")" 1
"$H" t leg "$T/new.log" sh -c 'echo hi; exit 3'; is 'a LOG that does not exist yet' "$? $(grep -c '^hi$' "$T/new.log") $(tail -1 "$T/new.log" | grep -c 'END rc=3')" '3 1 1'
"$H" t leg "$T/new.log" true; is 'a LOG that exists is appended to' "$? $(grep -c '=== heavy.sh t leg END' "$T/new.log")" '0 2'
"$H" t leg /dev/null true; is '/dev/null as LOG' "$?" 0

wait $h1 $h2 $h3 $h4
read -r s r < "$T/hang";  is 'a survivor holding the pipe: the caller returns in time' "$([ "$s" -le 130 ] && echo in time) $r" 'in time main'
read -r s r < "$T/hang2"; is '... with PROBE_TAIL too' "$([ "$s" -le 130 ] && echo in time) $(tr '\n' ' ' < "$T/hang2" | cut -d' ' -f2-)" 'in time main rc 4 '
read -r s r < "$T/limit"; is 'the time limit' "$([ "$s" -ge 119 ] && [ "$s" -le 130 ] && echo in time) $r" 'in time 124'
read -r s r < "$T/kill";  is 'the time limit, TERM ignored' "$([ "$s" -ge 124 ] && [ "$s" -le 130 ] && echo in time) $r" 'in time 137'
echo "1..$n"; [ $bad = 0 ] && echo "ALL OK" || echo "$bad FAILED"
exit $((bad > 0))
