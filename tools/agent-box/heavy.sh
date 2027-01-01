#!/bin/bash
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# heavy.sh LABEL KIND LOG CMD [ARG...]        (s543 FOUR-SLOT version, 2026-11-22, task #5191: an exclusive leg writes its marker HEAVY.exclusive-waiting.PID BEFORE it waits for slot 1 (one per waiter; the old single HEAVY.exclusive-waiting is still honoured), a bounded leg asks for a live marker before slot 1 too, an exclusive leg's queue line counts the bounded legs running, a CMD file that is not executable is refused at queue time (exit 2); the previous script is heavy.sh.four-slot-s542; was: s542 FOUR-SLOT version, 2026-11-15: the USER -- everything else on the box is turned off; = the s536 four-slot script + the s542 changes (every file argument read, HEAVY_BOUNDED); the three-slot one is heavy.sh.three-slot-s542; was: s536 FOUR-SLOT version, 2026-11-08, the reviewing session -- the USER: the laptop is otherwise idle, "go to town"; 12 GB, 9 GB available with four agents, legs peak ~1.8G under their 4G fence; the s530 three-slot script is heavy.sh.three-slot-s530 beside it; was: s530 THREE-SLOT version, 2026-10-31, Fable -- USER: the 4G fence is a CEILING, not a reservation; measured peaks ~1.8G per leg; the s514 two-slot script is heavy.sh.two-slot-s514; was: s514 TWO-SLOT version, 2026-10-10 17:0x, Fable; the s513 single-lock
#   script is heavy.sh.single-s513 beside it.  Same command line, so no agent changes anything.)
#   KIND = leg    a gate / sweep / companion / board / everyday / gate-set-scan / emission-ab / ir-conform run
#          bench  a MEASUREMENT: takes the WHOLE box and additionally waits (at most 20 min) for a 1-minute load below 2
# THE BOX HAS THREE SLOTS (s530; text below still says two -- read "both" as "all three").  A BOUNDED leg (sweep, board, gate, everyday, gate-set-scan, emission-ab, ir-conform, ...) takes
# ONE slot and runs inside a systemd scope fenced at MemoryMax=4G / MemorySwapMax=1G, so an overrun kills THAT leg
# (rc 137 or a "Killed" line in the log; re-queue it once and tell Fable) and never the sessions.  An EXCLUSIVE leg --
# KIND bench, or a command that is or contains tools/run-perl-suite.pl (the companion: its own 10G scope),
# tools/bench-exec.pl (timing) or tools/t/install-container.t -- takes ALL FOUR slots, in the order 1,2,3,4 (s543: from
# the moment it is queued its live marker stops every bounded leg from STARTING, slot 1 included, so it waits only for the
# legs already running and for an exclusive leg queued before it, never for a bounded leg queued after it; two exclusive
# waiters take slot 1 in turn).  Slot 1 is the pre-17:00 single lock file, so a leg queued
# before the switch keeps its place.  Waits at most 60 minutes for its slot(s), then exits 75 WITHOUT running CMD.
# Runs CMD in the caller's working directory, stdin /dev/null, stdout + stderr APPENDED to LOG between a START and
# an END line; exit status = CMD's.  HEAVY.holder lists the current holders (empty = the box is free).
# Start it in the BACKGROUND.  Nothing here greps process names.
set -u
D="${HEAVY_DIR:-$HOME/pcl-agent-scratch/s513}"
if [ $# -lt 4 ]; then echo "usage: heavy.sh LABEL leg|bench LOG CMD [ARG...]" >&2; exit 64; fi
label="$1"; kind="$2"; log="$3"; shift 3
case "$kind" in leg|bench) ;; *) echo "heavy.sh: KIND must be leg or bench" >&2; exit 64;; esac
# s557t (#8900): a LOG that is an executable file is a slip (CMD given before LOG): it would be appended to.
if [ -f "$log" ] && [ -x "$log" ]; then echo "heavy.sh: the LOG, $log, is an executable file -- the order is LABEL KIND LOG CMD; refused, nothing queued" >&2; exit 64; fi
# s543 (#5191): a CMD that names an existing file which is not executable is refused NOW (it used to wait for its slot(s)
#   and then die "Permission denied", rc 126: 36 minutes).  A command found through PATH (bash, perl, env) is not checked.
case "$1" in */*) chk=1;; *) if type -P "$1" >/dev/null; then chk=0; else chk=1; fi;; esac
if [ $chk = 1 ] && [ -f "$1" ] && [ ! -x "$1" ]; then echo "heavy.sh: $1 is not executable -- chmod +x it (or queue it as: bash $1); refused, nothing queued" >&2; exit 2; fi
excl=0
case "$*" in *run-perl-suite.pl*|*bench-exec.pl*|*install-container.t*) excl=1;; esac
if [ "$kind" = bench ]; then excl=1; fi
# s542: EVERY argument that is a file is read (was: only $1 -- `heavy.sh L leg LOG bash SCRIPT` ran a companion beside a gate).
if [ $excl = 0 ]; then for a in "$@"; do if [ -f "$a" ] && grep -q 'run-perl-suite\.pl\|bench-exec\.pl\|install-container\.t' "$a" 2>/dev/null; then excl=1; break; fi; done; fi
# s542: HEAVY_BOUNDED=1 says "this leg is ONE-JOB pass/fail work" (a companion mover re-run at --jobs 1, a one-file run): it takes
# ONE slot inside the 4G fence although its text names the companion runner.  Never for a timing, never for --jobs > 1.
if [ "${HEAVY_BOUNDED:-0}" = 1 ] && [ "$kind" != bench ]; then excl=0; fi
# s543 (#5191): an exclusive leg's queue line says how many bounded legs hold a slot now (= what it waits for).
running() { local k n=0; for k in 1 2 3 4 5 6 7 8; do grep -q " slot $k: " "$D/HEAVY.holder.$k" 2>/dev/null && n=$((n + 1)); done; printf '%s' "bounded legs running: $n"; grep -q ' slot 1+2+3' "$D/HEAVY.holder.1" 2>/dev/null && printf '; an exclusive leg is running'; }
printf '%s %s waiting since %s%s: %s\n' "$label" "$kind" "$(date +%H:%M:%S)" "$([ $excl = 1 ] && echo " (exclusive) [$(running)]")" "$1" >> "$D/HEAVY.queue"
# s530: the exclusive-waiting marker holds its waiter's pid; a marker whose pid is dead is STALE and ignored (+ removed)
#   -- a killed waiter used to block slots 2 and 3 for everyone (04:0x, 19 min).
# s543 (#5191): one marker per exclusive waiter, HEAVY.exclusive-waiting.PID (content = the pid; read empty while it is
#   being written, so the name's pid stands in), written BEFORE the waiter asks for slot 1; the old single file of the
#   s542 script is honoured by the same rule.  An exclusive leg never asks: it waits on slot 1 behind the others.
excl_waiting() {
  local f p r=1
  for f in "$D/HEAVY.exclusive-waiting" "$D"/HEAVY.exclusive-waiting.[0-9]*; do
    [ -e "$f" ] || continue
    p=$(cat "$f" 2>/dev/null)
    case "${f##*/}" in HEAVY.exclusive-waiting.*) p="${p:-${f##*.}}";; esac
    if [ -n "$p" ] && kill -0 "$p" 2>/dev/null; then r=0; else rm -f "$f"; fi
  done
  return $r
}
exec 8> "$D/HEAVY.lock"      # slot 1 (the former single lock)
exec 9> "$D/HEAVY.lock2"     # slot 2
exec 7> "$D/HEAVY.lock3"     # slot 3 (s530)
exec 6> "$D/HEAVY.lock4"     # slot 4 (s536)
exec 5> "$D/HEAVY.lock5"     # slot 5 (s553: taken only on measured memory, see below)
exec 4> "$D/HEAVY.lock6"     # slot 6 (s555, 2026-12-25: taken only on measured memory, see below)
exec 11> "$D/HEAVY.lock7"    # slot 7 (s557, 2027-01-01: taken only on measured memory, see below)
exec 12> "$D/HEAVY.lock8"    # slot 8 (s557: the same)
deadline=$((SECONDS + 10800))   # s553: three hours (was one: nine batches on five slots, a gate waited 60 minutes and gave up)
slot=""
if [ $excl = 1 ]; then
  # s543 (#5191): the marker goes up BEFORE slot 1 (was: once slot 1 was held -- a bounded leg in slot 1 let slots 2-4
  #   refill for as long as it ran).  Each flock waits in the background so that a TERM / INT / HUP runs the trap at once
  #   (bash defers a trap until a FOREGROUND command ends: a killed waiter kept its live marker up to 60 minutes).
  mk="$D/HEAVY.exclusive-waiting.$$"; fp=""
  trap 'rm -f "$mk"; if [ -n "$fp" ]; then kill "$fp" 2>/dev/null; fi' EXIT; trap 'exit 143' TERM INT HUP
  echo $$ > "$mk"
  xlock() { local t=$((deadline - SECONDS)) r; flock -w "$t" "$1" & fp=$!; wait "$fp"; r=$?; fp=""; return $r; }
  if xlock 8 && xlock 9 && xlock 7 && xlock 6 && xlock 5 && xlock 4 && xlock 11 && xlock 12; then slot="1+2+3+4+5+6+7+8"; fi
  rm -f "$mk"; trap - EXIT TERM INT HUP
else
  # s553 (2026-12-23, the reviewing session): bounded legs take a slot IN THE ORDER THEY QUEUED.  Each waiter holds a ticket
  #   HEAVY.wait.<epoch ns>.<pid>; only the oldest LIVE ticket may try for a slot (a dead waiter's ticket is removed by whoever
  #   meets it).  Before this the free slot went to whichever waiter polled first: with nine batches a full gate waited 60 minutes
  #   behind legs queued after it and gave up (rc 75).  A waiter of the older script has no ticket and still races.
  # HEAVY_FRONT=1 (the reviewing session's merge gate only): the ticket sorts before every other
  tk="$D/HEAVY.wait.${HEAVY_FRONT:+0}$(date +%s%N).$$"; : > "$tk"
  trap 'rm -f "$tk"' EXIT; trap 'exit 143' TERM INT HUP
  my_turn() { local f p; for f in "$D"/HEAVY.wait.*; do [ -e "$f" ] || continue; p="${f##*.}"; if kill -0 "$p" 2>/dev/null; then [ "$f" = "$tk" ]; return; fi; rm -f "$f"; done; return 0; }
  while [ $SECONDS -lt $deadline ]; do
    if ! my_turn; then sleep 3; continue; fi
    if ! excl_waiting && flock -n 8; then slot=1; break; fi
    if ! excl_waiting && flock -n 9; then slot=2; break; fi
    if ! excl_waiting && flock -n 7; then slot=3; break; fi
    # s542: slot 4 is NOT taken while a leg started by the three-slot script holds the whole box (its holder line reads
    #   "slot 1+2+3:"): that script never locked slot 4, and a bounded leg beside its bench would spoil the timing.
    # s550 (2026-12-12, the reviewing session): THREE bounded slots again.  Four bounded legs at once (a merge gate, a CPAN-R leg, two board lanes;
    #   load 15, 2G available) made systemd-oomd kill the GNOME session at 21:00:58 and cost a reboot -- the second time (s536).  An exclusive leg
    #   still locks all four.  The four-slot script is heavy.sh.four-slot-s543.  LATER THE SAME EVENING, after reading the journal: a browser had been up
    #   since 13:07 (7.7G peak + 2.6G swap) -- the word "the box is idle" was true when given and false at the kill, as in s536.  So slot 4 is taken on a
    #   MEASUREMENT, not on a word: only while MemAvailable is at least HEAVY_SLOT4_MIN_KB (default 4 GB: a leg peaks at 1.2 .. 3.1 GB, so the fourth still leaves a margin; with a browser up it never opens).
    if [ "$(awk '/^MemAvailable:/ {print $2}' /proc/meminfo)" -ge "${HEAVY_SLOT4_MIN_KB:-4000000}" ] && ! excl_waiting && ! grep -q 'slot 1+2+3:' "$D/HEAVY.holder.1" 2>/dev/null && flock -n 6; then slot=4; break; fi
    # s553 (2026-12-22, the reviewing session; the owner: use the processor and the memory that are free): a FIFTH bounded slot, taken only while
    #   MemAvailable is at least HEAVY_SLOT5_MIN_KB (default 7 GB).  The box has 16 cores and the legs of an evening like this one are light
    #   (warm-ups, one-file runs, a confined sample run: one process at a time); four slots were full at load 3 with 10 GB available.
    if [ "$(awk '/^MemAvailable:/ {print $2}' /proc/meminfo)" -ge "${HEAVY_SLOT5_MIN_KB:-7000000}" ] && ! excl_waiting && ! grep -q 'slot 1+2+3' "$D/HEAVY.holder.1" 2>/dev/null && flock -n 5; then slot=5; break; fi
    # s555 (2026-12-25, the reviewing session; the owner, alone on the machine: use the memory and the processor that are free): a SIXTH bounded
    #   slot, taken only while MemAvailable is at least HEAVY_SLOT6_MIN_KB (default 8.5 GB).  Five slots were full with two legs waiting at load 5-8
    #   of 16 cores and 9.9 GB available (eight agents; the legs were one-file and confined runs).  An exclusive leg locks all six.
    if [ "$(awk '/^MemAvailable:/ {print $2}' /proc/meminfo)" -ge "${HEAVY_SLOT6_MIN_KB:-8500000}" ] && ! excl_waiting && ! grep -q 'slot 1+2+3' "$D/HEAVY.holder.1" 2>/dev/null && flock -n 4; then slot=6; break; fi
    # s557 (2027-01-01, the reviewing session; the owner asked whether the box was really full: it was not): a SEVENTH and an EIGHTH bounded
    #   slot, each taken only on MEASURED memory: MemAvailable at least HEAVY_SLOT7_MIN_KB (default 9.5 GB) / HEAVY_SLOT8_MIN_KB (default 10.5 GB).
    #   Six slots were full with two legs waiting at load 12 of 16 cores and 9.9 GB available (nine agents; most legs one-file, table and confined runs).
    #   The thresholds rise with the slot: each open leg may still grow to 3 GB.  An exclusive leg locks all eight.
    if [ "$(awk '/^MemAvailable:/ {print $2}' /proc/meminfo)" -ge "${HEAVY_SLOT7_MIN_KB:-9500000}" ] && ! excl_waiting && ! grep -q 'slot 1+2+3' "$D/HEAVY.holder.1" 2>/dev/null && flock -n 11; then slot=7; break; fi
    if [ "$(awk '/^MemAvailable:/ {print $2}' /proc/meminfo)" -ge "${HEAVY_SLOT8_MIN_KB:-10500000}" ] && ! excl_waiting && ! grep -q 'slot 1+2+3' "$D/HEAVY.holder.1" 2>/dev/null && flock -n 12; then slot=8; break; fi
    sleep 5
  done
  rm -f "$tk"; trap - EXIT TERM INT HUP
fi
if [ -z "$slot" ]; then
  echo "heavy.sh: no slot after 3 hours; holders: $(cat "$D/HEAVY.holder" 2>/dev/null | tr '\n' ';')" >&2
  exit 75
fi
if [ "$kind" = bench ]; then
  # s553 (2026-12-22, the reviewing session): at most 5 minutes (was 20).  With five agents on the box the light work of the
  #   others keeps the 1-minute load at 2-3, and the waiting leg holds ALL slots: 12 minutes of an idle box at 19:05-19:17.
  for i in $(seq 1 30); do
    if perl -e 'open my $f, "<", "/proc/loadavg" or exit 0; exit((split " ", <$f>)[0] < 2 ? 0 : 1)'; then break; fi
    sleep 10
  done
fi
holders() { cat "$D"/HEAVY.holder.[12345678] 2>/dev/null | sort -u > "$D/HEAVY.holder.tmp.$$"; mv -f "$D/HEAVY.holder.tmp.$$" "$D/HEAVY.holder"; }
line="$label $kind since $(date +%H:%M:%S) pid $$ slot $slot: $1"
case "$slot" in
  1+2+3+4+5+6+7+8) for k in 1 2 3 4 5 6 7 8; do printf "%s\n" "$line" > "$D/HEAVY.holder.$k"; done;;
  *)   printf '%s\n' "$line" > "$D/HEAVY.holder.$slot";;
esac
holders
echo "=== heavy.sh $label $kind START slot $slot $(date '+%F %T') $(uptime)" >> "$log"
if [ $excl = 0 ] && systemd-run --user --scope -q -p MemoryMax=1G true 2>/dev/null; then
  systemd-run --user --scope -q -p MemoryMax=4G -p MemorySwapMax=1G "$@" 4>&- 5>&- 6>&- 7>&- 8>&- 9>&- 11>&- 12>&- < /dev/null >> "$log" 2>&1
else
  "$@" 4>&- 5>&- 6>&- 7>&- 8>&- 9>&- 11>&- 12>&- < /dev/null >> "$log" 2>&1
fi
rc=$?
if [ $rc -ne 0 ] && [ $excl = 0 ]; then
  echo "=== heavy.sh NOTE: rc=$rc under the 4G memory fence -- if the log ends in Killed / rc 137, the leg exceeded 4G: re-queue it once and tell Fable" >> "$log"
fi
echo "=== heavy.sh $label $kind END rc=$rc $(date '+%F %T') $(uptime)" >> "$log"
case "$slot" in
  1+2+3+4+5+6+7+8) rm -f "$D/HEAVY.holder.1" "$D/HEAVY.holder.2" "$D/HEAVY.holder.3" "$D/HEAVY.holder.4" "$D/HEAVY.holder.5" "$D/HEAVY.holder.6" "$D/HEAVY.holder.7" "$D/HEAVY.holder.8";;
  *)   rm -f "$D/HEAVY.holder.$slot";;
esac
holders
exit $rc
