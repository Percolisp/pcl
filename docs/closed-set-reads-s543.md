# Closed-set reads (s543ad, 2026-11-29): three of perl's closed sets against PCL

**What this is.**  Task #5740's step 1 found that where a batch read a CLOSED SET of perl against
perl's own list once (s543u: every regex escape), the neighbours stopped; where batches added
shapes one at a time, they kept coming.  This batch does that reading for three more sets,
mechanically: each set is taken from perl's OWN table at run time, crossed with the shapes that
decide its behaviour, and run as one small program per cell under perl 5.40.3 and under PCL.
Measurement only: nothing under `Pl/`, `cl/`, `lib/`, `vendor/` changed.

**Measured on** tree `25acbf98` (main = MAIN-READY-121 + s543z), last code commit `352955fb`,
generation v2-17500, perl 5.40.3.  Every result TSV names its tree in its header.

**Re-run it** (anyone, any time; core perl only; each run is fenced, see below):

    tools/closed-set/builtins.pl static            # A: the static table diff
    tools/closed-set/builtins.pl gen DIR && tools/closed-set/builtins.pl run DIR --jobs 3
    tools/closed-set/overload.pl static            # B: which keys the runtime dispatches
    tools/closed-set/overload.pl gen DIR && tools/closed-set/overload.pl run DIR --jobs 3
    tools/closed-set/local.pl gen DIR && tools/closed-set/local.pl run DIR --jobs 3
    tools/closed-set/<set>.pl report RUN.tsv tools/closed-set/causes-<set>.tsv OUT.tsv

A full run is a heavy leg (A 2,991 cells, B 777, C 1,103; three runs per cell: `perl -c`, perl,
PCL): queue it through `heavy.sh`.  Each run goes through `~/pcl-agent-scratch/s513/probe.sh`
when it exists (`$PCL_PROBE` overrides; else `ulimit -v` 2 GB + `timeout`), in a fresh
directory of its own (perl's and PCL's apart), stdin from `/dev/null`.

**Classes per cell** (`tools/closed-set/ClosedSet.pm` `classify`): `SAME` (stdout + exit
status, addresses masked); `STDERR-ONLY` (only stderr differs: counted, not chased); `SILENT`
(stdout or exit differs, PCL said nothing); `LOUD` (PCL said something perl did not: a die, a
refusal, a Lisp condition, a harness `EVAL-ERR` line); `DROP` (`PCL: statement dropped`); `OUT`
(`PCL: unsupported`, an `ns-` id); `PERL-REFUSES` (`perl -c` rejects it: out by rule 9, PCL not run).

RESULTS-PLACEHOLDER
