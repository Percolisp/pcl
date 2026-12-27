#!/bin/bash
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# run.sh OUTDIR [FILTER] [MUTATION] [LIST] -- PCL's operator grouping against perl's own (docs/details-plan-s556.md section 4).
#
# For each file of LIST (default files.tsv: 200 files; id, stratum, path [, absolute path]) whose id matches FILTER, one at a time,
# CONFINED (tools/pcl-confined: perl runs the file's `use` lines): pl2cl transpiles it with -MPclTree, which writes the grouping
# of PCL's own expression trees as parentheses at the source's positions (ins.tsv); one.pl prints `perl -MO=Deparse,-p,-l` of the
# file with and without them and keeps the statements that differ (res.tsv, `D` rows).  report.pl OUTDIR gives the totals.
# MUTATION bends one of the compiler's tables in memory (P:OP:FIELD=V, F:NAME=V, W:WORD=CLASS): the sensitivity test.
# A file already in OUTDIR is not run again.  About five minutes for the 200.
H=$(cd "$(dirname "$0")" && pwd)
[ $# -ge 1 ] || { echo "usage: run.sh OUTDIR [FILTER] [MUTATION] [LIST]" >&2; exit 64; }
mkdir -p "$1" || exit 2
O=$(cd "$1" && pwd); P=${2:-.}; L=${4:-$H/files.tsv}
W=$(perl "-I$H/../lib" -MPCLPaths -e 'print PCLPaths::root($ARGV[0])' "$H/..") || exit 2
C=$(perl "-I$H/../lib" -MPCLPaths -e 'print PCLPaths::confined_dir()') || exit 2
B=${PCL_CPAN_BUILD:-$HOME/.cpan/build}
perl "$H/draw.pl" "$W" --paths "$L" > "$O/LIST" || exit 2
n=0; bad=0
while IFS=$'\t' read -r id st rel path; do
  [[ $id =~ $P ]] || continue
  n=$((n + 1)); [ -f "$O/$id/status" ] && grep -q times "$O/$id/status" && continue
  [ -f "$path" ] || { echo "$id $path: no such file"; bad=$((bad + 1)); continue; }
  rm -rf "${O:?}/$id"; mkdir -p "$O/$id"
  m=pl; inc=; show=$(dirname "$path"); case "$path" in *.pm) m=pm;; esac
  if [ "$st" = board ]; then d="$B/${rel%%/*}"; show="$d"; case "$rel" in Scalar-List*) ;; *) inc="$d/lib";; esac; fi
  timeout -k 10 900 "$W/tools/pcl-confined" --cache "$C" --work "$O/$id" --show "$show" --show "$H" /bin/bash "$H/inner.sh" "$H" "$W" "$path" "$m" "$inc" "${3:-}" </dev/null >"$O/$id/confined.log" 2>&1
  rc=$?; [ $rc = 0 ] || { echo "$id rc $rc: $(tail -n 1 "$O/$id/confined.log")"; bad=$((bad + 1)); }
done < "$O/LIST"
echo "parse-compare: $n files, $bad did not run"
[ $bad = 0 ]
