#!/bin/bash
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# inner.sh HERE ROOT FILE MODE [INC] : runs INSIDE the confinement, cwd = the work directory
H=$1; R=$2; F=$3; M=$4; I=$5; inc=(); [ -n "$I" ] && inc=("-I$I"); mod=(); [ "$M" = pm ] && mod=(--module)
export PERL_HASH_SEED=0 PCLTREE_FILE="$F" PCLTREE_OUT="$PWD/ins.tsv" PCLTREE_MUTATE="${6:-}"
t0=$(date +%s.%N)
timeout -k 5 150 perl "${inc[@]}" "-I$H" -MPclTree "$R/pl2cl" "${mod[@]}" "$F" >cl.out 2>pcl.err; echo "pcl rc $?" >status
t1=$(date +%s.%N)
grep -a -c 'PCL-DROP\|PARSE ERROR\|statement dropped' cl.out >>status
timeout -k 5 600 perl "$H/one.pl" "$F" ins.tsv res.tsv "${inc[@]}" >one.out 2>&1; echo "one rc $?" >>status
t2=$(date +%s.%N); echo "times $t0 $t1 $t2" >>status; rm -f cl.out; exit 0
