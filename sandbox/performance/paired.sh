#!/usr/bin/env bash
# Alternate the order of independent R sessions. Run from the candidate checkout.
set -eu
script=$PWD/sandbox/performance/bench.R
old=$1
new=$PWD
results=$2
pattern=${3:-'^(html-1000-dense|page-1000-dense|format-vector|calls-1000|resolver-10000|markdown-1000-mixed|latex-1000-mixed|docx-1000-mixed)$'}
for round in 1 2 3 4 5; do
  if ((round % 2)); then order='old new'; else order='new old'; fi
  for version in $order; do
    (cd "${!version}" && Rscript "$script" "$results/$version" 1 "$pattern")
  done
done
