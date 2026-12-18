#!/usr/bin/env bash
set -euo pipefail
out=${1:?Supply a scratch directory for browser fixtures}
Rscript .github/browser/fixtures.R "$out"
# Keep a real pre-pinning document, including its original @main URLs.
git show 83997990029ceae59ec485d1a9fd29a601f79d1a:inst/tinytest/_tinysnapshot/html-striped.html > "$out/legacy.html"
cp .github/browser/encoded.qmd "$out"
for theme in flatly darkly toggle encoded; do
  quarto render "$out/$theme.qmd"
done
