# Compare two versions of tinytable

Run this on demand from the repository root. Both arguments accept a local
Git revision (branch, tag, commit, remote tracking ref or revision expression)
or a directory containing package source. The first is the reference.
Use `.` for the current tree including uncommitted changes. Git revisions
use committed files only. Neither comparison switches branches or edits the inputs.

~~~sh
audit=sandbox/performance/audit/compare.py

# PR branch against main, including website examples from main
python "$audit" main HEAD --site main --snapshots

# Compare a tag with main, using the same examples for both
python "$audit" 0.18.0 main --site main

# Current work versus HEAD, also testing the candidate without scripts
python "$audit" HEAD . --site --snapshots --no-js

# Small control run
python "$audit" main~1 main --seeds 5 --widths 1280
~~~

For an unmerged GitHub PR, fetch the ref first. For example, after
`git fetch origin pull/123/head`, use `origin/main FETCH_HEAD --site origin/main`.
Only run trusted revisions and documentation. Installation, R examples and page
scripts execute code locally. Separate R libraries isolate package versions
but provide no security sandbox.

## Requirements

Use Python 3.10+, Pillow, Playwright, Chromium, Git, tar, R and the build
dependencies of both revisions. For example, in a Python virtual environment
run `python -m pip install pillow playwright` and `python -m playwright install chromium`.
The harness also accepts system Chromium on PATH or an explicit BROWSER_PATH.
Older versions may require Pandoc for DOCX. Website runs require altdoc,
Quarto, knitr, the selected site's example dependencies and connectivity for
any data or assets downloaded by R.

## What runs

- Each side gets a fresh source copy, installation and R process. The same
  [R corpus](corpus.R) produces plain, merged, striped and portable tables
  plus 1,000 seeded HTML cases by default. Use `--seeds N` to change this.
  The first 120 seeds and the named examples also exercise Markdown, ANSI,
  LaTeX, Typst and DOCX. Compare text exactly and all unzipped Word parts
  except creation and modification timestamps.
- `--site [REVISION_OR_PATH]` regenerates the HTML site twice with one set of
  docs and seeded examples. Omitting the value selects the current checkout.
  This keeps documentation edits separate from rendering changes. Choose
  sources compatible with both versions. The two PDF tutorials are excluded.
  Each native HTML table is matched by page path and position, including
  ordinary reference tables. This regenerates examples locally without
  crawling a changing public deployment.
- `--snapshots` additionally compares stored HTML fixtures by filename.
  This checks the saved artifacts separately from the regenerated cases.
- Chromium compares both sides with scripts enabled at widths 1280 and 390.
  `--no-js` adds the same comparison with scripts disabled only on the candidate.
  Expect differences if the candidate depends on JavaScript.
- The browser uses each tree's local tinytable assets. It blocks external
  requests and logs the URLs. Identical blocked requests are informational.
  Website checks keep local CSS and tinytable styling and spanning scripts,
  isolating native tables from navigation, MathJax, interactive widgets and
  other scripts. Browser checks cover neither live CDN availability nor the
  appearance of blocked images or web fonts.
- Compare text, header scope, coordinates, spans, computed styles including
  pseudo-element borders, geometry within 0.1 CSS pixels and exact full-table
  PNGs. Pixel-only differences trigger a second capture. An unstable result
  still requires review. DOM table order matters.

## Read the result

The first output line is a temporary directory. Use `--out /path/to/new-dir`
to keep results at a chosen location outside the inputs. Look at
`summary.json` and `results.jsonl` for outcomes by case, table, width and JS
mode. Table indices start at zero. Counts include repeated views of each table.
The `diff/` folders hold before, after, difference images when dimensions
match, and cell changes keyed by cell index and property. For text and Word
changes compare the files under `before/pages` and `after/pages`. Each side
also has its revision, installation and build log.

Exit zero means the comparisons passed. A difference, missing output, failed
render, hidden table, script error or R diagnostic returns nonzero, even
when both versions reject the same feature. A failed package or site build
also stops with a nonzero status. Check the corresponding `build.log`.
Older interfaces may require selecting a compatible site revision or running
the standalone corpus without `--site`.
