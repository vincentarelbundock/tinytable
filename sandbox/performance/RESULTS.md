# tinytable performance results

Standard HTML now displays styles, groups and merged cells with scripting disabled.
The integrated build keeps the table-level observer from main for automatic
rule contrast on live theme changes. Styles and spans no longer require
a per-cell JavaScript loop.

## Merge verification

Five warmed samples on a dense 1,000 × 10 table versus main at 2c252c4c,
including native Word export and adaptive HTML rules. Times are medians
in ms [minimum–maximum]. Browser measurements alternated the two versions.

| Operation | Main | Integrated | Speedup |
|---|---:|---:|---:|
| HTML build | 1,377 [1,248–1,503] | 42 [39–49] | 32.8× |
| Portable generation | 1,474 [1,296–1,490] | 47 [42–59] | 31.4× |
| Chromium through layout | 798.7 [689.9–915.4] | 177.9 [166.2–189.4] | 4.49× |

All 1,149 tinytest results passed. The 54 HTML fixtures matched in 216
Chromium comparisons against main across two widths with candidate scripts
enabled and disabled. The installed-package checks also covered changes to
host colors, dark mode, custom stylesheets and opaque cells.

## Initial measurements before integration

Baseline was the starting working tree at 7709e597, including uncommitted native
DOCX changes. Linux, R 4.5.3, headless Chromium 157.0.8103.78, Playwright 1.66.0.
Times are medians in ms [minimum–maximum] over five warmed samples. Ratios compare
medians. Rows measure overlapping work and should never be added. R results are
from separate full runs with an additional alternating-order cross-check on key
cases during development. Browser runs alternate order on local portable files,
with network requests blocked. These are measurements on one system.

Fixtures use integers, ten columns unless indicated, bold text on pink for dense,
plus italic on alternating rows of the first five columns for mixed. Sparse uses
up to 100 explicit cells. Merged includes two column groups, a row group and
styled spans. Build starts with a constructed object. Save includes construction,
theme selection and conversion to a string.

### R scorecard

| Operation (10k cells unless specified) | Before | After | Speedup |
|---|---:|---:|---:|
| Construct dense | 3.4 [3.2–3.6] | 3.2 [3–3.6] | 1.06× |
| HTML build dense | 1299 [1173–1362] | 30 [29–31] | 43.30× |
| HTML build dense 20k | 4458 [4320–4578] | 63 [55–125] | 70.76× |
| Save portable | 1225 [1142–1276] | 34 [33–35] | 36.03× |
| Save linked | 1108 [1091–1216] | 34 [33–35] | 32.59× |
| HTML build plain | 41 [38–43] | 14 [13–16] | 2.93× |
| HTML build sparse | 46 [45–46] | 15 [14–16] | 3.07× |
| HTML build merged | 81 [77–142] | 22 [22–24] | 3.68× |
| HTML build mixed | 1148 [1080–1216] | 31 [31–33] | 37.03× |
| HTML build plain 10 × 5 | 16 [15.2–76.8] | 4.4 [4–4.6] | 3.64× |
| HTML build sparse 10 × 5 | 17 [15.6–19.2] | 5.2 [5.2–5.8] | 3.27× |
| HTML build merged 10 × 5 | 32.2 [31.4–43] | 13.2 [12.2–13.6] | 2.44× |
| Explicit resolver 10k | 276 [274–338] | 1.2 [1.13333–1.23333] | 230.00× |
| Explicit resolver 20k | 843 [827–895] | 2.3 [2.2–4.2] | 366.52× |
| Queue 1,000 calls | 82 [78–83] | 31 [26–32] | 2.65× |
| Build Typst from 1,000 calls | 550 [538–613] | 24 [21–26] | 22.92× |
| Build HTML from 1,000 calls | 601 [560–660] | 18 [18–19] | 33.39× |
| Build Typst from one vector call | 44 [43–46] | 20 [19–22] | 2.20× |
| Markdown dense | 2103 [2067–2123] | 20 [18–22] | 105.15× |
| Markdown mixed | 1962 [1947–1976] | 22 [20–23] | 89.18× |
| LaTeX dense | 776 [765–857] | 41 [39–43] | 18.93× |
| LaTeX mixed | 846 [790–864] | 50 [46–100] | 16.92× |
| Native DOCX XML plain | 571 [565–631] | 28 [27–30] | 20.39× |
| Native DOCX XML mixed | 579 [550–604] | 36 [35–40] | 16.08× |
| Typst 100 distinct sizes | 555 [529–603] | 57 [55–125] | 9.74× |
| Typst 10,000 distinct sizes | 839 [726–923] | 429 [393–437] | 1.96× |

The resolver uses explicit coordinates, alternating bold and unique colors.
Candidate samples average 30 calls. Construction and small builds average five.
The alternating session check gave the following medians and ranges on an
intermediate candidate.

| Cross-check | Before | After | Speedup |
|---|---:|---:|---:|
| html-1000-dense | 1078 [1066–1156] | 33 [32–36] | 32.67× |
| page-1000-dense | 1088 [1077–1163] | 36 [35–42] | 30.22× |
| markdown-1000-mixed | 2027 [2000–2244] | 24 [22–37] | 84.46× |
| latex-1000-mixed | 856 [802–885] | 50 [48–53] | 17.12× |
| docx-1000-mixed | 618 [576–645] | 39 [35–42] | 15.85× |
| resolver-10000 | 299 [281–320] | 2 [2–3] | 149.50× |
| calls-1000 | 618 [583–672] | 24 [23–28] | 25.75× |
| format-vector | 51 [46–55] | 9 [8–11] | 5.67× |

### Browser

Navigation runs through load, font readiness and a forced geometry read.
The paint proxy includes two further animation frames and does not measure
physical display time. Timed runs enable JS on both versions.

| Navigation through layout | Before | After | Speedup |
|---|---:|---:|---:|
| 10 × 5 merged | 17.5 [17.2–20.9] | 17 [16.3–18.6] | 1.03× |
| 10 × 5 mixed | 18.5 [16.9–23.3] | 18.9 [15.4–19.9] | 0.98× |
| 1k sparse | 33.6 [33.1–34.6] | 26 [23–28.2] | 1.29× |
| 10k plain | 112.1 [109.2–151.6] | 108 [103.8–113.4] | 1.04× |
| 10k sparse | 125.9 [114.2–166.1] | 107.4 [102.2–116.1] | 1.17× |
| 10k merged | 131.5 [123.1–175.8] | 113 [108.7–117.4] | 1.16× |
| 10k dense | 584.2 [573.1–591.7] | 113.2 [105.8–114.5] | 5.16× |
| 10k mixed | 611.1 [588.4–671.8] | 111 [108.5–114.6] | 5.51× |
| 20k dense | 1899 [1847–2041.2] | 271.1 [268.9–274.7] | 7.00× |
| 50k dense | 16569 [16235.9–18648.2] | 717.6 [690–726] | 23.09× |
| multi | 25 [22.9–26.8] | 19.1 [15.3–23] | 1.31× |
| 10k dense Paint proxy | 606.8 [592.8–613.1] | 134 [126.7–141.5] | 4.53× |
| 10k dense CDP script | 337.36 [334.23–352.34] | 0.04 [0.01–0.07] | 8434.00× |
| 10k dense CDP style recalculation | 78.77 [77.14–81.47] | 20.57 [19.48–25.08] | 3.83× |
| 10k dense CDP layout | 76.76 [75.93–78.86] | 42.7 [39.12–44.67] | 1.80× |

| Dense portable page | Bytes before → after | Gzip bytes before → after | CDP nodes before → after |
|---|---:|---:|---:|
| 10k | 861,769 → 586,136 | 67,705 → 39,167 | 53,115 → 22,129 |
| 20k | 1,736,769 → 1,183,136 | 130,486 → 74,568 | 106,099 → 44,117 |
| 50k | 4,361,769 → 2,974,136 | 310,436 → 180,675 | 265,099 → 110,117 |

Small mixed navigation increased by 0.4 ms with overlapping ranges. No repeatable
regression above 10% emerged. Script time is at the measurement floor.
For context, gt 1.3.0 took 157/468 ms to generate plain and 822/1,261 ms
to generate dense HTML with shared/inline CSS. Navigation took 130/218 ms
and 131/220 ms respectively. Different fonts, spacing and widths limit comparison.

### Memory and queued operations

Single fresh-process Typst measurements. Slot size is retained bytes for
`@style_other`. Allocation totals come from Rprofmem during build. Peak RSS
includes loading the package and creating the input.

| Fixture | Slot bytes before → after | Allocated MB before → after | Peak RSS KiB before → after |
|---|---:|---:|---:|
| 1M plain | 79,205,608 → 5,352 | 504 → 165 | 697,588 → 501,160 |
| 1M sparse | 79,205,608 → 12,936 | 1,053 → 193 | 671,624 → 492,204 |
| 100k dense | 7,845,600 → 7,203,584 | 218 → 214 | 209,904 → 197,464 |

Removing grid metadata alone saved 7,202,024 bytes on the million-cell grid.
Typst now supplies only requested coordinates to the same resolver for empty or
explicit styles when hooks permit it. Wildcards, including those from themes,
still require the full grid. Other backends and hooks retain their dense view.

For 1/10/100/1,000 compatible calls, Typst build medians went from 24/29/75/550
to 18/18/18/24 ms and HTML from 37/43/90/601 to 16/16/16/18 ms. Only adjacent
equivalent simple scalar styles combine. Alternating bold values still took
546 ms for 1,000 calls. Wider batching would risk changing evaluation order.

## Decisions and second passes

- Emit scoped classes and native spans in R. Transfer covered cell styles to
  the anchor. Removing the styling loop got dense navigation to about 201 ms.
  Using short classes everywhere lost borders in browser comparisons. Keeping
  the border selector only where needed preserved borders and brought navigation
  to 113 ms by avoiding empty pseudo-elements. Layout now accounts for 43 ms.
  Custom code targeting generated classes or covered cells may need adjustment. Optional scripts remain supported.
- Vectorize coordinate matching, preserve wildcard precedence and additive
  lines, delay selector masks and share position resolution across styling,
  formatting and plots. Keep separate typed value handling where semantics differ.
  Dense HTML profiles now emphasize CSS construction and string assembly.
  Ten thousand distinct colors and dashed borders took 259 and 227 ms in
  separate builds. These are promising next targets.
- Group Markdown and ANSI text by style, preserving padding and display width.
  Avoid redundant span work and rendering for vector formatting.
- Vectorize LaTeX rules and ranges. A second profile attributed about 77% of
  the distinct-size case to splitting data frames. Grouping row indices cut
  2,000 distinct sizes from 837 to 46 ms.
- Reuse native DOCX XML fragments for ordinary cells with matching styles and
  borders. Complex content retains the existing path. Packaging the small
  document took about 10 ms separately.
- Format distinct Typst sizes once and use stable ordering. With 100/10,000
  sizes, caching alone measured about 55/644 ms and ordering alone 363/424 ms
  in the revised pipeline. Keep both for different workloads.
- Relative to the starting tree, 21 R files and the HTML template gained 472
  lines and lost 1,034, a net reduction of 562 production lines. No new runtime
  dependency. No Tabulator rewrite, asset release or new selector syntax.

## Compatibility and checks

- Fixed one-column row groups (#737), hidden headers with groups (#736),
  Markdown vector padding and missing values (#735), repeated labels (#729),
  original names after relabeling (#727), numeric sprintf after formatting
  (#725) and one-column logical masks. Deferred #705, #721, #722, #730,
  #713, #726 and #732 as scoped in the plan.
- 973 baseline and 1,054 final tinytest results passed, including seeded
  resolver comparisons. Existing early exits remain in test-ansi.R,
  test-print.R (webshot2) and test-tibble.R. Isolated make check returned
  zero errors, warnings and notes. Legacy hashes, ASCII and diff checks passed.
- Updated 54 HTML snapshots for intentional markup changes. Compared rendered
  content, coordinates, scopes, spans, colors, fonts, padding and borders in
  Chromium against the originals with local assets. No differences remained
  after treating invisible zero-width borders as equivalent. The benchmark
  also checks screenshot and geometry parity on small, grouped and multi-table
  fixtures with candidate JS enabled and disabled.
- Freshly installed Chromium suite passed light/dark, Bootstrap, Quarto,
  legacy and linked/portable checks including disabled scripting. Firefox
  failed to launch under Playwright and WebKit was unavailable. No cross-engine
  claim or live CDN rollout.
- Compared 23 Markdown, LaTeX, Typst and DOCX XML build outputs byte for byte.
  The grouped LaTeX and Typst examples compiled and their rasterized first
  pages matched the originals exactly. Compilation took about 406 and 67 ms
  respectively, excluded from R build measurements.

## Reproduction

Run from the candidate root with OLD set to an absolute copy of the initial
working tree including native DOCX. A clean checkout of the commit lacks
that work. Use fresh output directories because timing files append. The
full baseline at 50k cells can take several minutes. Use the regex argument
to bench.R to restrict cases. Browser benchmarks require Playwright and
Chromium on PATH or BROWSER_PATH. Compilation uses pdflatex and typst.

~~~bash
P="$PWD/sandbox/performance"
OUT=$(mktemp -d)
bash "$P/paired.sh" "$OLD" "$OUT/paired"
for version in old new; do
  root=$PWD
  if [ "$version" = old ]; then root=$OLD; fi
  (
    cd "$root" || exit 1
    dest="$OUT/$version"
    if [ "$version" = new ]; then export RESOLVER_BATCH=30; fi
    Rscript "$P/bench.R" "$dest" 5 .
    Rscript "$P/multi.R" "$dest"
    Rscript "$P/profile.R" "$dest"
    Rscript "$P/extra.R" "$dest-extra"
    Rscript "$P/latex.R" "$dest-latex"
    Rscript "$P/compile.R" "$dest-compile"
    Rscript "$P/memory.R" 100000 plain
    Rscript "$P/memory.R" 100000 sparse
    Rscript "$P/memory.R" 10000 dense
  )
done
python "$P/browser.py" "$OUT/old" "$OUT/new" 5
Rscript "$P/gt.R" "$OUT/new"
CASES='gt-plain-shared gt-plain-inline gt-dense-shared gt-dense-inline' \
  python "$P/browser.py" "$OUT/old" "$OUT/new" 5
Rscript -e 'pkgload::load_all(); tinytest::run_test_dir("inst/tinytest")'
make assets-legacy check-ascii
git diff --check
~~~

For installed-package browser checks follow the [browser instructions](../../.github/browser/README.md).
Run `make check` in a disposable copy because it regenerates documentation.

## Differential audit after the refactor

The [reusable comparison harness](audit/README.md) accepts two Git revisions
or package source trees. It runs on demand, outside the regular test suite.
The following one-time audit also included the deployed site, internal
resolver state and compiled documents.

### HTML coverage

- Crawled all 47 published HTML pages, including the pages in the local site
  inventory. All matched the stored website files. The 36 pages containing
  tables had 213 native tables, 182 from tinytable and 31 other tables.
  The gallery consists of screenshots. Tabulator widgets are outside this count.
- The published site predates the refactor baseline. A direct comparison with
  a fresh build showed 185 differences at desktop width and 183 on mobile.
  Of these, 160 per width involved styles, including the move from black to
  theme-aware rules. Eleven reference tables had changed documentation and
  six examples used fresh random data. Eight desktop and six mobile comparisons
  differed only in pixels. A direct comparison with the live site therefore
  cannot isolate this patch.
- Rebuilt both sides from the same documentation and fixed random inputs.
  Both contained all 213 tables plus two from the new Word reference page.
  All **860 comparisons** matched in Chromium, including pixels, computed
  styles, cell text, dimensions, positions, header scopes and spans. The
  four views used 1,280 and 390 CSS pixels with scripting on and off for the
  candidate. The original used JavaScript. The controlled comparison retained
  website CSS and isolated table scripts from unrelated page applications.
  External image cases were rechecked with cached images. Fonts were local.
- All **54 HTML snapshots** matched across the four views. Standalone portable,
  linked, Bootstrap, Flatly, Darkly and theme-switch examples also matched.
  A frozen legacy document still requires script execution for its stripes,
  as expected.
- All **1,000 randomized tables** matched on semantics and geometry in all
  four views. Three mobile screenshots (seeds 309, 451 and 891) initially
  differed in a single column of pixels at the right edge. Differences were
  intermittent across repeated captures of unchanged files. Each case also
  produced exact matches. Treat these as capture instability. The harness
  retains pixel discrepancies and flags unstable reruns for review.
- The randomized resolver outputs matched exactly after dropping obsolete
  expand.grid metadata. The generators produced no warnings or errors.

### Other formats and controls

- For 120 seeds, Markdown, ANSI, LaTeX, Typst and Word table XML matched
  byte for byte (600 pairs). All parts of 22 Word packages matched, including
  an embedded image and relationships. LibreOffice PDF rasterizations matched.
- Both complete seeded website tutorial PDFs matched page for page. All 21
  individual Typst cases and 16 individual LaTeX cases matched after compilation.
  The standalone pdfLaTeX comparisons used identical character mappings for
  Greek alpha and the CJK sample. Five cases failed on both versions when
  underline and strikeout were combined (seeds 3, 10, 11, 12 and 77).
  Their generated LaTeX matched. This is a pre-existing compilation issue.
- A HEAD versus HEAD control passed. Comparing main (c3aee658) with HEAD
  (7709e597) detected a changed bottom border color on seed 1 at both widths.
  Comparing tag 0.18.0 with main detected the adaptive stripe color change
  and changed Typst output for merged examples. These revision comparisons
  are controls separate from the working-tree refactor.
