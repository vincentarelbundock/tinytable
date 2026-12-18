# HTML browser checks

The HTML browsers workflow builds one set of fixtures on Linux and tests
those exact pages in Chromium, Firefox and WebKit. Relevant pull requests
run on Linux. A tag push or manual run adds Windows and macOS. WebKit
coverage does not guarantee the same behavior in Safari.

The fixtures include a historical document from before asset pinning, new
linked and portable tables, and three Quarto documents with multiple tables.
Building the portable Bootstrap and Tabulator fixtures requires jsDelivr access.
The browser rejects all network dependencies for portable pages.
The toggle fixture switches between Flatly and Darkly and checks default rules,
stripes, explicit colors and padding after each change. Portable HTML checks
cover print media, nested translucent panels and an explicit rule override.
The linked and portable examples also run without JavaScript to check static
styles and spans. Each page runs with light and dark browser preferences. The tests change
the host colors after load and check the computed styles and cell structure.
Requests for the expected CDN URLs use the corresponding checked-in files.
The runner stubs Quarto's Google Fonts CSS, blocks unexpected requests and
captures a screenshot on failure. Live CDN verification is separate.

## Local run

From the repository root on Linux, with R, Quarto, Python 3.12 and Git
history including 83997990 available, run the following in a Python virtual
environment.

```sh
work=$(mktemp -d)
mkdir "$work/lib"
R CMD INSTALL --library="$work/lib" .
R_LIBS="$work/lib" bash .github/browser/build.sh "$work/pages"
python -m pip install playwright==1.66.0
python -m playwright install --with-deps chromium
python .github/browser/check.py "$work/pages" chromium
```

Use `firefox` or `webkit` for the other engines. To use a system Chromium,
skip the browser installation and set `BROWSER_PATH` to the executable path.
