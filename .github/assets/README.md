# Maintaining HTML assets

Published documents still load four files directly from `main/inst/`.
Keep those paths and bytes intact. Run `make assets-legacy` to check them.
The manifest covers only the historical files. Do not regenerate it for a
routine release.

New HTML links to the immutable commit recorded in `R/assets.R`. Portable
tables use the corresponding files installed from `inst/assets/`. A package
version bump alone never requires changing the asset pin.

## Changing the bundle

1. Edit `inst/assets/`. For the Tabulator theme edit the SCSS in `inst/`
   and run `make tabulator-prod`. Test the local files with
   `theme_html(portable = TRUE)`.
2. Commit and push the asset files first. The commit cannot contain its own
   SHA. Fetch the published branch before updating the pin.
3. Run `git fetch origin main`, then `make assets-update`. This finds the
   most recent change to the bundle on `origin/main`, checks all four files
   against jsDelivr and writes the pin only if every byte matches.
4. Commit the changed `R/assets.R`. Run `make assets-check` before release.
   A mismatch or unavailable CDN is a failed check. Retry after publication
   has propagated, without switching to a floating URL.

To publish the bundle and the new pin in one PR, push the asset commit first,
then use `make assets-update ASSET_REF=origin/my-branch` and
`make assets-check ASSET_REF=origin/my-branch`. **Use a merge commit**
so the pinned commit remains reachable from main. After a squash or rebase,
fetch main and repin to the published commit before releasing.

The maintenance targets use Git, R, curl and shasum. The network check runs
outside package tests. If the bundle gains a new file, add it to the list in
`check.R` and exercise both delivery modes in `inst/tinytest/test-assets.R`.

## Updating third-party dependencies

Keep the npm versions in `R/html_dependencies.R` exact. Review the upstream
licenses and update `inst/templates/html-dependencies.txt` and the checksums
for each affected file. Check that the new scripts and styles can be inlined
without fetching fonts or other files. Verify every download in a fresh
R session from the repository root.

```r
pkgload::load_all()
for (file in names(html_dependency_md5)) {
  url <- html_dependency_url(file)
  stopifnot(nzchar(html_dependency_text(file, url)))
}
```

Run the [browser checks](../browser/README.md) before release. Update the
expected versions in the tests alongside the pins. MathJax is linked
separately in `inst/templates/html.html` because it loads additional files
at runtime.
