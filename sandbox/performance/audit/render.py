"""Local Chromium comparisons of semantic cells, computed styles and pixels."""

import base64
import io
import json
import math
import os
import re
import shutil
from pathlib import Path
from urllib.parse import urlsplit

from PIL import Image, ImageChops
from playwright.sync_api import Error, sync_playwright

PROBE = Path(__file__).with_name("probe.js").read_text()


def isolate(match):
    # Preserve tinytable's own style and span scripts. Quarto navigation,
    # analytics, math typesetting and plot widgets are separate JS applications.
    script = match[0]
    if "createTabulator(" in script or "new Tabulator(" in script:
        return ""
    return (
        script
        if re.search(
            r"tinytable\.js|TinyTableRules|TinyTable\.|cellsToStyle|styleCell\(|spanCell\(", script
        )
        else ""
    )


def capture(page, path, side):
    errors, blocked = [], set()
    assets = side / "package/inst"

    def serve(route):
        url = route.request.url
        name = urlsplit(url).path
        if "/tinytable@" in name and "/inst/" in name:
            asset = (assets / name.split("/inst/", 1)[1]).resolve()
            if asset.is_relative_to(assets) and asset.is_file():
                return route.fulfill(path=asset)
        blocked.add(url)
        route.abort()

    def onerror(e):
        errors.append(str(e))

    page.on("pageerror", onerror)
    page.route("http**/*", serve)
    try:
        target = path
        if path.is_relative_to(side / "pages/site"):
            # Preserve the base URL, doctype, local images and Quarto CSS.
            target = path.with_name(".audit-" + path.name)
            target.write_text(
                re.sub(
                    r"<script\b.*?</script>",
                    isolate,
                    path.read_text(),
                    flags=re.DOTALL | re.IGNORECASE,
                )
            )
        try:
            page.goto(target.as_uri(), wait_until="load")
        finally:
            if target != path:
                target.unlink()
        tables = []
        for (x, y, w, h), cells in page.evaluate(PROBE):
            image = None
            if w * h:
                # Leave a guard band outside the crop. Chromium occasionally
                # drops the final column on captures wider than the viewport.
                clip = {
                    "x": max(0, int(x)),
                    "y": max(0, int(y)),
                    "width": math.ceil(w) + 4,
                    "height": math.ceil(h) + 4,
                    "scale": 1,
                }
                shot = page.cdp.send(
                    "Page.captureScreenshot",
                    {
                        "format": "png",
                        "clip": clip,
                        "captureBeyondViewport": True,
                        "optimizeForSpeed": True,
                    },
                )
                image = Image.open(io.BytesIO(base64.b64decode(shot["data"]))).convert(
                    "RGB"
                )
                image = image.crop(
                    (0, 0, math.ceil(w + x - int(x)), math.ceil(h + y - int(y)))
                )
            tables.append((cells, image))
        return tables, errors, sorted(blocked)
    finally:
        page.unroute("http**/*", serve)
        page.remove_listener("pageerror", onerror)


def difference(left, right, dest):
    a, m = left
    b, n = right
    changes = []
    if len(a) != len(b):
        changes.append(["cells", len(a), len(b)])
    for i, (x, y) in enumerate(zip(a, b)):
        for field, v in x.items():
            val = y[field]
            if v != val and not (
                field in ("x", "y", "width", "height") and abs(v - val) <= 0.1
            ):
                changes.append([i, field, v, val])
    delta = ImageChops.difference(m, n) if m and n and m.size == n.size else None
    if not changes and delta is not None and delta.getbbox() is None:
        return "equal"
    dest.mkdir(parents=True, exist_ok=True)
    (dest / "cells.json").write_text(json.dumps(changes, ensure_ascii=False, indent=2))
    for img, name in [(m, "before"), (n, "after"), (delta, "difference")]:
        if img:
            img.save(dest / (name + ".png"))
    if m is None and n is None:
        return "hidden"
    return "changed" if changes else "pixels"


class Browser:
    def __init__(self, out, args):
        self.out, self.args = out, args

    def __enter__(self):
        self.pw = sync_playwright().start()
        self.browser = self.pw.chromium.launch(
            executable_path=os.getenv("BROWSER_PATH", shutil.which("chromium"))
        )
        (self.out / "chromium").write_text(self.browser.version + "\n")
        self.pages = []
        for js in [True, True, False] if self.args.no_js else [True, True]:
            p = self.browser.new_page(java_script_enabled=js)
            p.cdp = p.context.new_cdp_session(p)
            self.pages.append(p)
        return self

    def __exit__(self, *args):
        self.browser.close()
        self.pw.stop()

    def compare(self, key, pair):
        for width in self.args.widths:
            for page in self.pages:
                page.set_viewport_size({"width": width, "height": 900})
            for i, page in enumerate(self.pages):
                try:
                    tables, errors, blocked = capture(
                        page,
                        pair[min(i, 1)],
                        self.out / ("before" if i == 0 else "after"),
                    )
                except Error as e:
                    yield {
                        "status": "render failed",
                        "width": width,
                        "page": i,
                        "message": str(e),
                    }
                    break
                if i == 0:
                    ref, base_errors, base_blocked = tables, errors, blocked
                    continue
                info = {"width": width, "js": i == 1}
                if errors or base_errors:
                    yield dict(
                        status="script errors", before=base_errors, after=errors, **info
                    )
                if blocked or base_blocked:
                    yield dict(
                        status="same blocked requests"
                        if blocked == base_blocked
                        else "different blocked requests",
                        before=base_blocked,
                        after=blocked,
                        **info,
                    )
                if not ref and not tables:
                    yield dict(
                        status="empty" if key.parts[0] == "site" else "missing table",
                        **info,
                    )
                if len(ref) != len(tables):
                    yield dict(
                        status="table count", before=len(ref), after=len(tables), **info
                    )
                for j, ab in enumerate(zip(ref, tables)):
                    dest = (
                        self.out
                        / "diff"
                        / key
                        / f"{width}-{'on' if i == 1 else 'off'}-{j}"
                    )
                    status = difference(*ab, dest)
                    if status == "pixels" and len(ref) == len(tables):
                        # A repeat may expose rasterization noise. Preserve the
                        # first diff and still require review in that case.
                        for page2, path, side in zip(
                            [self.pages[0], page], pair, ["before", "after"]
                        ):
                            again, errs, _ = capture(page2, path, self.out / side)
                            if errs or len(again) != len(tables):
                                break
                            if side == "before":
                                check = again[j]
                            elif (
                                difference(check, again[j], dest / "repeat") == "equal"
                            ):
                                status = "unstable pixels"
                    yield dict(status=status, table=j, **info)
