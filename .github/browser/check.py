"""Render installed-package fixtures. Only local files can satisfy requests."""

import os
import re
import sys
from pathlib import Path
from urllib.parse import urlsplit

from playwright.sync_api import sync_playwright
from interactive import check_interactive

interactive = ("display", "grouped", "full", "both", "paged", "inserted", "blocked", "encoded")

pages = Path(sys.argv[1]).resolve()
engine = sys.argv[2]
revision = (pages / "revision").read_text().strip()
assert re.fullmatch("[a-f0-9]{40}", revision)
site = "https://fixture.test/"
cdn = "https://cdn.jsdelivr.net/gh/vincentarelbundock/tinytable@"


def check(page, case, mode, scripts=True):
    # Older documents load frozen paths. New ones must use the exact revision.
    portable = case in interactive or case.startswith("custom-") or case in ("contrast", "portable", "bootstrap", "tabulator")
    legacy = case == "legacy"
    quarto = case in ("flatly", "darkly", "toggle")
    prefix = "main/inst/" if legacy else f"{revision}/inst/assets/"
    folder = Path("inst") if legacy else Path("inst/assets")
    files = ("tinytable.js", "tinytable.css") if scripts else ("tinytable.css",)
    assets = {cdn + prefix + file: folder / file for file in files}
    seen = set()
    errors = []

    def serve(route):
        url = route.request.url
        # Quarto Bootswatch themes import Lato. Use system fonts offline.
        if quarto and url.startswith("https://fonts.googleapis.com/css"):
            return route.fulfill(content_type="text/css", body="/* offline */")
        if url in assets and not portable:
            seen.add(url)
            return route.fulfill(path=assets[url])
        if url.startswith(site):
            path = (pages / urlsplit(url).path.lstrip("/")).resolve()
            if path.is_relative_to(pages) and path.is_file():
                if case == "blocked":
                    return route.fulfill(path=path, headers={"Content-Security-Policy": "script-src 'none'"})
                return route.fulfill(path=path)
        errors.append(f"Unexpected request: {url}")
        route.abort()

    page.route("**/*", serve)
    page.on("pageerror", lambda error: errors.append(str(error)))
    if case == "inserted":
        page.add_init_script("""window.MathJax = {typesetPromise: async rows => {
            rows.forEach(row => row.dataset.typeset = 'yes');
        }}""")
    page.goto(f"{site}{case}.html")
    assert not errors, errors
    assert seen == (set() if portable else set(assets)), seen
    assert page.evaluate('matchMedia("(prefers-color-scheme: dark)").matches') == (
        mode == "dark"
    )
    if case in interactive:
        check_interactive(page, case, scripts)
        assert not errors, errors
        return
    if case == "tabulator":
        rows = page.locator(".tabulator-row")
        rows.first.wait_for(state="visible")
        assert rows.count() == 2
        assert rows.locator("svg").count() == 2
        assert rows.first.locator(".tabulator-cell").last.inner_text() == "1/2/2025"
        assert not errors, errors
        return
    tables = page.locator("table.tinytable")
    assert tables.count() == (2 if quarto else 1)
    assert all(t.is_visible() for t in tables.all())
    table = tables.first
    first = table.locator("tbody td").first
    if legacy:
        assert (
            first.evaluate("e => getComputedStyle(e).backgroundColor")
            == "rgb(237, 237, 237)"
        )
        return

    if case.startswith("custom-"):
        # A computed border alone is insufficient if the stylesheet never
        # generates the pseudo-element that draws it.
        rule, content, position = first.evaluate("""e => {
            const s = getComputedStyle(e, "::after");
            return [s.borderBottom, s.content, s.position];
        }""")
        assert content not in ("none", "normal"), content
        assert position == "absolute", position
        style = "dotted" if case == "custom-reveal" else "dashed"
        assert rule == f"1px {style} rgb(0, 0, 0)", rule
        return
    if case == "contrast":
        for bg, expected in [("black", "white"), ("white", "black")]:
            page.evaluate("bg => document.body.style.backgroundColor = bg", bg)
            page.wait_for_function(
                """c => document.querySelector("table").style.getPropertyValue("--tt-auto-line") === c""",
                arg=expected, timeout=5000,
            )
            colors = table.locator("th").evaluate_all(
                'cells => cells.map(e => getComputedStyle(e, "::before").borderTopColor)'
            )
            assert colors[:2] == ["rgb(0, 0, 0)", "rgb(255, 255, 255)"], colors
        assert not errors, errors
        return

    assert first.get_attribute("rowspan") == "2"
    assert table.locator("tbody tr").nth(1).locator("td").all_text_contents() == ["2"]

    # Compare with the engine's own serialization of fractional alpha.
    overlay = page.evaluate("""() => {
        const probe = document.createElement("div");
        probe.style.backgroundColor = "rgba(128,128,128,.14)";
        document.body.append(probe);
        const color = getComputedStyle(probe).backgroundColor;
        probe.remove();
        return color;
    }""")

    black = "rgb(0, 0, 0)"
    white = "rgb(255, 255, 255)"

    def check_styles(expected):
        borders = """color => [...document.querySelectorAll("table.tinytable thead th")].every(
            th => getComputedStyle(th, "::before").borderTopColor === color
        )"""
        if scripts:
            # Observer updates are batched on the next animation frame.
            page.wait_for_function(borders, arg=expected, timeout=5000)
        else:
            # No observer or animation frame is needed for static CSS. Firefox
            # can suspend requestAnimationFrame when JavaScript is disabled.
            assert page.evaluate(borders, expected)
        assert (
            table.locator("thead th").first.evaluate("e => getComputedStyle(e).color")
            == "rgb(255, 0, 0)"
        )
        assert first.evaluate("""e => {
            const s = getComputedStyle(e);
            return [s.color, s.backgroundColor, s.fontWeight];
        }""") == ["rgb(255, 255, 255)", "rgb(18, 52, 86)", "700"]
        rule = table.locator("tbody td").last.evaluate("""e => {
            const s = getComputedStyle(e, "::after");
            return [s.borderBottomColor, parseFloat(s.borderBottomWidth)];
        }""")
        assert rule[0] == "rgb(34, 85, 187)" and rule[1] > 0, rule
        stripe = table.locator("tbody tr").last.locator("td").first
        assert stripe.evaluate("""e => {
            const s = getComputedStyle(e, "::after");
            return [s.borderBottomColor, getComputedStyle(e).backgroundColor];
        }""") == [expected, overlay]
        if case == "toggle":
            orange = tables.last.locator("tbody td").last
            assert orange.evaluate("""e => {
                const s = getComputedStyle(e);
                return [s.color, getComputedStyle(e, "::after").borderBottomColor,
                        getComputedStyle(e.parentNode).backgroundColor, parseFloat(s.paddingLeft) > 1];
            }""") == ["rgb(255, 165, 0)", expected, overlay, True]

    check_styles(white if case == "darkly" else black)
    if not scripts:
        return
    if case == "toggle":
        for theme in ("dark", "light"):
            page.locator(".quarto-color-scheme-toggle").first.click()
            page.wait_for_function(
                "t => document.body.classList.contains('quarto-' + t)", arg=theme
            )
            page.wait_for_function(
                "t => getComputedStyle(document.body).backgroundColor === (t === 'dark' ? 'rgb(34, 34, 34)' : 'rgb(255, 255, 255)')",
                arg=theme,
            )
            check_styles(white if theme == "dark" else black)
        # Two tables on different surfaces must update independently.
        tables.last.evaluate("t => t.parentElement.style.backgroundColor = '#222'")
        page.wait_for_function(
            """() => {
            const [a,b] = document.querySelectorAll("table.tinytable");
            const rule = t => getComputedStyle(t.querySelector("th"), "::before").borderTopColor;
            return rule(a) === "rgb(0, 0, 0)" && rule(b) === "rgb(255, 255, 255)";
        }""",
            timeout=5000,
        )
        assert not errors, errors
        return

    if case == "bootstrap":
        for theme in ("dark", "light"):
            page.evaluate("t => document.documentElement.dataset.bsTheme = t", theme)
            check_styles(white if theme == "dark" else black)
        page.locator(".container").first.evaluate("e => e.style.backgroundColor = '#222'")
        check_styles(black)
        table.evaluate("e => e.classList.add('table-dark')")
        check_styles(white)
        page.emulate_media(media="print")
        check_styles(black)
        assert page.evaluate("bootstrap.Tooltip.VERSION") == "5.3.8"
        assert table.evaluate(
            "e => getComputedStyle(e).getPropertyValue('--bs-table-bg')"
        )
        assert not errors, errors
        return

    # A transparent table must follow the document, including after a theme switch.
    def check_color():
        host = page.locator("body").evaluate("e => getComputedStyle(e).color")
        for t in tables.all():
            cell = t.locator("tbody td").last
            actual = cell.evaluate("e => getComputedStyle(e).color")
            assert actual == host, f"Cell color {actual} differs from host {host}"

    if quarto:
        assert tables.last.locator("td").inner_text() == "Second table"
        check_color()
    for fg, bg in [("#eeeeee", "#222222"), ("#212529", "#ffffff")]:
        page.evaluate(
            "([fg,bg]) => Object.assign(document.body.style,{color:fg,backgroundColor:bg})",
            [fg, bg],
        )
        check_color()
        if not quarto:
            check_styles(white if bg == "#222222" else black)

    if case == "portable":
        page.evaluate("document.body.style.backgroundColor = '#222'")
        check_styles(white)
        page.emulate_media(media="print")
        check_styles(black)
        page.emulate_media(media="screen")
        check_styles(white)
        panel = page.locator(".container").first
        for background, expected in [
            ("white", black),
            ("rgba(0, 0, 0, .2)", white),
            ("rgba(255, 255, 255, .8)", black),
            ("#222", white),
        ]:
            panel.evaluate("(e, bg) => e.style.backgroundColor = bg", background)
            check_styles(expected)
        table.evaluate("e => e.style.setProperty('--tt-line-color', '#014785')")
        check_styles("rgb(1, 71, 133)")
    assert not errors, errors


with sync_playwright() as pw:
    browser = getattr(pw, engine).launch(executable_path=os.getenv("BROWSER_PATH"))
    print(engine, browser.version)
    for case in (
        *interactive,
        "contrast",
        "custom-tinytable",
        "custom-bootstrap",
        "custom-reveal",
        "linked",
        "portable",
        "bootstrap",
        "tabulator",
        "toggle",
        "flatly",
        "darkly",
        "legacy",
    ):
        for mode in ("light", "dark"):
            print(case, mode, flush=True)
            page = browser.new_page(color_scheme=mode)
            try:
                check(page, case, mode)
            except Exception:
                page.screenshot(path=f"failure-{case}-{mode}.png", full_page=True)
                raise
            finally:
                page.close()
    for case in ("linked", "portable", "full", "paged"):
        print(case, "without JavaScript", flush=True)
        page = browser.new_page(java_script_enabled=False, color_scheme="light")
        check(page, case, "light", scripts=False)
        page.close()
    browser.close()
