"""Exercise the actual controls of native interactive HTML tables."""


def check_interactive(page, case, scripts):
    def field(name):
        return page.get_by_label(name, exact=True)

    def click(name):
        page.get_by_role("button", name=name, exact=True).click()

    def ids():
        return "".join(page.locator('tbody td[data-col="1"]').all_text_contents())

    def escape():
        page.keyboard.press("Escape")

    def check_bottom_rule():
        assert page.locator("tbody").first.evaluate(
            "body => parseFloat(getComputedStyle(body).borderBottomWidth) > 0")
        # Only explicitly styled cells should carry their own rule as rows move.
        assert page.locator("tbody td").evaluate_all("""cells => cells.filter(cell =>
            parseFloat(getComputedStyle(cell, '::after').borderBottomWidth) > 0
        ).map(cell => cell.textContent.trim())""") == (["B"] if case == "display" else [])

    if case == "encoded":
        assert page.locator("table[data-lazy] tbody tr").count() == 10
        label = page.locator('tbody td[data-col="2"]').first
        assert label.inner_text() == "a > b"
        width = page.locator("table").bounding_box()["width"]
        click("Next page")
        assert label.text_content() == "longer\u00a0label"
        assert abs(page.locator("table").bounding_box()["width"] - width) < 1
        field("Search table").fill(">")
        click("Last page")
        assert label.inner_text() == "a > b"
        # A shorter label in a wider font must wrap without shifting columns.
        label.evaluate("cell => { cell.textContent = 'WWWWWWWWWW'; cell.style.fontSize = '2em' }")
        assert abs(page.locator("table").bounding_box()["width"] - width) < 1
        assert label.evaluate("cell => cell.scrollWidth <= cell.clientWidth + 1")
        return

    if case == "blocked":
        assert page.locator("tbody tr:visible").count() == 250
        assert page.get_by_role("searchbox").count() == 0
        return

    if case == "inserted":
        assert ids() == "FirstSecondAB"
        click("Next page")
        assert ids() == "FirstSecondCTotal"
        page.wait_for_function("Array.from(document.querySelectorAll('tbody tr')).every(r => r.dataset.typeset)")
        click("Sort by p")
        assert ids() == "FirstSecondBA"
        return

    if case == "paged":
        rows = page.locator("tbody tr")
        if not scripts:
            assert rows.count() == 250
            assert "Car 250" in rows.last.inner_text()
            return
        assert page.locator("table[data-lazy=true]").count() == 1
        assert rows.count() == 10
        assert page.locator(".tt-panel input").count() == 0
        click("Filter label")
        options = page.locator(".tt-options")
        assert 0 < options.locator("input").count() < 30
        assert field("Car 001").get_attribute("aria-setsize") == "250"
        field("Find values").fill("250")
        assert options.locator("input").count() == 1
        field("Find values").fill("")
        field("Find values").press("Tab")
        assert field("Car 001").evaluate("c => c === document.activeElement")
        field("Car 001").check()
        field("Car 001").press("End")
        field("Car 250").press("Space")
        assert ids() == "1250"
        field("Car 250").press("Home")
        assert field("Car 001").is_checked()
        options.evaluate("list => list.scrollTop = list.scrollHeight")
        field("Car 250").wait_for(state="visible")
        assert field("Car 250").is_checked()
        assert field("Car 001").evaluate("c => c === document.activeElement")
        assert options.locator("input").count() < 30
        click("Clear filter")
        assert rows.count() == 10
        escape()
        field("Select row 1").click()
        page.locator('thead th[data-col="1"]').press("Alt+ArrowRight")
        click("Last page")
        assert rows.last.locator("td[data-col]").all_text_contents() == ["Car 250", "250", "25.00", "A"]
        assert rows.last.locator('td[data-col="2"]').evaluate("c => getComputedStyle(c).fontWeight") == "700"
        field("Select row 250").click()
        with page.expect_download() as download:
            click("Download CSV")
        assert download.value.path().read_text(encoding="utf-8-sig").splitlines() == [
            "label,id,price,category", "Car 001,1,0.10,A", "Car 250,250,25.00,A"]
        click("First page")
        assert field("Select row 1").is_checked()
        click("Reset")
        click("Sort by category")
        assert rows.first.locator('td[data-col="1"]').inner_text() == "2"
        click("Last page")
        assert rows.last.locator('td[data-col="1"]').inner_text() == "248"
        click("Reset")
        field("Search table").fill("Car 175")
        assert ids() == "175"
        click("Clear search")
        click("Filter id")
        field("Minimum id").fill("240")
        escape()
        click("Sort by id")
        click("Sort by id")
        assert rows.first.locator('td[data-col="1"]').inner_text() == "250"
        page.evaluate("window.dispatchEvent(new Event('beforeprint'))")
        assert rows.count() == 11
        page.evaluate("window.dispatchEvent(new Event('afterprint'))")
        assert rows.count() == 10
        click("Next page")
        assert ids() == "240"
        return

    if not scripts:
        assert ids() == "ABCDEF"
        assert page.get_by_role("searchbox").count() == 0
        return

    if case == "display":
        search = field("Search table")
        clear = field("Clear search")
        assert clear.is_hidden()
        search.fill("0.05")
        assert ids() == "AB"
        check_bottom_rule()
        assert clear.evaluate("""button => {
            const b = button.getBoundingClientRect();
            const s = button.previousElementSibling.getBoundingClientRect();
            return b.left >= s.left && b.right <= s.right && b.top >= s.top && b.bottom <= s.bottom;
        }""")
        click("Clear search")
        assert clear.is_hidden() and search.evaluate("s => s === document.activeElement")
        search.fill("no matches")
        search.press("Escape")
        assert ids() == "ABCDEF" and clear.is_hidden()
        click("Sort by p")
        assert ids() == "BACEFD"
        colors = page.locator('tbody td[data-col="1"]').evaluate_all(
            "cells => cells.map(c => getComputedStyle(c).backgroundColor)")
        assert colors[0] != colors[1] and colors == colors[:2] * 3
        assert page.locator('tbody td[data-col="3"]').first.evaluate(
            "c => getComputedStyle(c).backgroundColor") == "rgb(0, 128, 128)"
        check_bottom_rule()
        bold = page.locator('tbody tr:first-child td[data-col="2"]')
        assert bold.evaluate("c => getComputedStyle(c).fontWeight") == "700"
        click("Sort by p")
        assert ids() == "FCEABD"
        click("Sort by p")
        assert ids() == "ABCDEF"
        click("Sort by team")
        assert ids() == "CDEABF"
        field("Sort by p").click(modifiers=["Shift"])
        assert ids() == "CEDBAF"
        return

    if case == "grouped":
        assert ids() == "FirstAB"
        field("Select row 1").click()
        field("Select row 2").click()
        assert field("Select row 2").is_checked() and not field("Select row 1").is_checked()
        assert page.locator("tbody [rowspan='2']").count() == 1
        click("Sort by p")
        assert ids() == "FirstBA"
        click("Next page")
        assert ids() == "FirstCSecondE"
        assert page.locator("tbody [rowspan='2']").count() == 0
        field("Search table").fill("Jan")
        assert ids() == "SecondEF"
        return

    if case == "both":
        page.get_by_role("searchbox").first.fill("no matches")
        assert page.locator("tbody").first.inner_text() == ""
        assert "First" in page.locator("tbody").last.inner_text()
        return

    assert case == "full"
    page.evaluate("document.body.style.cssText = 'background: #222; color: #eee'")
    page.wait_for_function("getComputedStyle(document.querySelector('thead')).backgroundColor === 'rgb(34, 34, 34)'")
    page.evaluate("document.body.style.cssText = ''")
    reset = page.get_by_role("button", name="Reset", exact=True)
    assert reset.inner_text() == "↺" and reset.get_attribute("title") == "Reset"
    assert ids() == "AB"
    # A saved text filter is incompatible with the current numeric filter.
    click("Sort by p")
    page.evaluate("""() => {
        const key = 'tinytable:' + location.pathname + ':results';
        const saved = JSON.parse(localStorage.getItem(key));
        saved.state.filters[1] = {Contains: '0'};
        localStorage.setItem(key, JSON.stringify(saved));
    }""")
    page.reload()
    assert ids() == "BA"
    click("Reset")
    page.evaluate("""() => {
        const key = 'tinytable:' + location.pathname + ':results';
        const saved = JSON.parse(localStorage.getItem(key));
        delete saved.state.filters;
        localStorage.setItem(key, JSON.stringify(saved));
    }""")
    page.reload()
    assert ids() == "AB"
    # A move takes the hovered column's slot. Preview its far edge in each direction.
    def drag_preview(source, target, edge):
        return page.evaluate("""([source, target, edge]) => {
            const head = j => document.querySelector('thead tr:last-child th[data-col="' + j + '"]');
            const dataTransfer = new DataTransfer();
            const fire = (j, type) => head(j).dispatchEvent(new DragEvent(type,
                {dataTransfer, bubbles: true, cancelable: true}));
            fire(source, 'dragstart');
            fire(target, 'dragover');
            const marker = document.querySelector('.tt-drop-marker')?.getBoundingClientRect();
            const bounds = head(target).getBoundingClientRect();
            const correct = edge ? marker && Math.abs(marker.left + marker.width / 2 - bounds[edge]) < 3
                && marker.height > bounds.height : !marker;
            if (edge) fire(target, 'drop');
            else fire(source, 'dragend');
            return correct && !document.querySelector('.tt-drop-marker');
        }""", [source, target, edge])

    assert drag_preview(1, 3, None)  # Different header group
    assert drag_preview(1, 2, "right")
    assert ids() == "AB"
    assert drag_preview(1, 2, "left")
    click("Next page")
    assert ids() == "CD"
    check_bottom_rule()
    field("Search table").fill("0.049")
    assert ids() == "B"
    click("Clear search")
    panel = page.locator(".tt-panel:popover-open")
    click("Filter p")
    click("Filter p")
    assert not panel.count()
    click("Filter p")
    panel.get_by_label("Minimum comparison").select_option("strict")
    assert page.get_by_role("button", name="Clear filter p", exact=True).count() == 0
    panel.get_by_label("Minimum comparison").select_option(value="")
    clear_filter = panel.get_by_label("Clear filter", exact=True)
    assert clear_filter.is_hidden()
    assert panel.get_by_placeholder("Min").count() == 1
    assert panel.get_by_placeholder("Max").count() == 1
    assert panel.locator(".tt-bound option").all_text_contents() == ["≥", ">", "≤", "<"]
    field("Maximum p").fill("0.051")
    assert ids() == "AB"
    panel.get_by_label("Maximum comparison").select_option("strict")
    assert ids() == "B"
    assert clear_filter.inner_text() == "↺"
    clear_filter.click()
    assert panel.is_visible() and clear_filter.is_hidden()
    assert field("Maximum p").input_value() == "" and ids() == "AB"
    field("Maximum p").fill("0.05")
    escape()
    click("Clear filter p")
    assert page.get_by_role("button", name="Filter p", exact=True).evaluate("b => document.activeElement === b")
    click("Filter day")
    field("Minimum day").fill("2026-01-01")
    assert ids() == "DE"
    panel.get_by_label("Minimum comparison").select_option("strict")
    assert ids() == "EF"
    panel.get_by_label("Minimum comparison").select_option(value="")
    escape()
    assert ids() == "DE"
    click("Filter flag")
    panel.get_by_label("Value").select_option("true")
    assert ids() == "E"
    escape()
    click("Reset")
    click("Filter team")
    assert panel.locator("label").all_text_contents() == ["Y", "X"]
    panel.get_by_text("X", exact=True).click()
    escape()
    click("Last page")
    assert ids() == "F"
    page.reload()
    assert ids() == "AB"
    click("Filter team")
    assert field("X").is_checked()
    escape()
    click("Last page")
    assert ids() == "F"
    click("Reset")
    page.evaluate("""() => document.addEventListener("tinytable:selection",
        e => window.chosen = e.detail.rows)""")
    field("Select row 2").click()
    click("Next page")
    field("Select row 3").click()
    assert page.evaluate("window.chosen") == [2, 3]
    click("Visible columns")
    panel.get_by_text("day", exact=True).click()
    escape()
    assert page.locator("thead tr:first-child th").last.get_attribute("colspan") == "2"
    page.locator('thead [data-row="0"][data-col="1"]').press("Alt+ArrowRight")
    field("Resize p").press("ArrowRight")
    # Exercise clipboard serialization without operating system permissions.
    page.evaluate("""Object.defineProperty(navigator, "clipboard", {
        value: { writeText: async text => { window.copied = text; } }
    })""")
    click("Copy to clipboard")
    copied = page.evaluate("window.copied")
    assert copied.splitlines() == ["p\tid\tteam\tflag", "0.05\tB\tX\tFALSE", "0.20\tC\tY\tTRUE"]
    with page.expect_download() as download:
        click("Download CSV")
    assert download.value.path().read_bytes().decode() == "\ufeff" + copied.replace("\t", ",")
    page.reload()
    assert page.locator("thead tr:last-child th").first.get_attribute("data-col") == "2"
    assert page.locator('thead [data-row="0"][data-col="2"]').evaluate("h => !!h.style.width")
    assert not field("Select row 2").is_checked()
    click("Reset")
    page.locator(".tt-size").select_option("4")
    assert ids() == "ABCD"
    page.evaluate("window.dispatchEvent(new Event('beforeprint'))")
    assert ids() == "ABCDEF"
    page.evaluate("window.dispatchEvent(new Event('afterprint'))")
    assert ids() == "ABCD"
