"""python browser.py baseline-pages candidate-pages [reps]"""

import sys, shutil, gzip, os
from pathlib import Path
from playwright.sync_api import sync_playwright

old, new = map(lambda p: Path(p).resolve(), sys.argv[1:3])
runs = int(sys.argv[3]) if len(sys.argv) > 3 else 5
probe = """() => [...document.querySelectorAll("td,th")].map(e=>{
  const s=getComputedStyle(e),r=e.getBoundingClientRect();
  return [e.innerText,e.dataset.row,e.dataset.col,e.scope,e.rowSpan,e.colSpan,
    r.x,r.y,r.width,r.height,s.textAlign,s.verticalAlign,s.fontWeight,s.fontStyle,
    s.color,s.backgroundColor,s.padding,s.borderTop,s.borderRight,s.borderBottom,s.borderLeft,
    getComputedStyle(e,"::before").borderTop,getComputedStyle(e,"::before").borderLeft,
    getComputedStyle(e,"::before").borderRight,getComputedStyle(e,"::after").borderBottom].map((x,i)=>i>=21 && x.startsWith("0px ")?"0px":x)
})"""
with sync_playwright() as pw:
    b = pw.chromium.launch(
        executable_path=os.getenv("BROWSER_PATH", shutil.which("chromium"))
    )
    print(b.version, flush=True)
    for name in os.getenv(
        "CASES",
        "10-merged 10-mixed 100-sparse 1000-plain 1000-sparse 1000-merged 1000-dense 1000-mixed 2000-dense 5000-dense multi",
    ).split():
        ref = None
        for k in range(runs + 1):
            order = [old, new] if k % 2 == 0 else [new, old]
            if name.startswith("gt-"):
                order = [new]
            for idx, root in enumerate(
                order + ([new] if k == 0 and len(order) == 2 else [])
            ):
                nojs = idx == 2
                f = root / ("page-" + name + ".html")
                p = b.new_page(
                    java_script_enabled=not nojs,
                    viewport={"width": 1280, "height": 900},
                )
                errors = []
                p.on("pageerror", lambda e: errors.append(str(e)))
                p.on(
                    "request",
                    lambda r: (
                        errors.append(r.url) if r.url.startswith("http") else None
                    ),
                )
                p.route("http**/*", lambda r: r.abort())
                c = p.context.new_cdp_session(p)
                c.send("Performance.enable")
                p.goto(f.as_uri())
                elapsed = (
                    []
                    if nojs
                    else p.evaluate("""async () => {
                  await document.fonts.ready;
                  document.querySelector('table:last-of-type').getBoundingClientRect();
                  const t=performance.now();
                  await new Promise(r=>requestAnimationFrame(()=>requestAnimationFrame(r)));
                  return [t,performance.now()]
                }""")
                )
                metrics = {
                    m["name"]: m["value"]
                    for m in c.send("Performance.getMetrics")["metrics"]
                }
                assert not errors, errors
                if k:
                    print(
                        name,
                        root.name,
                        *elapsed,
                        *[
                            metrics[x] * 1000
                            for x in (
                                "ScriptDuration",
                                "RecalcStyleDuration",
                                "LayoutDuration",
                            )
                        ],
                        metrics["Nodes"],
                        flush=True,
                    )
                elif name.startswith("10-") or name in ("multi", "1000-merged"):
                    data = p.evaluate(probe)
                    img = p.screenshot()
                    if root == old:
                        ref = (data, img)
                    else:
                        assert ref[0] == data, next(
                            ((x, y) for x, y in zip(ref[0], data) if x != y),
                            (len(ref[0]), len(data)),
                        )
                        assert img == ref[1], name
                if k == 0 and not nojs:
                    raw = f.read_bytes()
                    print(
                        "bytes",
                        name,
                        root.name,
                        len(raw),
                        len(gzip.compress(raw)),
                        flush=True,
                    )
                p.close()
    b.close()
