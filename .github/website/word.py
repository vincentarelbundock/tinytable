"""Build the Word manual after altdoc creates the Quarto project's man pages."""

import html
import re
import shutil
import subprocess
from pathlib import Path
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[2]
CHAPTERS = [
    "tinytable",
    "format",
    "style",
    "group",
    "plot",
    "theme",
    "word",
    "customization",
    "html",
    "notebooks",
    "interactive",
    "latex",
    "tips",
    "alternatives",
    "gallery",
]


def chapter(name):
    text = (ROOT / "vignettes" / f"{name}.qmd").read_text()
    text = re.sub(r"^---\n.*?\n---\n", "", text, flags=re.DOTALL)
    if name == "alternatives":
        text = "# Alternative packages\n\n" + text
    if name == "interactive":
        # Show browser-only examples as source without running the widgets.
        text = text.replace("```{r}", "```r")
        text = re.sub(r"^#\|.*\n", "", text, flags=re.MULTILINE)
    if name == "tips":
        for fmt, tip in [("typst", "tips_typst"), ("pdf", "tips_latex")]:
            text = text.replace(f'when-format="{fmt}"', 'when-format="docx"')
            text = text.replace("{{< include " + tip + ".qmd >}}", chapter(tip))
    return re.sub(
        r"\]\(([\w-]+)\.qmd\)",
        r"](https://vincentarelbundock.github.io/tinytable/vignettes/\1.html)",
        text,
    )


def arguments(match):
    # Flatten Rd's HTML layout tables into one paragraph per argument.
    body = re.sub(
        r"<tr>\s*<td.*?>(.*?)</td>\s*<td>(.*?)</td></tr>",
        r"<p><strong>\1</strong></p>\2",
        match[1],
        flags=re.DOTALL,
    )
    return subprocess.check_output(
        ["quarto", "pandoc", "-f", "html", "-t", "gfm", "--wrap=none"],
        input=body,
        text=True,
    )


def reference(path):
    title, _, body = path.read_text().partition("\n")
    title = title.removeprefix("## ").replace("{.unnumbered}", "").strip()
    body = re.sub(
        r"<pre><code[^>]*>(.*?)</code></pre>",
        lambda m: "```r\n" + html.unescape(m[1]).strip() + "\n```",
        body,
        flags=re.DOTALL,
    )
    body = re.sub(
        '<table role = "presentation">(.*?)</table>', arguments, body, flags=re.DOTALL
    )
    return f"## {path.stem}\n\n{title}\n{body}"


def build():
    version = re.search(
        r"^Version: (.+)$", (ROOT / "DESCRIPTION").read_text(), re.MULTILINE
    )[1]
    parts = [
        f"""---
title: tinytable
subtitle: "User guide and function reference · {version}"
format:
  docx:
    toc: true
    toc-depth: 2
bibliography: bibliography.bib
execute:
  warning: false
  message: false
---

```{{r}}
#| include: false
library(tinytable)
set.seed(719)
```

These examples use editable Word tables where supported. Interactive browser features are available in the [online documentation](https://vincentarelbundock.github.io/tinytable/).
"""
    ]
    parts.extend(map(chapter, CHAPTERS))
    parts.append("# Function reference")
    pages = sorted(Path("man").glob("*.qmd"))
    if not pages:
        raise RuntimeError("No altdoc reference pages found")
    parts.extend(map(reference, pages))

    # Quarto needs distinct fences for nested R examples in verbatim blocks.
    source = re.sub(
        r"^````\{verbatim\}.*?^````$",
        lambda m: re.sub(r"^```(?!`)", "~~~", m[0], flags=re.MULTILINE),
        "\n\n".join(parts),
        flags=re.MULTILINE | re.DOTALL,
    )
    # Render outside the website project to avoid invoking this hook recursively.
    with TemporaryDirectory() as directory:
        work = Path(directory)
        shutil.copytree(ROOT / "vignettes" / "figures", work / "figures")
        shutil.copy(ROOT / "vignettes" / "bibliography.bib", work)
        (work / "tinytable-manual.qmd").write_text(source)
        subprocess.run(
            ["quarto", "render", "tinytable-manual.qmd", "--to", "docx"],
            cwd=work,
            check=True,
        )
        shutil.copy(work / "tinytable-manual.docx", "vignettes")


if __name__ == "__main__":
    build()
