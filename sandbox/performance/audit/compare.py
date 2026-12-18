"""Compare two trusted tinytable revisions without switching the working tree."""

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import zipfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]


def checkout(spec, dest):
    source = Path(spec)
    if source.is_dir():
        shutil.copytree(
            source,
            dest,
            ignore=shutil.ignore_patterns(
                ".git",
                ".Rproj.user",
                "docs",
                "_quarto",
                "*.Rcheck",
                "lib",
                "sandbox",
                "trash_files",
                ".quarto",
                ".Rhistory",
                ".RData",
            ),
        )
        return str(source.resolve())
    commit = subprocess.check_output(
        ["git", "rev-parse", "--verify", "--end-of-options", spec + "^{commit}"],
        cwd=ROOT,
        text=True,
    ).strip()
    dest.mkdir()
    archive = dest.parent / "source.tar"
    subprocess.run(["git", "archive", "-o", archive, commit], cwd=ROOT, check=True)
    subprocess.run(["tar", "xf", archive], cwd=dest, check=True)
    archive.unlink()
    return commit


def build(side, args):
    side.mkdir()
    source, lib, pages = side / "package", side / "library", side / "pages"
    ref = checkout(getattr(args, side.name), source)
    (side / "revision").write_text(ref + "\n")
    lib.mkdir()
    env = dict(os.environ, R_LIBS=str(lib) + os.pathsep + os.environ.get("R_LIBS", ""))

    def run(cmd, cwd=side):
        with (side / "build.log").open("a") as log:
            subprocess.run(
                cmd, cwd=cwd, env=env, stdout=log, stderr=subprocess.STDOUT, check=True
            )

    print(side.name, ref, flush=True)
    run(["R", "CMD", "INSTALL", "--no-multiarch", "-l", lib, source])
    run(["Rscript", "--vanilla", HERE / "corpus.R", lib, pages, args.seeds])
    if args.snapshots:
        snapshots = source / "inst/tinytest/_tinysnapshot"
        for f in snapshots.glob("*.html"):
            (pages / "snapshots").mkdir(exist_ok=True)
            shutil.copy(f, pages / "snapshots")
    if args.site:
        # Both packages execute the same documentation, even when a PR edits it.
        docs = side / "examples"
        checkout(args.site, docs)
        # These two documents only produce PDFs and require separate toolchains.
        for name in ("tinytable_tutorial", "tinytable_tutorial_typst"):
            (docs / "vignettes" / (name + ".qmd")).unlink(missing_ok=True)
        for folder, pattern, marker in [
            ("vignettes", "*.qmd", r"^```\{r\}[ \t]*$"),
            ("man", "*.Rd", r"^\\examples\{"),
        ]:
            for path in (docs / folder).glob(pattern):
                text = path.read_text()
                path.write_text(
                    re.sub(
                        marker,
                        lambda m: m[0] + "\nset.seed(719)\n",
                        text,
                        count=1,
                        flags=re.MULTILINE,
                    )
                )
        run(["Rscript", "--vanilla", "-e", "altdoc::render_docs(freeze = FALSE)"], docs)
        shutil.copytree(docs / "docs", pages / "site")


def parts(path):
    if path.suffix == ".docx":
        with zipfile.ZipFile(path) as z:
            data = {
                name: z.read(name) for name in z.namelist() if not name.endswith("/")
            }
            core = "docProps/core.xml"
            if core in data:
                data[core] = re.sub(
                    rb"(<dcterms:(?:created|modified)\b[^>]*>)[^<]+", rb"\1", data[core]
                )
            return data
    return path.read_bytes()


def compare(out, args):
    roots = [out / name / "pages" for name in ("before", "after")]

    def files(root):
        return {
            p.relative_to(root)
            for p in root.rglob("*")
            if p.is_file() and (p.suffix == ".html" or p.parent == root)
        }

    paths = sorted(files(roots[0]) | files(roots[1]))
    if not paths:
        raise RuntimeError("No fixtures generated")
    sys.dont_write_bytecode = True
    from render import Browser

    with Browser(out, args) as browser, (out / "results.jsonl").open("w") as log:
        counts = {}
        for key in paths:
            pair = [root / key for root in roots]
            if not all(x.is_file() for x in pair):
                results = [
                    {
                        "status": "missing",
                        "side": "before" if not pair[0].exists() else "after",
                    }
                ]
            elif key.suffix == ".html":
                results = browser.compare(key, pair)
            elif parts(pair[0]) != parts(pair[1]):
                results = [{"status": "changed"}]
            elif key.suffix == ".messages":
                results = [{"status": "both reported messages"}]
            else:
                results = [{"status": "equal"}]
            for item in results:
                status = item["status"]
                counts[status] = counts.get(status, 0) + 1
                print(json.dumps(dict(case=str(key), **item)), file=log, flush=True)
                if status not in ("equal", "empty", "same blocked requests"):
                    print(key, status, flush=True)
        print(counts)
        (out / "summary.json").write_text(json.dumps(counts, indent=2) + "\n")
        return int(
            bool(counts.keys() - {"equal", "empty", "same blocked requests"})
            or not counts.get("equal")
        )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("before", "after"):
        parser.add_argument(name, help="Git ref or package directory")
    parser.add_argument("--out", type=Path, help="New directory outside both inputs")
    parser.add_argument("--seeds", type=int, default=1000)
    parser.add_argument(
        "--site",
        nargs="?",
        const=str(ROOT),
        help="Include website using shared documentation from this ref or directory (default current checkout)",
    )
    parser.add_argument(
        "--snapshots",
        action="store_true",
        help="Also compare checked-in HTML snapshots by name",
    )
    parser.add_argument(
        "--no-js",
        action="store_true",
        help="Also compare baseline with candidate scripting disabled",
    )
    parser.add_argument("--widths", nargs="+", type=int, default=[1280, 390])
    args = parser.parse_args()
    if args.seeds < 0 or min(args.widths) < 1:
        parser.error("Invalid seeds or width")
    args.seeds = str(args.seeds)
    out = (
        args.out.resolve()
        if args.out
        else Path(tempfile.mkdtemp(prefix="tinytable-audit-"))
    )
    for spec in (args.before, args.after, args.site):
        if spec and Path(spec).is_dir() and out.is_relative_to(Path(spec).resolve()):
            parser.error("Output must be outside input directories")
    if args.out:
        out.mkdir(parents=True)
    print(out, flush=True)
    (out / "arguments.json").write_text(
        json.dumps(vars(args), default=str, indent=2) + "\n"
    )
    with ThreadPoolExecutor(2) as workers:
        list(workers.map(lambda name: build(out / name, args), ("before", "after")))
    return compare(out, args)


if __name__ == "__main__":
    raise SystemExit(main())
