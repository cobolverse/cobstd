#!/usr/bin/env python3
"""Build the GitHub Pages site: python3 site/build.py [--out _site]

Every example on the page is a piece of a program in site/examples. This compiles those
with cobstd and GnuCOBOL (cobc), runs them, and puts each piece next to what it printed.
"""
import argparse
import json
import pathlib
import re
import shutil
import subprocess
import tempfile

HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parent
PAGE = ["index.html", "kit.css", "theme.css", "kit.js", "app.js", "fonts"]
MODULES = ["str", "date", "map", "sort", "json", "regex"]


def run(*cmd, cwd):
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, check=True).stdout


def reference(name):
    """The comment at the top of a copybook, and the record below it."""
    lines = (ROOT / f"copy/{name}.cpy").read_text().splitlines()
    n = next(i for i, line in enumerate(lines) if not line[6:].startswith("*>"))
    return "\n".join(line[6:][2:].removeprefix(" ").rstrip() for line in lines[:n]), "\n".join(line[7:] for line in lines[n:])


def example(name, work):
    text = (HERE / f"examples/{name}.cbl").read_text()
    data = re.search(r"\*>@data\n(.*?)^ *\*>@end\n", text, re.S | re.M)
    titles = re.findall(r"^ {6}\*>@ (.+)$", text, re.M)
    pieces = [re.sub(r" +STOP RUN\.\n", "", p).rstrip() for p in re.split(r"^ {6}\*>@ .+\n", text, flags=re.M)[1:]]
    (work / f"ex-{name}.cbl").write_text(re.sub(r"^ {6}\*>@ .+$", '           DISPLAY "@@"', text, flags=re.M))
    run("cobc", "-x", "-fixed", "-I", ".", "-o", f"ex-{name}", f"ex-{name}.cbl", *(f"{m}.o" for m in MODULES), cwd=work)
    outs = run(f"./ex-{name}", cwd=work).split("@@\n")[1:]
    assert len(titles) == len(pieces) == len(outs), name
    dedent = lambda code, n: "\n".join(line[n:] for line in code.splitlines())  # noqa: E731
    return dedent(data[1], 7) if data else "", [
        {"title": t, "code": dedent(p, 11), "out": "\n".join(l.rstrip() for l in o.splitlines())} for t, p, o in zip(titles, pieces, outs)]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", default="_site")
    out = pathlib.Path(ap.parse_args().out).resolve()
    shutil.rmtree(out, ignore_errors=True)
    (out / "data").mkdir(parents=True)
    for name in PAGE:
        (shutil.copytree if (HERE / name).is_dir() else shutil.copy)(HERE / name, out / name)

    modules = []
    with tempfile.TemporaryDirectory() as tmp:
        work = pathlib.Path(tmp)
        (work / "COBSTD").mkdir()
        for m in MODULES:
            shutil.copy(ROOT / f"copy/{m}.cpy", work / f"COBSTD/{m.upper()}.cpy")
        (work / "cobstd").symlink_to("COBSTD")
        jobs = [subprocess.Popen(["cobc", "-c", "-fixed", "-I", ".", "-I", str(ROOT / "copy"), "-o", f"{m}.o", str(ROOT / f"src/{m}.cbl")], cwd=work)
                for m in MODULES]
        assert not any([j.wait() for j in jobs]), "cobstd didn't compile"
        for m in MODULES:
            doc, record = reference(m)
            data, examples = example(m, work)
            modules.append({"name": m.upper(), "doc": doc, "record": record, "data": data, "examples": examples,
                            "lines": len((ROOT / f"src/{m}.cbl").read_text().splitlines())})
    version = re.search(r'^version = "(.+)"', (ROOT / "cobpkg.toml").read_text(), re.M)[1]
    commit = run("git", "rev-parse", "HEAD", cwd=ROOT).strip()
    (out / "data/site.json").write_text(json.dumps({"commit": commit, "version": version, "modules": modules}))
    print(f"built {out}: {sum(len(m['examples']) for m in modules)} examples")


if __name__ == "__main__":
    main()
