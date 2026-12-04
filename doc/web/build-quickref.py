#!/usr/bin/env python3
"""Build the SNEG quick reference and publication list for publication under /sneg/."""

import argparse
from pathlib import Path
import re
import subprocess


ROOT = Path(__file__).resolve().parents[2]
DESTINATION = ROOT / "build/sneg-quickref"


def render(markdown):
    html = subprocess.run(
        ["pandoc", "--from=gfm+tex_math_dollars", "--to=html5",
         "--math-method=mathml", "--syntax-highlighting=none"],
        input=markdown, capture_output=True, check=False,
    )
    if html.returncode:
        raise SystemExit(html.stderr.decode("utf-8"))
    return html.stdout.decode("utf-8").rstrip()


def publications():
    """Publication list from PUBLICATIONS.md, served at /sneg/publications/."""
    page = f"""<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>Publications using SNEG | Second quantization in Mathematica</title>
  <meta name="description" content="Published work that used the SNEG package for symbolic second-quantization calculations, grouped by subject.">
  <link rel="canonical" href="https://nrgljubljana.ijs.si/sneg/publications/">
  <link rel="describedby" href="../llms.txt">
  <link rel="icon" href="/favicon.ico">
  <link rel="stylesheet" href="/assets/site.css">
</head>
<body>
<header>
  <nav aria-label="Breadcrumb"><a href="/">NRG Ljubljana</a> / <a href="/sneg/">SNEG</a></nav>
  <p><a href="/sneg/quick-reference/">Quick reference</a> · <a href="/sneg/examples/">Worked examples</a></p>
</header>
<hr>
<main>
{render((ROOT / "PUBLICATIONS.md").read_bytes())}
</main>
</body>
</html>
"""
    directory = DESTINATION / "publications"
    directory.mkdir(parents=True, exist_ok=True)
    (directory / "index.html").write_text(page, encoding="utf-8")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--release", metavar="VERSION",
                        help="published release that QUICKREF.md and llms.txt describe "
                             "(default: the version in PacletInfo.wl); needed between "
                             "releases, when PacletInfo.wl has the version in development")
    args = parser.parse_args()
    reference = ROOT / "QUICKREF.md"
    index = ROOT / "llms.txt"
    reference_text = reference.read_bytes()
    index_text = index.read_bytes()
    version = args.release or re.search(
        r'"Version"\s*->\s*"([^"]+)"',
        (ROOT / "PacletInfo.wl").read_text(encoding="utf-8"))[1]
    for path, data in ((reference, reference_text), (index, index_text)):
        if f"SNEG {version}" not in data.decode("utf-8"):
            raise SystemExit(f"Update {path.name} to SNEG {version} before publishing")

    body = render(reference_text)

    page = f"""<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>SNEG {version} quick reference | Second quantization in Mathematica</title>
  <meta name="description" content="Four runnable Wolfram Language recipes for fermionic operator algebra, Wick’s theorem, Hubbard model exact diagonalization, and Green’s functions with SNEG.">
  <link rel="canonical" href="https://nrgljubljana.ijs.si/sneg/quick-reference/">
  <link rel="alternate" type="text/plain" href="index.txt">
  <link rel="describedby" href="../llms.txt">
  <link rel="icon" href="/favicon.ico">
  <link rel="stylesheet" href="/assets/site.css">
</head>
<body>
<header>
  <nav aria-label="Breadcrumb"><a href="/">NRG Ljubljana</a> / <a href="/sneg/">SNEG</a></nav>
  <p><a href="index.txt">Plain-text quick reference</a> · <a href="/sneg/examples/">Worked examples</a></p>
</header>
<hr>
<main>
{body}
</main>
</body>
</html>
"""
    quickref = DESTINATION / "quick-reference"
    quickref.mkdir(parents=True, exist_ok=True)
    (quickref / "index.html").write_text(page, encoding="utf-8")
    (quickref / "index.txt").write_bytes(reference_text)
    (DESTINATION / "llms.txt").write_bytes(index_text)
    publications()
    print(f"Built the SNEG {version} quick reference and publication list in {DESTINATION}")


if __name__ == "__main__":
    main()
