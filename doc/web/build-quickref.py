#!/usr/bin/env python3
"""Build the SNEG quick reference for publication under /sneg/."""

from pathlib import Path
import re
import subprocess


ROOT = Path(__file__).resolve().parents[2]
DESTINATION = ROOT / "build/sneg-quickref"


def main():
    reference = ROOT / "QUICKREF.md"
    index = ROOT / "llms.txt"
    reference_text = reference.read_bytes()
    index_text = index.read_bytes()
    version = re.search(r'"Version"\s*->\s*"([^"]+)"',
                        (ROOT / "PacletInfo.wl").read_text(encoding="utf-8"))[1]
    for path, data in ((reference, reference_text), (index, index_text)):
        if f"SNEG {version}" not in data.decode("utf-8"):
            raise SystemExit(f"Update {path.name} to SNEG {version} before publishing")

    html = subprocess.run(
        ["pandoc", "--from=gfm+tex_math_dollars", "--to=html5",
         "--math-method=mathml", "--syntax-highlighting=none"],
        input=reference_text, capture_output=True, check=False,
    )
    if html.returncode:
        raise SystemExit(html.stderr.decode("utf-8"))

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
{html.stdout.decode('utf-8').rstrip()}
</main>
</body>
</html>
"""
    quickref = DESTINATION / "quick-reference"
    quickref.mkdir(parents=True, exist_ok=True)
    (quickref / "index.html").write_text(page, encoding="utf-8")
    (quickref / "index.txt").write_bytes(reference_text)
    (DESTINATION / "llms.txt").write_bytes(index_text)
    print(f"Built the SNEG {version} quick reference in {DESTINATION}")


if __name__ == "__main__":
    main()
