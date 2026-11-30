#!/usr/bin/env python3
"""Build the static SNEG examples directory for nrgljubljana.ijs.si."""

import argparse
from html import escape
import json
from pathlib import Path
import shutil
import subprocess
import tempfile


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
DESTINATION = ROOT / "build/sneg-web/examples"
BASE_URL = "https://nrgljubljana.ijs.si/sneg/examples/"

# Labels for the web index and search results. The notebook supplies the full
# calculation, including explanatory text, inputs, formulas, and saved outputs.
TOPICS = {
    "Fermion algebra and correlated electrons": (
        ("exchange", "wick-theorem", "Wick’s theorem for fermions in Mathematica",
         "Use second-quantized fermionic operators and Wick contractions to derive the direct Hartree and exchange Fock terms for a filled Fermi sea."),
        ("hubbard-dimer", "hubbard-dimer", "Hubbard dimer exact diagonalization in Mathematica",
         "Build the two-site Hubbard model, diagonalize the half-filled singlet sector, and derive the superexchange splitting."),
        ("atomic-propagator", "atomic-propagator", "Hubbard atom Green’s function in Mathematica",
         "Derive the two poles and thermal residues of the atomic Green’s function and compare with a Lehmann sum."),
        ("anderson", "anderson", "Singlet–triplet gap of an Anderson impurity",
         "Diagonalize a particle–hole symmetric impurity coupled to one bath level and check the weak-hybridization coefficient of the singlet–triplet splitting."),
        ("lehmann", "lehmann", "Lehmann representation of a two-site Green’s function",
         "Calculate the bonding and antibonding contributions to the off-diagonal Green’s function and check that their spectral weights sum to zero."),
    ),
    "Band structure and electron–phonon coupling": (
        ("ssh", "ssh", "SSH model Bloch Hamiltonian in Mathematica",
         "Fourier-transform the Su–Schrieffer–Heeger chain and track the intercell hopping phase in its two-band Bloch matrix."),
        ("graphene", "graphene", "Graphene tight-binding Hamiltonian and Dirac point",
         "Build the honeycomb-lattice Bloch Hamiltonian and show how the three nearest-neighbour hopping phases cancel at a Dirac point."),
        ("rashba", "rashba", "Rashba spin–orbit coupling in a tight-binding chain",
         "Construct the spin-dependent hopping matrix and check how the spin splitting transforms under momentum reversal."),
        ("holstein", "holstein", "Holstein electron–phonon coupling in momentum space",
         "Fourier-transform the Holstein interaction and check the electron recoil and momentum conservation for phonon emission."),
        ("lang-firsov", "lang-firsov", "Lang–Firsov transformation of a displaced oscillator",
         "Derive the oscillator relaxation energy and test convergence against a finite phonon basis."),
    ),
    "Superconductivity": (
        ("gap", "gap", "Finite-temperature BCS gap equation in Mathematica",
         "Calculate the anomalous contraction for the BCS Hamiltonian and use it in the self-consistent gap equation."),
        ("andreev", "andreev", "Singlet–doublet transition in a superconducting quantum dot",
         "Diagonalize the even and odd parity sectors of a superconducting impurity in the zero-bandwidth model."),
        ("kitaev", "kitaev", "Kitaev chain gap closings in Mathematica",
         "Build the Bogoliubov–de Gennes matrix of a spinless p-wave chain and identify the bulk gap closings at the phase boundaries."),
    ),
    "Quantum spins": (
        ("magnons", "magnons", "Antiferromagnetic spin waves in a staggered field",
         "Compare the bosonic Bogoliubov frequencies with the linear spin-wave dispersion of an antiferromagnet in a staggered field."),
        ("xxz", "xxz", "Jordan–Wigner transformation of the XXZ spin chain",
         "Map the open XXZ chain to spinless fermions and check equality of the spin and fermion spectra by exact diagonalization."),
    ),
}


def page(title, description, slug, content, *, example=False):
    canonical = BASE_URL + (slug + "/" if slug else "")
    assets = "../" if example else ""
    example_nav = ' / <a href="../">Worked examples</a>' if example else ""
    script = f'\n  <script src="{assets}copy.js" defer></script>' if example else ""
    return f"""<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>{escape(title)} | SNEG</title>
  <meta name="description" content="{escape(description)}">
  <link rel="canonical" href="{canonical}">
  <link rel="icon" href="/favicon.ico">
  <link rel="stylesheet" href="/assets/site.css">
  <link rel="stylesheet" href="{assets}examples.css">{script}
</head>
<body>
<header>
  <nav aria-label="Breadcrumb"><a href="/">NRG Ljubljana</a> / <a href="/sneg/">SNEG</a>{example_nav}</nav>
  <h1>{escape(title)}</h1>
  <p class="intro">{escape(description)}</p>
</header>
<hr>
<main>
{content}
</main>
<hr>
<footer>
  <p>Adapted from the <a href="/sneg/sneg-manual.pdf"><cite>Second Quantization with SNEG</cite></a> companion notebooks.
  SNEG documentation project · <a href="https://creativecommons.org/licenses/by/4.0/">CC BY 4.0</a></p>
</footer>
</body>
</html>
"""


def paragraph(cell):
    parts = []
    for part in cell["parts"]:
        if "math" in part:
            math = part["math"].replace("<math ", '<math display="block" ', 1) if cell.get("display") else part["math"]
            parts.append(f'<span class="equation">{math}</span>')
        elif "code" in part:
            parts.append(f'<code>{escape(part["code"])}</code>')
        else:
            parts.append(escape(part["text"]))
    style = ' class="display-equation"' if cell.get("display") else ""
    return f'<p{style}>{"".join(parts)}</p>'


def input_block(code):
    return (f'<div class="input-cell"><pre><code>{escape(code)}</code></pre>\n'
            '<button class="copy-code" type="button" hidden>Copy code</button>\n'
            '<span class="copy-status" role="status"></span></div>')


def output_block(cell):
    # The Wolfram front end rasterizes at 192 dpi for crisp 96 dpi web display.
    width, height = [(pixels + 1) // 2 for pixels in cell["size"]]
    alternative = escape(" ".join(cell["text"].split()).replace(r"\\[", r"\["))
    return (f'<figure class="output-cell"><figcaption>{escape(cell["label"])}</figcaption>\n'
            f'<img src="{cell["file"]}" width="{width}" height="{height}" '
            f'loading="lazy" alt="{alternative}"></figure>')


def example_page(cells, notebook):
    chapter = cells[1]["text"].split(" | ", 1)[1]
    parts = [f'<p><a href="{notebook}.nb" download>Download Mathematica notebook</a> · '
             f'<a href="/sneg/sneg-manual.pdf">Manual, {escape(chapter.lower())}</a></p>']
    for cell in cells[2:]:
        kind = cell["kind"]
        if kind == "text":
            if cell["parts"][0].get("text", "").startswith("Source: Second Quantization with SNEG"):
                continue  # The footer carries the notebook attribution and license.
            parts.append(paragraph(cell))
        elif kind == "input":
            parts.append(input_block(cell["code"]))
        elif kind == "output":
            parts.append(output_block(cell))
        elif kind == "Subsubsection":
            parts.append(f'<h2>{escape(cell["text"])}</h2>')
        else:
            raise ValueError(f"Unexpected {kind} cell in {notebook}.nb")
    return "\n".join(parts)


def render(extracted, notebooks, site):
    sections = ['<p><a href="/sneg/#download">Install SNEG 2.2</a> to evaluate the code in a fresh Mathematica kernel.</p>']
    for topic, examples in TOPICS.items():
        sections.append(f'<section><h2>{escape(topic)}</h2>\n<dl class="example-list">')
        for notebook, slug, title, description in examples:
            source = extracted / notebook
            target = site / slug
            target.mkdir()
            cells = json.loads((source / "cells.json").read_text(encoding="utf-8"))
            content = example_page(cells, notebook)
            (target / "index.html").write_text(page(title, description, slug, content, example=True), encoding="utf-8")
            for image in source.glob("*.png"):
                shutil.copyfile(image, target / image.name)
            shutil.copyfile(notebooks / f"{notebook}.nb", target / f"{notebook}.nb")
            sections.append(f'<dt><a href="{slug}/">{escape(title)}</a></dt>\n<dd>{escape(description)}</dd>')
        sections.append("</dl></section>")
    (site / "index.html").write_text(page(
        "Worked examples in second quantization",
        "Fifteen Mathematica examples with Wolfram Language code and evaluated outputs, from Wick’s theorem and exact diagonalization to superconductivity and quantum spin chains.",
        "", "\n".join(sections)), encoding="utf-8")
    for asset in ("examples.css", "copy.js"):
        shutil.copyfile(HERE / asset, site / asset)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--notebooks", type=Path, default=ROOT / "doc/notebooks")
    parser.add_argument("--kernel", help="Path to WolframKernel when running without wolframscript")
    args = parser.parse_args()
    notebooks = args.notebooks.resolve()
    expected = {row[0] for examples in TOPICS.values() for row in examples}
    if {path.stem for path in notebooks.glob("*.nb")} != expected:
        parser.error(f"Expected the 15 SNEG teaching notebooks in {notebooks}")

    DESTINATION.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=".export-", dir=DESTINATION.parent) as temporary:
        work = Path(temporary)
        extracted, site = work / "cells", work / "examples"
        extracted.mkdir()
        site.mkdir()
        command = [args.kernel, "-noinit", "-noprompt", "-script"] if args.kernel else ["wolframscript", "-file"]
        subprocess.run([*command, str(HERE / "export-cells.wl"), str(notebooks), str(extracted)], check=True)
        render(extracted, notebooks, site)
        previous = work / "previous"
        if DESTINATION.exists():
            DESTINATION.rename(previous)
        try:
            site.rename(DESTINATION)
        except OSError:
            if previous.exists():
                previous.rename(DESTINATION)
            raise
    print(f"Built {len(expected)} notebook pages and their index in {DESTINATION}")


if __name__ == "__main__":
    main()
