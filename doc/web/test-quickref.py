#!/usr/bin/env python3
"""Check the published quick-reference recipes against a release paclet."""

import argparse
import json
from pathlib import Path
import re
import subprocess
from tempfile import TemporaryDirectory


ROOT = Path(__file__).resolve().parents[2]
EXPECTED = (
    ("Fermionic anticommutators and normal ordering", "{{{1, 0}, {0, 1}}, 1}"),
    ("Wick’s theorem for a filled Fermi sea", "{1, -1}"),
    ("Exact diagonalization of the Hubbard dimer", "{{4, 4}, 2 - 2 Sqrt[2]}"),
    ("Retarded Green’s function of the Hubbard atom", "0"),
)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("paclet", type=Path)
    parser.add_argument("--kernel", default="WolframKernel")
    args = parser.parse_args()
    archive = args.paclet.resolve(strict=True)
    quickref = (ROOT / "QUICKREF.md").read_text(encoding="utf-8")
    version = re.search(r'\*\*SNEG ([0-9.]+)\*\*', quickref)[1]
    recipes = dict(re.findall(r"^### ([^\n]+)\n\n```wl\n(.*?)\n```$", quickref, re.M | re.S))
    if recipes.keys() != {title for title, _ in EXPECTED}:
        raise SystemExit("The quick reference must contain the four checked recipes")

    with TemporaryDirectory(prefix="sneg-quickref-") as temporary:
        directory = Path(temporary).resolve()
        pacletbase = directory / "paclets"
        pacletbase.mkdir()
        command = [args.kernel, "-noinit", "-noprompt", "-pacletbase", str(pacletbase), "-script"]

        def run(script):
            path = directory / "check.wl"
            path.write_text(script, encoding="utf-8")
            subprocess.run([*command, str(path)], check=True, timeout=90)

        run(f"""If[ExpandFileName[$UserBasePacletsDirectory] =!= {json.dumps(str(pacletbase))}, Exit[1]];
paclet = Check[PacletInstall[File[{json.dumps(str(archive))}], UpdatePacletSites -> False], $Failed];
If[!MatchQ[paclet, _PacletObject] || paclet["Name"] =!= "SNEG" ||
  paclet["Version"] =!= {json.dumps(version)}, Print[paclet]; Exit[1]];
Exit[0];
""")
        for title, expected in EXPECTED:
            run(f"""Needs["sneg`"];
If[$SnegVersion =!= {json.dumps(version)}, Print[$SnegVersion]; Exit[1]];
actual = Check[ToExpression[{json.dumps(recipes[title])}], $Failed];
Print[InputForm[actual]];
If[!TrueQ[FullSimplify[actual == {expected}]], Exit[1]];
Exit[0];
""")
            print(f"Passed: {title}", flush=True)


if __name__ == "__main__":
    main()
