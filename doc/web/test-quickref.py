#!/usr/bin/env python3
"""Check the published quick-reference recipes against a release paclet."""

import argparse
import json
import os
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

    kernel = [args.kernel, "-noinit", "-noprompt"]
    # An activated kernel may keep its password file in the normal user base.
    # Keep that license when the checks use a temporary user base.
    password_file = subprocess.run(
        [*kernel, "-run",
         'WriteString["stdout", If[StringQ[$PasswordFile], $PasswordFile, ""]]; Exit[0]'],
        check=True, capture_output=True, text=True, timeout=90,
    ).stdout
    if password_file and Path(password_file).is_file():
        kernel += ["-pwfile", password_file]

    with TemporaryDirectory(prefix="sneg-quickref-") as temporary:
        directory = Path(temporary).resolve()
        userbase = directory / "user"
        pacletbase = directory / "paclets"
        userbase.mkdir()
        pacletbase.mkdir()
        # Mathematica and Wolfram use different names for the user base.
        env = dict(os.environ, MATHEMATICA_USERBASE=str(userbase), WOLFRAM_USERBASE=str(userbase))
        command = [*kernel, "-pacletbase", str(pacletbase), "-script"]
        isolated_paclet = """pacletPath = FileNameSplit[ExpandFileName[$UserBasePacletsDirectory]];
fromTemporaryPaclets[location_] := StringQ[location] &&
  Take[FileNameSplit[ExpandFileName[location]], UpTo[Length[pacletPath]]] === pacletPath;
"""

        def run(script):
            path = directory / "check.wl"
            path.write_text(isolated_paclet + script, encoding="utf-8")
            subprocess.run([*command, str(path)], check=True, env=env, timeout=90)

        run(f"""If[ExpandFileName[$UserBaseDirectory] =!= {json.dumps(str(userbase), ensure_ascii=False)} ||
  ExpandFileName[$UserBasePacletsDirectory] =!= {json.dumps(str(pacletbase), ensure_ascii=False)},
  Print["The kernel did not use the temporary user and paclet directories."]; Exit[1]];
If[PacletFind["SNEG"] =!= {{}},
  Print["Another SNEG paclet is visible before the test installation."]; Exit[1]];
paclet = Check[PacletInstall[File[{json.dumps(str(archive), ensure_ascii=False)}], UpdatePacletSites -> False], $Failed];
If[!MatchQ[paclet, _PacletObject] || paclet["Name"] =!= "SNEG" ||
  paclet["Version"] =!= {json.dumps(version)} || !fromTemporaryPaclets[paclet["Location"]],
  Print[paclet]; Exit[1]];
Exit[0];
""")
        for title, expected in EXPECTED:
            run(f"""If[!fromTemporaryPaclets[FindFile["sneg`"]],
  Print["The SNEG loader did not resolve to the temporary installation."]; Exit[1]];
Needs["sneg`"];
If[$SnegVersion =!= {json.dumps(version)}, Print[$SnegVersion]; Exit[1]];
actual = Check[ToExpression[{json.dumps(recipes[title])}], $Failed];
Print[InputForm[actual]];
If[!TrueQ[FullSimplify[actual == {expected}]], Exit[1]];
Exit[0];
""")
            print(f"Passed: {title}", flush=True)


if __name__ == "__main__":
    main()
