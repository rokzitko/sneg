repoRoot = DirectoryName[ExpandFileName[$InputFileName]];
buildDirectory = FileNameJoin[{repoRoot, "build"}];

fail[message_] := (
  Print["ERROR: ", message];
  Exit[1]
);

(* "notests" skips the regression suites, e.g. for a documentation-only rebuild. *)
runTests = !MemberQ[Rest[$ScriptCommandLine], "notests"];
publisher = Replace[DeleteCases[Rest[$ScriptCommandLine], "notests"], {
  {} -> None,
  {"publisher", id_String} /; StringMatchQ[id, RegularExpression["[A-Za-z][A-Za-z0-9]*"]] :> id,
  _ :> fail["Usage: wolframscript -file build-paclet.m [notests] [publisher PublisherID]"]
}];
repositoryBuild = StringQ[publisher];
outputDirectory = If[repositoryBuild, FileNameJoin[{buildDirectory, "wolfram", publisher}], buildDirectory];

paclet = Get[FileNameJoin[{repoRoot, "PacletInfo.wl"}]];
baseName = paclet["Name"];
pacletName = If[repositoryBuild, publisher <> "/" <> baseName, baseName];
pacletVersion = paclet["Version"];
packageVersions = StringCases[
  Import[FileNameJoin[{repoRoot, "sneg.m"}], "Text"],
  RegularExpression[
    "snegidstring\\s*=\\s*\"sneg\\.m\\s+([0-9]+(?:\\.[0-9]+)+)"
  ] -> "$1"
];

If[Length[packageVersions] =!= 1,
  fail["Could not determine the package version from sneg.m"]
];
packageVersion = First[packageVersions];

If[pacletVersion =!= packageVersion,
  fail[
    "Paclet version " <> pacletVersion <>
    " does not match package version " <> packageVersion
  ]
];

(* Regression suites. A paclet is not built from a tree with failing tests.
   Both suites load sneg.m relative to the repository root. *)
If[runTests,
  Scan[Function[suite,
    Print["Running ", suite, " ..."];
    tests = RunProcess[{"wolframscript", "-file", suite}, ProcessDirectory -> repoRoot];
    If[tests["ExitCode"] =!= 0,
      Print[tests["StandardOutput"]];
      Print[tests["StandardError"]];
      fail["Regression suite " <> suite <> " failed"]
    ];
    Print[StringRiffle[StringCases[tests["StandardOutput"],
      RegularExpression["(?m)^Passed: .*$"]], "\n"]]],
    {"test-sneg.m", FileNameJoin[{"examples", "test-diagonalize.m"}]}],
  Print["Regression suites skipped (notests)."]
];

(* Documentation source notebooks from doc/src (examples cached in doc/cache). *)
docs = RunProcess[{"wolframscript", "-file", FileNameJoin[{repoRoot, "doc", "build-docs.wl"}], "nobuild"}];
Print[StringTrim[docs["StandardOutput"]]];
If[docs["ExitCode"] =!= 0,
  Print[docs["StandardError"]];
  fail["Generating the documentation notebooks failed"]
];

(* Stage the paclet: package files and documentation sources. PacletBuild
   turns the documentation sources into help pages. *)
stageDirectory = FileNameJoin[{outputDirectory, "stage", baseName}];
If[DirectoryQ[stageDirectory], DeleteDirectory[stageDirectory, DeleteContents -> True]];
CreateDirectory[stageDirectory, CreateIntermediateDirectories -> True];
Scan[CopyFile[FileNameJoin[{repoRoot, #}], FileNameJoin[{stageDirectory, #}]] &,
  {"PacletInfo.wl", "sneg.m", "LICENSE", "README.md"}];
CreateDirectory[FileNameJoin[{stageDirectory, "doc"}]];
CopyFile[FileNameJoin[{repoRoot, "doc", "LICENSE.txt"}],
  FileNameJoin[{stageDirectory, "doc", "LICENSE.txt"}]];
CopyDirectory[FileNameJoin[{repoRoot, "Kernel"}], FileNameJoin[{stageDirectory, "Kernel"}]];
CopyDirectory[FileNameJoin[{buildDirectory, "docsrc", "SNEG", "Documentation"}],
  FileNameJoin[{stageDirectory, "Documentation"}]];

If[repositoryBuild,
  publisherContext = publisher <> "`" <> baseName <> "`";
  metadata = First[paclet];
  metadata["Name"] = pacletName;
  metadata["PublisherID"] = publisher;
  metadata["PrimaryContext"] = publisherContext;
  metadata["Extensions"] = Replace[metadata["Extensions"],
    Rule["Context", {"Sneg`", "sneg`"}] :> Rule["Context", {publisherContext}], {2}];
  Put[PacletObject[metadata], FileNameJoin[{stageDirectory, "PacletInfo.wl"}]];

  packagePath = FileNameJoin[{stageDirectory, "sneg.m"}];
  packageText = StringTrim[Import[packagePath, "Text", CharacterEncoding -> "UTF-8"]];
  legacyLoader = "(* Backward-compatible lowercase loader context. *)\n" <>
    "BeginPackage[\"sneg`\", {\"Sneg`\"}];\nEndPackage[];";
  If[!StringEndsQ[packageText, legacyLoader], fail["The legacy loader at the end of sneg.m changed"]];
  contextRules = {"Sneg`" -> publisherContext, "sneg`" -> publisherContext,
    "SNEG/" -> pacletName <> "/"};
  Export[packagePath, StringReplace[StringDrop[packageText, -StringLength[legacyLoader]], contextRules],
    "Text", CharacterEncoding -> "UTF-8"];

  (* Documentation source notebooks contain the paclet name, URI, and load context. *)
  notebookRules = Join[contextRules, {
    "Cell[\"SNEG\", \"Categorization\"," -> "Cell[\"" <> pacletName <> "\", \"Categorization\",",
    "\"Paclet\" -> \"SNEG\"" -> "\"Paclet\" -> \"" <> pacletName <> "\""
  }];
  Scan[Function[file,
    Export[file, StringReplace[Import[file, "Text", CharacterEncoding -> "UTF-8"], notebookRules],
      "Text", CharacterEncoding -> "UTF-8"]],
    FileNames["*.nb", FileNameJoin[{stageDirectory, "Documentation"}], Infinity]];

  readmePath = FileNameJoin[{stageDirectory, "README.md"}];
  Export[readmePath,
    "This archive uses `Needs[\"" <> publisherContext <> "\"]`. " <>
      "The installation instructions below refer to the GitHub distribution.\n\n" <>
      Import[readmePath, "Text", CharacterEncoding -> "UTF-8"],
    "Text", CharacterEncoding -> "UTF-8"];
];

Needs["PacletTools`"];
result = PacletBuild[stageDirectory, outputDirectory];
If[!MatchQ[result, _Success],
  Print[result];
  fail["PacletBuild failed"]
];

archive = result["PacletArchive"];
(* A successful PacletBuild can still package an incomplete set of pages.
   Compare the archive itself, including its search index, to the sources. *)
members = Import[archive, {"ZIP", "FileNames"}];
If[!VectorQ[members, StringQ], fail["Cannot read the paclet archive"]];
relativeMembers = StringReplace[members, RegularExpression["^[^/]+/"] -> ""];
prefix = "Documentation/English/";
expected = Flatten[Map[Function[k,
  (prefix <> Last[k] <> "/" <> FileBaseName[#] <> ".nb" &) /@
    FileNames["*.md", FileNameJoin[{repoRoot, "doc", "src", First[k]}]]],
  {{"ref", "ReferencePages/Symbols"}, {"guide", "Guides"}, {"tutorial", "Tutorials"}}]];
missing = Complement[expected, relativeMembers];
If[missing =!= {}, fail["Missing help notebooks: " <> StringRiffle[missing, ", "]]];
If[!AnyTrue[relativeMembers, StringStartsQ[#, prefix <> "SearchIndex/"] &],
  fail["Missing documentation search index"]];
If[!MemberQ[relativeMembers, "doc/LICENSE.txt"],
  fail["Missing CC BY 4.0 documentation license"]];
Print["Verified ", Length[expected], " help notebooks in the archive."];
Print["Built ", archive];
If[!repositoryBuild,
  stableArchive = FileNameJoin[{buildDirectory, baseName <> ".paclet"}];
  CopyFile[archive, stableArchive, OverwriteTarget -> True];
  Print["Built ", stableArchive];
];
