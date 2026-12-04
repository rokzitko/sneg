(* Build the example notebooks from their Markdown sources.

     wolframscript -file examples/build-examples.wl [tests] [force] [check] [name ...]

   Run from the repository root. With "tests", the notebooks of the tests
   directory (tests/src, tests/cache) are processed instead of the examples;
   they consist of comparisons that are expected to give True.

   Each examples/src/<name>.md consists of a title line "# ...", text, and
   code blocks ```wl ... ```. The code blocks are evaluated in order in one
   fresh kernel with the checkout's sneg.m (doc/tools/run-examples.wl) if the
   cache examples/cache/<name>.wl is missing or its code differs from the
   source; "force" re-evaluates. The notebook examples/<name>.nb is assembled
   from the source and the cached outputs. Messages issued by an example are
   reported and stored with its outputs.

   "check" evaluates the sources in temporary caches, compares the results
   with the committed caches, and writes nothing; the exit status is 1 if a
   source fails or an output differs. A built notebook can also be checked
   with wolframscript -file doc/manual/test-notebook.wl examples/<name>.nb. *)

dir = DirectoryName[$InputFileName];
Get[FileNameJoin[{ParentDirectory[dir], "doc", "tools", "SnegDoc.wl"}]];
args = Rest[$ScriptCommandLine];
force = MemberQ[args, "force"];
check = MemberQ[args, "check"];
If[MemberQ[args, "tests"], dir = FileNameJoin[{ParentDirectory[dir], "tests"}]];
only = DeleteCases[args, "force" | "check" | "tests"];

pages = Map[<|"Name" -> FileBaseName[#], "File" -> #,
    "Cache" -> FileNameJoin[{dir, "cache", FileBaseName[#] <> ".wl"}]|> &,
  FileNames["*.md", FileNameJoin[{dir, "src"}]]];
If[Complement[only, Lookup[pages, "Name"]] =!= {},
  Print["Unknown example: ", Complement[only, Lookup[pages, "Name"]]]; Exit[2]];
If[only =!= {}, pages = Select[pages, MemberQ[only, #["Name"]] &]];

blocksOf[p_] := SnegDoc`ExampleBlocks[SnegDoc`ParseDocFile[p["File"]]];
cached[file_] := If[FileExistsQ[file], Get[file]["Results"], None];
codeOf[r_] := If[r === None, None, Lookup[#, {"Code", "Reset"}] & /@ r];

If[check,
  tmp = CreateDirectory[];
  jobs = Map[Append[#, "Cache" -> FileNameJoin[{tmp, #["Name"] <> ".wl"}]] &, pages];
  ok = SnegDoc`RunExamples[jobs];
  bad = Select[Range[Length[pages]], cached[jobs[[#]]["Cache"]] =!= cached[pages[[#]]["Cache"]] &];
  Scan[Print["FAILED: ", pages[[#]]["Name"], ": outputs differ from the cache"] &, bad];
  DeleteDirectory[tmp, DeleteContents -> True];
  Print["Examples: ", Length[pages], " Failures: ", Length[bad]];
  Exit[If[ok && bad === {}, 0, 1]]];

stale = Select[pages, force || codeOf[cached[#["Cache"]]] =!= blocksOf[#] &];
If[stale =!= {},
  Print["Evaluating examples: ", #["Name"] & /@ stale];
  If[!SnegDoc`RunExamples[stale], Exit[1]]];

UsingFrontEnd[Scan[Function[p, Module[{nb},
  nb = Catch[Check[SnegDoc`ExampleNotebook[SnegDoc`ParseDocFile[p["File"]], cached[p["Cache"]]], $Failed],
    SnegDoc`DocError];
  If[!MatchQ[nb, _Notebook], Print["Failed: ", p["Name"], ": ", nb]; Exit[1]];
  Block[{$CharacterEncoding = "ASCII", $ContextPath = {"System`"}, $Context = "Global`"},
    Put[nb, FileNameJoin[{dir, p["Name"] <> ".nb"}]]]]], pages]];
Print["Wrote ", Length[pages], " notebooks to ", dir];
