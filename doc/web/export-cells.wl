(* Extract the saved teaching notebook cells without evaluating their inputs. *)
Begin["SnegWeb`"];

fail[message___] := (Print[message]; Exit[1]);

inputText[text_String] := text;
inputText[RowBox[parts_List]] := inputText[parts];
inputText[parts_List] := StringJoin[inputText /@ parts];
inputText[box_] := fail["Unsupported input box: ", InputForm[box]];

inline[text_String] := <|"text" -> text|>;
inline[Cell[BoxData[form_FormBox], "InlineFormula", ___]] := Module[{math},
  math = ExportString[Cell[BoxData[form]], "MathML"];
  If[!StringQ[math] || !StringStartsQ[math, "<math "], fail["MathML export failed: ", form]];
  <|"math" -> math|>];
inline[Cell[BoxData[StyleBox[text_String, "TI"]], "InlineFormula", ___]] := <|"code" -> text|>;
inline[box_] := fail["Unsupported inline content: ", InputForm[box]];

renderOutput[boxes_, label_, directory_, number_] := Module[{image, file, text},
  image = Rasterize[Cell[BoxData[boxes], "Output", CellMargins -> 0,
    ShowCellLabel -> False, Background -> White], "Image", ImageResolution -> 192];
  If[!ImageQ[image], fail["Rasterizing ", label, " failed in ", directory]];
  file = "output-" <> IntegerString[number] <> ".png";
  If[Export[FileNameJoin[{directory, file}], image] === $Failed,
    fail["PNG export failed in ", directory]];
  text = With[{b = boxes}, FrontEndExecute[ExportPacket[Cell[BoxData[b], "Output"], "PlainText"]]];
  If[!MatchQ[text, {_String, ___}] || StringTrim[First[text]] === "",
    fail["Exporting alternative text for ", label, " failed in ", directory]];
  <|"kind" -> "output", "label" -> label, "file" -> file,
    "size" -> ImageDimensions[image], "text" -> First[text]|>];

exportNotebook[file_, destination_] := Module[{nb, directory, cells, payload, output = 0, cell},
  nb = Get[file];
  If[!MatchQ[nb, Notebook[_List, ___]], fail["Not a teaching notebook: ", file]];
  directory = CreateDirectory[FileNameJoin[{destination, FileBaseName[file]}]];
  cells = Flatten[First[nb] /. Cell[CellGroupData[group_List, ___], ___] :> group];
  cell[Cell[text_String, style : ("Title" | "Subtitle" | "Subsubsection"), ___]] :=
    <|"kind" -> style, "text" -> text|>;
  cell[Cell[text_String, "Text", ___]] := <|"kind" -> "text", "parts" -> {inline[text]}|>;
  cell[Cell[TextData[parts_List], "Text", options___]] := <|"kind" -> "text",
    "parts" -> (inline /@ parts), "display" -> MemberQ[{options}, TextAlignment -> Center]|>;
  cell[Cell[BoxData[boxes_], "Input", ___]] := Module[{code, roundTrip},
    code = inputText[boxes];
    roundTrip = FrontEndExecute[FrontEnd`UndocumentedTestFEParserPacket[code, False]];
    If[!MatchQ[roundTrip, {BoxData[_], ___}] || roundTrip[[1, 1]] =!= boxes,
      fail["Copyable input failed to round-trip in ", file, ": ", code]];
    <|"kind" -> "input", "code" -> code|>];
  cell[Cell[BoxData[boxes_], "Output", options___]] :=
    renderOutput[boxes, CellLabel /. {options}, directory, ++output];
  cell[other_] := fail["Unsupported cell in ", file, ": ", InputForm[other]];
  payload = cell /@ cells;
  If[output == 0, fail["No saved outputs in ", file]];
  If[Export[FileNameJoin[{directory, "cells.json"}], payload, "RawJSON"] === $Failed,
    fail["Cell export failed for ", file]];
  Print[FileBaseName[file], ": ", output, " output screenshots"]];

args = If[$ScriptCommandLine === {},
  Drop[$CommandLine, First[FirstPosition[$CommandLine, "-script"]] + 1],
  Rest[$ScriptCommandLine]];
If[Length[args] =!= 2, fail["Usage: export-cells.wl NOTEBOOK_DIRECTORY OUTPUT_DIRECTORY"]];
files = FileNames["*.nb", First[args]];
If[files === {}, fail["No notebooks found in ", First[args]]];
UsingFrontEnd[Scan[exportNotebook[#, Last[args]] &, files]];
End[];
Exit[0];
