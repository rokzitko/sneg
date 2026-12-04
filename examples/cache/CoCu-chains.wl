<|"Source" -> "CoCu-chains.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegfermionoperators[c];\nsnegrealconstants[tCoCu\
, tCuCu, \\[Epsilon]Co, \\[Epsilon]Cu];\nparams = {\\[Epsilon]Co -> -0.9, \
\\[Epsilon]Cu -> -1.9, tCoCu -> -0.2, tCuCu -> -0.2};", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "diag[] := Module[{},\n   ops = Table[c[CR, i, UP], {i, \
len}];\n   Print[H];\n   matrix = matrixrepresentationop[H, ops, ops];\n   \
Print @ MatrixForm[matrix];\n   matrix = matrix /. params;\n   mysort[eig_] \
:= Transpose @ Reverse @ Sort @ Transpose[eig];\n   {val, vec} = mysort @ \
Eigensystem[matrix];\n   Print[val];\n   ];\nplot[] := \
ListLinePlot[{vec[[1]]^2, vec[[2]]^2, vec[[3]]^2},\n   PlotStyle -> \
{{Thickness[0.01], Black}, RGBColor[0.75, 0, 0], RGBColor[0.5, 0, 0]},\n   \
PlotRange -> All];", "Reset" -> False, "InLabel" -> "In[4]:=", 
    "Cells" -> {}|>, <|"Code" -> "len = 7;\nH = \\[Epsilon]Co number[c[1], \
UP] + \\[Epsilon]Cu Sum[number[c[i], UP], {i, 2, len}];\nH = H + tCoCu \
hop[c[1], c[2], UP] + tCuCu Sum[hop[c[i], c[i + 1], UP], {i, 2, len - \
1}];\ndiag[];\nplot[]", "Reset" -> False, "InLabel" -> "In[6]:=", 
    "Cells" -> {{"Print", TemplateBox[
        {RowBox[{RowBox[{"\[Epsilon]Co", " ", RowBox[{TagBox[StyleBox[
                 TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
           RowBox[{"tCoCu", " ", RowBox[{"(", RowBox[{RowBox[
                  {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"2", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}], "+", RowBox[{"tCuCu", " ", RowBox[{"(", RowBox[
                {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"3", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"3", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"2", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"3", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"4", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"4", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"3", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"4", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"5", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"5", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"4", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"5", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"6", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"6", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"5", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"6", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"7", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"7", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"6", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}], "+", RowBox[{"\[Epsilon]Cu", " ", 
             RowBox[{"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                      {"c", RowBox[{"2", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"3", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"3", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"4", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"4", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"5", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"5", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"6", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"6", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"7", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"7", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}]}]}, "RowDefault"]}, 
      {"Print", TemplateBox[{TagBox[RowBox[{"(", "\[NoBreak]", 
            GridBox[{{"\[Epsilon]Co", "tCoCu", "0", "0", "0", "0", "0"}, 
              {"tCoCu", "\[Epsilon]Cu", "tCuCu", "0", "0", "0", "0"}, 
              {"0", "tCuCu", "\[Epsilon]Cu", "tCuCu", "0", "0", "0"}, 
              {"0", "0", "tCuCu", "\[Epsilon]Cu", "tCuCu", "0", "0"}, 
              {"0", "0", "0", "tCuCu", "\[Epsilon]Cu", "tCuCu", "0"}, 
              {"0", "0", "0", "0", "tCuCu", "\[Epsilon]Cu", "tCuCu"}, 
              {"0", "0", "0", "0", "0", "tCuCu", "\[Epsilon]Cu"}}, 
             RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
              Baseline, ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
          Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, "RowDefault"]}, 
      {"Print", TemplateBox[
        {RowBox[{"{", RowBox[{RowBox[{"-", "0.8600000001509953`"}], ",", 
             RowBox[{"-", "1.5423492255130333`"}], ",", 
             RowBox[{"-", "1.658702055733233`"}], ",", 
             RowBox[{"-", "1.8222443979820004`"}], ",", 
             RowBox[{"-", "1.9991469525043768`"}], ",", 
             RowBox[{"-", "2.15540911116275`"}], ",", 
             RowBox[{"-", "2.262148256953614`"}]}], "}"}]}, "RowDefault"]}, 
      {"Output", GraphicsBox[{{}, InterpretationBox[
          {TagBox[{{{}, {}, TagBox[{Hue[0.67, 0.6, 0.6], Directive[
                 PointSize[NCache[7/360, 0.019444444444444445]], 
                 AbsoluteThickness[2], Thickness[0.01], GrayLevel[0]], 
                LineBox[{{1., 0.9600000019377684}, {2., 0.03839999978760029}, 
                 {3., 0.001535999689997314}, {4., 0.00006143968562973245}, 
                 {5., 2.457285446123253*^-6}, {6., 9.798967924206789*^-8}, 
                 {7., 3.6238786712470705*^-9}}]}, Annotation[#1, 
                 "Charting`Private`Tag#1"] & ], TagBox[{
                Hue[0.9060679774997897, 0.6, 0.6], Directive[PointSize[
                  NCache[7/360, 0.019444444444444445]], AbsoluteThickness[2], 
                 RGBColor[0.75, 0, 0]], LineBox[{{1., 0.003459309851133768}, 
                 {2., 0.03568386452853585}, {3., 0.15730754539838615}, {4., 
                 0.2707701494292464}, {5., 0.28505786576982195}, {6., 
                 0.18870983007960862}, {7., 0.05901143494326718}}]}, 
               Annotation[#1, "Charting`Private`Tag#2"] & ], 
              TagBox[{Hue[0.1421359549995791, 0.6, 0.6], Directive[
                 PointSize[NCache[7/360, 0.019444444444444445]], 
                 AbsoluteThickness[2], RGBColor[0.5, 0, 0]], LineBox[{{1., 
                 0.00923506350167659}, {2., 0.13289921519904635}, {3., 
                 0.28722013270830415}, {4., 0.07954636606152932}, {5., 
                 0.038279423688478066}, {6., 0.2684181937505639}, {7., 
                 0.18440160509040154}}]}, Annotation[#1, 
                 "Charting`Private`Tag#3"] & ]}}, {"WolframDynamicHighlight", 
             <|"Label" -> {"XYLabel"}, "Ball" -> {"InterpolatedBall"}|>}], 
           StyleBox[DynamicBox[(Charting`HighlightActionBox[
                "DynamicHighlight", {}, #HighlightElements, #LayoutOptions, 
                #Meta, Charting`HighlightActionFunction["DynamicHighlight", 
                 {{{}, {}, Annotation[{Hue[0.67, 0.6, 0.6], Directive[
                      PointSize[7/360], AbsoluteThickness[2], Thickness[
                       0.01], GrayLevel[0]], Line[{{1., 0.9600000019377684}, 
                      {2., 0.03839999978760029}, {3., 0.001535999689997314}, 
                      {4., 0.00006143968562973245}, {5., 
                      2.457285446123253*^-6}, {6., 9.798967924206789*^-8}, 
                      {7., 3.6238786712470705*^-9}}]}, 
                    "Charting`Private`Tag#1"], Annotation[
                    {Hue[0.9060679774997897, 0.6, 0.6], Directive[PointSize[
                       7/360], AbsoluteThickness[2], RGBColor[0.75, 0, 0]], 
                     Line[{{1., 0.003459309851133768}, {2., 
                      0.03568386452853585}, {3., 0.15730754539838615}, {4., 
                      0.2707701494292464}, {5., 0.28505786576982195}, {6., 
                      0.18870983007960862}, {7., 0.05901143494326718}}]}, 
                    "Charting`Private`Tag#2"], Annotation[
                    {Hue[0.1421359549995791, 0.6, 0.6], Directive[PointSize[
                       7/360], AbsoluteThickness[2], RGBColor[0.5, 0, 0]], 
                     Line[{{1., 0.00923506350167659}, {2., 
                      0.13289921519904635}, {3., 0.28722013270830415}, {4., 
                      0.07954636606152932}, {5., 0.038279423688478066}, {6., 
                      0.2684181937505639}, {7., 0.18440160509040154}}]}, 
                    "Charting`Private`Tag#3"]}}, <|"HighlightElements" -> 
                   <|"Label" -> {"XYLabel"}, "Ball" -> 
                     {"InterpolatedBall"}|>, "LayoutOptions" -> 
                   <|"PanelPlotLayout" -> <||>, "PlotRange" -> 
                     {{0.8750000000000022, 7.}, {0, 0.9600000019377684}}, 
                    "Frame" -> {{False, False}, {False, False}}, 
                    "AxesOrigin" -> {0.8750000000000022, 0}, "ImageSize" -> 
                     {360, 360/GoldenRatio}, "Axes" -> {True, True}, 
                    "LabelStyle" -> {}, "AspectRatio" -> GoldenRatio^(-1), 
                    "DefaultStyle" -> {Directive[PointSize[7/360], 
                       AbsoluteThickness[2], RGBColor[0.5, 0, 0]], Directive[
                       PointSize[7/360], AbsoluteThickness[2], RGBColor[0.75, 
                        0, 0]], Directive[PointSize[7/360], AbsoluteThickness[
                        2], Thickness[0.01], GrayLevel[0]]}, 
                    "HighlightLabelingFunctions" -> 
                     <|"CoordinatesToolOptions" -> ({Identity[#1[[1]]], 
                         Identity[#1[[2]]]} & ), "ScalingFunctions" -> 
                       {{Identity, Identity}, {Identity, Identity}}|>, 
                    "Primitives" -> {}, "GCFlag" -> False|>, "Meta" -> 
                   <|"DefaultHighlight" -> {"Dynamic", None}, "Index" -> {}, 
                    "Function" -> ListLinePlot, "GroupHighlight" -> 
                     False|>|>]] & )[<|"HighlightElements" -> 
                <|"Label" -> {"XYLabel"}, "Ball" -> {"InterpolatedBall"}|>, 
               "LayoutOptions" -> <|"PanelPlotLayout" -> <||>, "PlotRange" -> 
                  {{0.8750000000000022, 7.}, {0, 0.9600000019377684}}, 
                 "Frame" -> {{False, False}, {False, False}}, "AxesOrigin" -> 
                  {0.8750000000000022, 0}, "ImageSize" -> {360, 
                   360/GoldenRatio}, "Axes" -> {True, True}, "LabelStyle" -> 
                  {}, "AspectRatio" -> GoldenRatio^(-1), "DefaultStyle" -> 
                  {Directive[PointSize[7/360], AbsoluteThickness[2], 
                    RGBColor[0.5, 0, 0]], Directive[PointSize[7/360], 
                    AbsoluteThickness[2], RGBColor[0.75, 0, 0]], Directive[
                    PointSize[7/360], AbsoluteThickness[2], Thickness[0.01], 
                    GrayLevel[0]]}, "HighlightLabelingFunctions" -> 
                  <|"CoordinatesToolOptions" -> ({Identity[#1[[1]]], 
                      Identity[#1[[2]]]} & ), "ScalingFunctions" -> 
                    {{Identity, Identity}, {Identity, Identity}}|>, 
                 "Primitives" -> {}, "GCFlag" -> False|>, "Meta" -> 
                <|"DefaultHighlight" -> {"Dynamic", None}, "Index" -> {}, 
                 "Function" -> ListLinePlot, "GroupHighlight" -> False|>|>]], 
            Selectable -> False]}, Annotation[
           {{{}, {}, Annotation[{Hue[0.67, 0.6, 0.6], Directive[PointSize[
                 7/360], AbsoluteThickness[2], Thickness[0.01], GrayLevel[
                 0]], Line[{{1., 0.9600000019377684}, {2., 
                0.03839999978760029}, {3., 0.001535999689997314}, {4., 
                0.00006143968562973245}, {5., 2.457285446123253*^-6}, {6., 
                9.798967924206789*^-8}, {7., 3.6238786712470705*^-9}}]}, 
              "Charting`Private`Tag#1"], Annotation[{Hue[0.9060679774997897, 
                0.6, 0.6], Directive[PointSize[7/360], AbsoluteThickness[2], 
                RGBColor[0.75, 0, 0]], Line[{{1., 0.003459309851133768}, {2., 
                0.03568386452853585}, {3., 0.15730754539838615}, {4., 
                0.2707701494292464}, {5., 0.28505786576982195}, {6., 
                0.18870983007960862}, {7., 0.05901143494326718}}]}, 
              "Charting`Private`Tag#2"], Annotation[{Hue[0.1421359549995791, 
                0.6, 0.6], Directive[PointSize[7/360], AbsoluteThickness[2], 
                RGBColor[0.5, 0, 0]], Line[{{1., 0.00923506350167659}, {2., 
                0.13289921519904635}, {3., 0.28722013270830415}, {4., 
                0.07954636606152932}, {5., 0.038279423688478066}, {6., 
                0.2684181937505639}, {7., 0.18440160509040154}}]}, 
              "Charting`Private`Tag#3"]}}, <|"HighlightElements" -> 
             <|"Label" -> {"XYLabel"}, "Ball" -> {"InterpolatedBall"}|>, 
            "LayoutOptions" -> <|"PanelPlotLayout" -> <||>, "PlotRange" -> {
                {0.8750000000000022, 7.}, {0, 0.9600000019377684}}, 
              "Frame" -> {{False, False}, {False, False}}, "AxesOrigin" -> {
                0.8750000000000022, 0}, "ImageSize" -> {360, 
                360/GoldenRatio}, "Axes" -> {True, True}, "LabelStyle" -> {}, 
              "AspectRatio" -> GoldenRatio^(-1), "DefaultStyle" -> {
                Directive[PointSize[7/360], AbsoluteThickness[2], 
                 RGBColor[0.5, 0, 0]], Directive[PointSize[7/360], 
                 AbsoluteThickness[2], RGBColor[0.75, 0, 0]], Directive[
                 PointSize[7/360], AbsoluteThickness[2], Thickness[0.01], 
                 GrayLevel[0]]}, "HighlightLabelingFunctions" -> <|
                "CoordinatesToolOptions" -> ({Identity[#1[[1]]], Identity[
                    #1[[2]]]} & ), "ScalingFunctions" -> {{Identity, 
                   Identity}, {Identity, Identity}}|>, "Primitives" -> {}, 
              "GCFlag" -> False|>, "Meta" -> <|"DefaultHighlight" -> {
                "Dynamic", None}, "Index" -> {}, "Function" -> ListLinePlot, 
              "GroupHighlight" -> False|>|>, "DynamicHighlight"]], {{}, {}}}, 
        {DisplayFunction -> Identity, DisplayFunction -> Identity, 
         DisplayFunction -> Identity, AspectRatio -> NCache[GoldenRatio^(-1), 
           0.6180339887498948], Axes -> {True, True}, 
         AxesLabel -> {None, None}, AxesOrigin -> {0.8750000000000022, 0}, 
         DisplayFunction :> Identity, Frame -> {{False, False}, 
           {False, False}}, FrameLabel -> {{None, None}, {None, None}}, 
         FrameTicks -> {{Automatic, Automatic}, {Automatic, Automatic}}, 
         GridLines -> {None, None}, GridLinesStyle -> 
          Directive[GrayLevel[0.5, 0.4]], Method -> 
          {"AxisPadding" -> Scaled[0.02], "DefaultBoundaryStyle" -> 
            Automatic, "DefaultGraphicsInteraction" -> {"Version" -> 1.2, 
             "TrackMousePosition" -> {True, False}, "Effects" -> 
              {"Highlight" -> {"ratio" -> 2}, "HighlightPoint" -> 
                {"ratio" -> 2}, "Droplines" -> {"freeformCursorMode" -> True, 
                 "placement" -> {"x" -> "All", "y" -> "None"}}}}, 
           "DefaultMeshStyle" -> AbsolutePointSize[6], "DefaultPlotStyle" -> 
            {Directive[RGBColor[0.368417, 0.506779, 0.709798], 
              AbsoluteThickness[2]], Directive[RGBColor[0.880722, 0.611041, 
               0.142051], AbsoluteThickness[2]], Directive[RGBColor[0.560181, 
               0.691569, 0.194885], AbsoluteThickness[2]], 
             Directive[RGBColor[0.922526, 0.385626, 0.209179], 
              AbsoluteThickness[2]], Directive[RGBColor[0.528488, 0.470624, 
               0.701351], AbsoluteThickness[2]], Directive[RGBColor[0.772079, 
               0.431554, 0.102387], AbsoluteThickness[2]], 
             Directive[RGBColor[0.363898, 0.618501, 0.782349], 
              AbsoluteThickness[2]], Directive[RGBColor[1, 0.75, 0], 
              AbsoluteThickness[2]], Directive[RGBColor[0.647624, 0.37816, 
               0.614037], AbsoluteThickness[2]], Directive[RGBColor[0.571589, 
               0.586483, 0.], AbsoluteThickness[2]], Directive[
              RGBColor[0.915, 0.3325, 0.2125], AbsoluteThickness[2]], 
             Directive[RGBColor[0.40082222609352647, 0.5220066643438841, 
               0.85], AbsoluteThickness[2]], Directive[RGBColor[
               0.9728288904374106, 0.621644452187053, 0.07336199581899142], 
              AbsoluteThickness[2]], Directive[RGBColor[0.736782672705901, 
               0.358, 0.5030266573755369], AbsoluteThickness[2]], 
             Directive[RGBColor[0.28026441037696703, 0.715, 
               0.4292089322474965], AbsoluteThickness[2]]}, 
           "DomainPadding" -> Scaled[0.02], "RangePadding" -> Scaled[0.05], 
           "OptimizePlotMarkers" -> True, "IncludeHighlighting" -> 
            "CurrentSet", "HighlightStyle" -> Automatic, 
           "OptimizePlotMarkers" -> True, "CoordinatesToolOptions" -> 
            {"DisplayFunction" -> ({Identity[#1[[1]]], Identity[
                 #1[[2]]]} & ), "CopiedValueFunction" -> ({Identity[#1[[1]]], 
                Identity[#1[[2]]]} & )}}, PlotRange -> 
          {{0.8750000000000022, 7.}, {0, 0.9600000019377684}}, 
         PlotRangeClipping -> True, PlotRangePadding -> 
          {{Scaled[0.02], Scaled[0.02]}, {Scaled[0.02], Scaled[0.05]}}, 
         Ticks -> {Automatic, Automatic}}], "Out[10]="}}|>, 
   <|"Code" -> "len = 7;\nposCo = (len + 1)/2;\nH = \\[Epsilon]Co \
number[c[posCo], UP] + \\[Epsilon]Cu Sum[If[i != posCo, number[c[i], UP], 0], \
{i, 1, len}];\nH = H + tCoCu (hop[c[posCo], c[posCo + 1], UP] + hop[c[posCo], \
c[posCo - 1], UP]) +\n   tCuCu Sum[If[i != (posCo - 1) && i != posCo, \
hop[c[i], c[i + 1], UP], 0], {i, 1, len - 1}];\ndiag[];\nplot[]", 
    "Reset" -> False, "InLabel" -> "In[11]:=", 
    "Cells" -> {{"Print", TemplateBox[
        {RowBox[{RowBox[{"\[Epsilon]Co", " ", RowBox[{TagBox[StyleBox[
                 TemplateBox[{"c", RowBox[{"4", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"4", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
           RowBox[{"tCoCu", " ", RowBox[{"(", RowBox[{RowBox[
                  {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"3", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"4", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"4", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"3", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"4", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"5", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"5", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"4", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}], "+", RowBox[{"tCuCu", " ", RowBox[{"(", RowBox[
                {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"2", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"3", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"3", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"2", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"5", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"6", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"6", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"5", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"6", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"7", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"7", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"6", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}], "+", RowBox[{"\[Epsilon]Cu", " ", 
             RowBox[{"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                      {"c", RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"2", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"3", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"3", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"5", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"5", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"6", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"6", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"7", 
                         TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"7", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}]}]}, "RowDefault"]}, 
      {"Print", TemplateBox[{TagBox[RowBox[{"(", "\[NoBreak]", 
            GridBox[{{"\[Epsilon]Cu", "tCuCu", "0", "0", "0", "0", "0"}, 
              {"tCuCu", "\[Epsilon]Cu", "tCuCu", "0", "0", "0", "0"}, 
              {"0", "tCuCu", "\[Epsilon]Cu", "tCoCu", "0", "0", "0"}, 
              {"0", "0", "tCoCu", "\[Epsilon]Co", "tCoCu", "0", "0"}, 
              {"0", "0", "0", "tCoCu", "\[Epsilon]Cu", "tCuCu", "0"}, 
              {"0", "0", "0", "0", "tCuCu", "\[Epsilon]Cu", "tCuCu"}, 
              {"0", "0", "0", "0", "0", "tCuCu", "\[Epsilon]Cu"}}, 
             RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
              Baseline, ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
          Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, "RowDefault"]}, 
      {"Print", TemplateBox[
        {RowBox[{"{", RowBox[{RowBox[{"-", "0.822970552114659`"}], ",", 
             RowBox[{"-", "1.617157287525382`"}], ",", 
             RowBox[{"-", "1.6386967016947822`"}], ",", 
             RowBox[{"-", "1.9000000000000004`"}], ",", 
             RowBox[{"-", "1.9378392412637548`"}], ",", 
             RowBox[{"-", "2.182842712474619`"}], ",", 
             RowBox[{"-", "2.2004935049268046`"}]}], "}"}]}, "RowDefault"]}, 
      {"Output", GraphicsBox[{{}, InterpretationBox[
          {TagBox[{{{}, {}, TagBox[{Hue[0.67, 0.6, 0.6], Directive[
                 PointSize[NCache[7/360, 0.019444444444444445]], 
                 AbsoluteThickness[2], Thickness[0.01], GrayLevel[0]], 
                LineBox[{{1., 0.000043920243268635345}, {2., 
                 0.0012736787446545959}, {3., 0.034433005356576146}, {4., 
                 0.928498791311001}, {5., 0.03443300535657638}, {6., 
                 0.0012736787446546052}, {7., 0.000043920243268635447}}]}, 
               Annotation[#1, "Charting`Private`Tag#1"] & ], 
              TagBox[{Hue[0.9060679774997897, 0.6, 0.6], Directive[
                 PointSize[NCache[7/360, 0.019444444444444445]], 
                 AbsoluteThickness[2], RGBColor[0.75, 0, 0]], LineBox[{{1., 
                 0.12500000000000366}, {2., 0.250000000000006}, {3., 
                 0.1250000000000021}, {4., 1.722654057288271*^-30}, {5., 
                 0.12499999999999817}, {6., 0.24999999999999367}, {7., 
                 0.12499999999999617}}]}, Annotation[#1, 
                 "Charting`Private`Tag#2"] & ], TagBox[{
                Hue[0.1421359549995791, 0.6, 0.6], Directive[PointSize[
                  NCache[7/360, 0.019444444444444445]], AbsoluteThickness[2], 
                 RGBColor[0.5, 0, 0]], LineBox[{{1., 0.1524347283017809}, 
                 {2., 0.26020384691887194}, {3., 0.07619118725039939}, {4., 
                 0.022340475057872622}, {5., 0.07619118725040477}, {6., 
                 0.260203846918884}, {7., 0.15243472830178617}}]}, 
               Annotation[#1, "Charting`Private`Tag#3"] & ]}}, 
            {"WolframDynamicHighlight", <|"Label" -> {"XYLabel"}, 
              "Ball" -> {"InterpolatedBall"}|>}], StyleBox[
            DynamicBox[(Charting`HighlightActionBox["DynamicHighlight", {}, 
                #HighlightElements, #LayoutOptions, #Meta, 
                Charting`HighlightActionFunction["DynamicHighlight", 
                 {{{}, {}, Annotation[{Hue[0.67, 0.6, 0.6], Directive[
                      PointSize[7/360], AbsoluteThickness[2], Thickness[
                       0.01], GrayLevel[0]], Line[{{1., 
                      0.000043920243268635345}, {2., 0.0012736787446545959}, 
                      {3., 0.034433005356576146}, {4., 0.928498791311001}, 
                      {5., 0.03443300535657638}, {6., 0.0012736787446546052}, 
                      {7., 0.000043920243268635447}}]}, 
                    "Charting`Private`Tag#1"], Annotation[
                    {Hue[0.9060679774997897, 0.6, 0.6], Directive[PointSize[
                       7/360], AbsoluteThickness[2], RGBColor[0.75, 0, 0]], 
                     Line[{{1., 0.12500000000000366}, {2., 
                      0.250000000000006}, {3., 0.1250000000000021}, {4., 
                      1.722654057288271*^-30}, {5., 0.12499999999999817}, 
                      {6., 0.24999999999999367}, {7., 
                      0.12499999999999617}}]}, "Charting`Private`Tag#2"], 
                   Annotation[{Hue[0.1421359549995791, 0.6, 0.6], Directive[
                      PointSize[7/360], AbsoluteThickness[2], RGBColor[0.5, 
                       0, 0]], Line[{{1., 0.1524347283017809}, {2., 
                      0.26020384691887194}, {3., 0.07619118725039939}, {4., 
                      0.022340475057872622}, {5., 0.07619118725040477}, {6., 
                      0.260203846918884}, {7., 0.15243472830178617}}]}, 
                    "Charting`Private`Tag#3"]}}, <|"HighlightElements" -> 
                   <|"Label" -> {"XYLabel"}, "Ball" -> 
                     {"InterpolatedBall"}|>, "LayoutOptions" -> 
                   <|"PanelPlotLayout" -> <||>, "PlotRange" -> 
                     {{0.8750000000000022, 7.}, {0, 0.928498791311001}}, 
                    "Frame" -> {{False, False}, {False, False}}, 
                    "AxesOrigin" -> {0.8750000000000022, 0}, "ImageSize" -> 
                     {360, 360/GoldenRatio}, "Axes" -> {True, True}, 
                    "LabelStyle" -> {}, "AspectRatio" -> GoldenRatio^(-1), 
                    "DefaultStyle" -> {Directive[PointSize[7/360], 
                       AbsoluteThickness[2], RGBColor[0.5, 0, 0]], Directive[
                       PointSize[7/360], AbsoluteThickness[2], RGBColor[0.75, 
                        0, 0]], Directive[PointSize[7/360], AbsoluteThickness[
                        2], Thickness[0.01], GrayLevel[0]]}, 
                    "HighlightLabelingFunctions" -> 
                     <|"CoordinatesToolOptions" -> ({Identity[#1[[1]]], 
                         Identity[#1[[2]]]} & ), "ScalingFunctions" -> 
                       {{Identity, Identity}, {Identity, Identity}}|>, 
                    "Primitives" -> {}, "GCFlag" -> False|>, "Meta" -> 
                   <|"DefaultHighlight" -> {"Dynamic", None}, "Index" -> {}, 
                    "Function" -> ListLinePlot, "GroupHighlight" -> 
                     False|>|>]] & )[<|"HighlightElements" -> 
                <|"Label" -> {"XYLabel"}, "Ball" -> {"InterpolatedBall"}|>, 
               "LayoutOptions" -> <|"PanelPlotLayout" -> <||>, "PlotRange" -> 
                  {{0.8750000000000022, 7.}, {0, 0.928498791311001}}, 
                 "Frame" -> {{False, False}, {False, False}}, "AxesOrigin" -> 
                  {0.8750000000000022, 0}, "ImageSize" -> {360, 
                   360/GoldenRatio}, "Axes" -> {True, True}, "LabelStyle" -> 
                  {}, "AspectRatio" -> GoldenRatio^(-1), "DefaultStyle" -> 
                  {Directive[PointSize[7/360], AbsoluteThickness[2], 
                    RGBColor[0.5, 0, 0]], Directive[PointSize[7/360], 
                    AbsoluteThickness[2], RGBColor[0.75, 0, 0]], Directive[
                    PointSize[7/360], AbsoluteThickness[2], Thickness[0.01], 
                    GrayLevel[0]]}, "HighlightLabelingFunctions" -> 
                  <|"CoordinatesToolOptions" -> ({Identity[#1[[1]]], 
                      Identity[#1[[2]]]} & ), "ScalingFunctions" -> 
                    {{Identity, Identity}, {Identity, Identity}}|>, 
                 "Primitives" -> {}, "GCFlag" -> False|>, "Meta" -> 
                <|"DefaultHighlight" -> {"Dynamic", None}, "Index" -> {}, 
                 "Function" -> ListLinePlot, "GroupHighlight" -> False|>|>]], 
            Selectable -> False]}, Annotation[
           {{{}, {}, Annotation[{Hue[0.67, 0.6, 0.6], Directive[PointSize[
                 7/360], AbsoluteThickness[2], Thickness[0.01], GrayLevel[
                 0]], Line[{{1., 0.000043920243268635345}, {2., 
                0.0012736787446545959}, {3., 0.034433005356576146}, {4., 
                0.928498791311001}, {5., 0.03443300535657638}, {6., 
                0.0012736787446546052}, {7., 0.000043920243268635447}}]}, 
              "Charting`Private`Tag#1"], Annotation[{Hue[0.9060679774997897, 
                0.6, 0.6], Directive[PointSize[7/360], AbsoluteThickness[2], 
                RGBColor[0.75, 0, 0]], Line[{{1., 0.12500000000000366}, {2., 
                0.250000000000006}, {3., 0.1250000000000021}, {4., 
                1.722654057288271*^-30}, {5., 0.12499999999999817}, {6., 
                0.24999999999999367}, {7., 0.12499999999999617}}]}, 
              "Charting`Private`Tag#2"], Annotation[{Hue[0.1421359549995791, 
                0.6, 0.6], Directive[PointSize[7/360], AbsoluteThickness[2], 
                RGBColor[0.5, 0, 0]], Line[{{1., 0.1524347283017809}, {2., 
                0.26020384691887194}, {3., 0.07619118725039939}, {4., 
                0.022340475057872622}, {5., 0.07619118725040477}, {6., 
                0.260203846918884}, {7., 0.15243472830178617}}]}, 
              "Charting`Private`Tag#3"]}}, <|"HighlightElements" -> 
             <|"Label" -> {"XYLabel"}, "Ball" -> {"InterpolatedBall"}|>, 
            "LayoutOptions" -> <|"PanelPlotLayout" -> <||>, "PlotRange" -> {
                {0.8750000000000022, 7.}, {0, 0.928498791311001}}, 
              "Frame" -> {{False, False}, {False, False}}, "AxesOrigin" -> {
                0.8750000000000022, 0}, "ImageSize" -> {360, 
                360/GoldenRatio}, "Axes" -> {True, True}, "LabelStyle" -> {}, 
              "AspectRatio" -> GoldenRatio^(-1), "DefaultStyle" -> {
                Directive[PointSize[7/360], AbsoluteThickness[2], 
                 RGBColor[0.5, 0, 0]], Directive[PointSize[7/360], 
                 AbsoluteThickness[2], RGBColor[0.75, 0, 0]], Directive[
                 PointSize[7/360], AbsoluteThickness[2], Thickness[0.01], 
                 GrayLevel[0]]}, "HighlightLabelingFunctions" -> <|
                "CoordinatesToolOptions" -> ({Identity[#1[[1]]], Identity[
                    #1[[2]]]} & ), "ScalingFunctions" -> {{Identity, 
                   Identity}, {Identity, Identity}}|>, "Primitives" -> {}, 
              "GCFlag" -> False|>, "Meta" -> <|"DefaultHighlight" -> {
                "Dynamic", None}, "Index" -> {}, "Function" -> ListLinePlot, 
              "GroupHighlight" -> False|>|>, "DynamicHighlight"]], {{}, {}}}, 
        {DisplayFunction -> Identity, DisplayFunction -> Identity, 
         DisplayFunction -> Identity, AspectRatio -> NCache[GoldenRatio^(-1), 
           0.6180339887498948], Axes -> {True, True}, 
         AxesLabel -> {None, None}, AxesOrigin -> {0.8750000000000022, 0}, 
         DisplayFunction :> Identity, Frame -> {{False, False}, 
           {False, False}}, FrameLabel -> {{None, None}, {None, None}}, 
         FrameTicks -> {{Automatic, Automatic}, {Automatic, Automatic}}, 
         GridLines -> {None, None}, GridLinesStyle -> 
          Directive[GrayLevel[0.5, 0.4]], Method -> 
          {"AxisPadding" -> Scaled[0.02], "DefaultBoundaryStyle" -> 
            Automatic, "DefaultGraphicsInteraction" -> {"Version" -> 1.2, 
             "TrackMousePosition" -> {True, False}, "Effects" -> 
              {"Highlight" -> {"ratio" -> 2}, "HighlightPoint" -> 
                {"ratio" -> 2}, "Droplines" -> {"freeformCursorMode" -> True, 
                 "placement" -> {"x" -> "All", "y" -> "None"}}}}, 
           "DefaultMeshStyle" -> AbsolutePointSize[6], "DefaultPlotStyle" -> 
            {Directive[RGBColor[0.368417, 0.506779, 0.709798], 
              AbsoluteThickness[2]], Directive[RGBColor[0.880722, 0.611041, 
               0.142051], AbsoluteThickness[2]], Directive[RGBColor[0.560181, 
               0.691569, 0.194885], AbsoluteThickness[2]], 
             Directive[RGBColor[0.922526, 0.385626, 0.209179], 
              AbsoluteThickness[2]], Directive[RGBColor[0.528488, 0.470624, 
               0.701351], AbsoluteThickness[2]], Directive[RGBColor[0.772079, 
               0.431554, 0.102387], AbsoluteThickness[2]], 
             Directive[RGBColor[0.363898, 0.618501, 0.782349], 
              AbsoluteThickness[2]], Directive[RGBColor[1, 0.75, 0], 
              AbsoluteThickness[2]], Directive[RGBColor[0.647624, 0.37816, 
               0.614037], AbsoluteThickness[2]], Directive[RGBColor[0.571589, 
               0.586483, 0.], AbsoluteThickness[2]], Directive[
              RGBColor[0.915, 0.3325, 0.2125], AbsoluteThickness[2]], 
             Directive[RGBColor[0.40082222609352647, 0.5220066643438841, 
               0.85], AbsoluteThickness[2]], Directive[RGBColor[
               0.9728288904374106, 0.621644452187053, 0.07336199581899142], 
              AbsoluteThickness[2]], Directive[RGBColor[0.736782672705901, 
               0.358, 0.5030266573755369], AbsoluteThickness[2]], 
             Directive[RGBColor[0.28026441037696703, 0.715, 
               0.4292089322474965], AbsoluteThickness[2]]}, 
           "DomainPadding" -> Scaled[0.02], "RangePadding" -> Scaled[0.05], 
           "OptimizePlotMarkers" -> True, "IncludeHighlighting" -> 
            "CurrentSet", "HighlightStyle" -> Automatic, 
           "OptimizePlotMarkers" -> True, "CoordinatesToolOptions" -> 
            {"DisplayFunction" -> ({Identity[#1[[1]]], Identity[
                 #1[[2]]]} & ), "CopiedValueFunction" -> ({Identity[#1[[1]]], 
                Identity[#1[[2]]]} & )}}, PlotRange -> 
          {{0.8750000000000022, 7.}, {0, 0.928498791311001}}, 
         PlotRangeClipping -> True, PlotRangePadding -> 
          {{Scaled[0.02], Scaled[0.02]}, {Scaled[0.02], Scaled[0.05]}}, 
         Ticks -> {Automatic, Automatic}}], "Out[16]="}}|>}|>
