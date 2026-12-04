<|"Source" -> "exchange.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "Get[FileNameJoin[{If[$Notebooks, \
NotebookDirectory[], \"examples\"], \"diagonalize.m\"}]];", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "snegfermionoperators[c, d]\nsnegrealconstants[\\[Epsilon]s, \
\\[Delta]d, J, U]", "Reset" -> False, "InLabel" -> "In[2]:=", 
    "Cells" -> {}|>, <|"Code" -> "H = \\[Epsilon]s (number[c[1]] - 1) + \
\\[Delta]d (number[d[1]] - 1) + \n   U/2 pow[number[d[1]] - 1, 2] + J \
spinspin[c[1], d[1]] // \n  FullSimplify", "Reset" -> False, 
    "InLabel" -> "In[4]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"\[Epsilon]s", " ", 
           RowBox[{"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                        StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
               RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                       TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
             ")"}]}], "+", RowBox[{FractionBox["1", "4"], " ", 
           RowBox[{"(", RowBox[{RowBox[{"2", " ", "U"}], "-", RowBox[
                {"4", " ", RowBox[{"(", RowBox[{"\[Delta]d", "+", 
                     "\[Epsilon]s"}], ")"}]}], "-", RowBox[{"2", " ", 
                 RowBox[{"(", RowBox[{"U", "-", RowBox[{"2", " ", 
                       "\[Delta]d"}]}], ")"}], " ", RowBox[{"(", RowBox[
                    {RowBox[{TagBox[StyleBox[TemplateBox[{"d", RowBox[{"1", 
                          TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                     "+", RowBox[{TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                {"J", " ", RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                       RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"d", RowBox[{"1", TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"d", RowBox[{"1", TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}]}], "+", RowBox[{"J", " ", 
                 RowBox[{"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                          {"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", RowBox[{"2", " ", 
                       RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                     "-", RowBox[{"2", " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[
                      {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", RowBox[
                      {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                {"4", " ", "U", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                      {"d", RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"d", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"d", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
             ")"}]}]}], "Out[4]="}}|>, 
   <|"Code" -> "basisops = {c[1], d[1]};\ndiagSetupBasisQSZ[];", 
    "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Print", TemplateBox[
        {TagBox[RowBox[{"(", "\[NoBreak]", GridBox[
             {{RowBox[{"{", RowBox[{RowBox[{"-", "2"}], ",", "0"}], "}"}], 
               RowBox[{"{", "1", "}"}]}, {RowBox[{"{", RowBox[
                  {RowBox[{"-", "1"}], ",", RowBox[{"-", FractionBox["1", 
                      "2"]}]}], "}"}], RowBox[{"{", RowBox[
                  {TagBox[StyleBox[TemplateBox[{"d", RowBox[{"1", TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], ",", TagBox[StyleBox[TemplateBox[
                      {"c", RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}]}, 
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                    "2"]}], "}"}], RowBox[{"{", RowBox[{TagBox[StyleBox[
                     TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], ",", TagBox[StyleBox[TemplateBox[
                      {"c", RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}]}, 
              {RowBox[{"{", RowBox[{"0", ",", RowBox[{"-", "1"}]}], "}"}], 
               RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                       RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"d", RowBox[{"1", TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}], "}"}]}, {RowBox[
                {"{", RowBox[{"0", ",", "0"}], "}"}], RowBox[
                {"{", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"d", RowBox[{"1", TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ")"}]}], ",", RowBox[
                    {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                      FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                       TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm]}], ",", RowBox[
                    {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                      FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                       TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm]}], ",", RowBox[{"-", RowBox[
                      {"(", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                       ")"}]}]}], "}"}]}, {RowBox[{"{", RowBox[{"0", ",", 
                   "1"}], "}"}], RowBox[{"{", RowBox[{TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}], "}"}]}, {RowBox[
                {"{", RowBox[{"1", ",", RowBox[{"-", FractionBox["1", 
                      "2"]}]}], "}"}], RowBox[{"{", RowBox[
                  {RowBox[{"-", RowBox[{"(", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ")"}]}], ",", RowBox[
                    {"-", RowBox[{"(", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ")"}]}]}], "}"}]}, 
              {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
               RowBox[{"{", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[
                        {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ")"}]}], ",", RowBox[
                    {"-", RowBox[{"(", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"c", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ")"}]}]}], "}"}]}, 
              {RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], RowBox[
                {"{", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                        {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"d", RowBox[{"1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}], "}"}]}}, RowSpacings -> 1, 
             ColumnSpacings -> 1, RowAlignments -> Baseline, 
             ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
          Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, "RowDefault"]}, 
      {"Print", TemplateBox[{TagBox[RowBox[{"(", "\[NoBreak]", 
            GridBox[{{RowBox[{"{", RowBox[{RowBox[{"-", "2"}], ",", "0"}], 
                 "}"}], RowBox[{"{", TagBox[RowBox[{TagBox[StyleBox[
                      "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                       RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                      "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 
                        0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                         0]] & ]}], DisplayForm], "}"}]}, 
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", RowBox[
                    {"-", FractionBox["1", "2"]}]}], "}"}], RowBox[
                {"{", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], "}"}]}, 
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                    "2"]}], "}"}], RowBox[{"{", RowBox[{TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], "}"}]}, 
              {RowBox[{"{", RowBox[{"0", ",", RowBox[{"-", "1"}]}], "}"}], 
               RowBox[{"{", TagBox[RowBox[{TagBox[StyleBox[
                      "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                       RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                      "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 
                        0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                         0]] & ]}], DisplayForm], "}"}]}, 
              {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], RowBox[
                {"{", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], "}"}]}, 
              {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], RowBox[
                {"{", TagBox[RowBox[{TagBox[StyleBox[
                      "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                       RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                      "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 
                        0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                         0]] & ]}], DisplayForm], "}"}]}, 
              {RowBox[{"{", RowBox[{"1", ",", RowBox[{"-", FractionBox["1", 
                      "2"]}]}], "}"}], RowBox[{"{", RowBox[
                  {TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], "}"}]}, 
              {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
               RowBox[{"{", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                     {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                        FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                       StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                         FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], "}"}]}, 
              {RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], RowBox[
                {"{", TagBox[RowBox[{TagBox[StyleBox[
                      "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                       RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                      "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 
                        0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                         0]] & ]}], DisplayForm], "}"}]}}, RowSpacings -> 1, 
             ColumnSpacings -> 1, RowAlignments -> Baseline, 
             ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
          Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, "RowDefault"]}}|>, 
   <|"Code" -> "diagSetupHam[];", "Reset" -> False, "InLabel" -> "In[7]:=", 
    "Cells" -> {{"Print", TemplateBox[
        {TagBox[RowBox[{"(", "\[NoBreak]", GridBox[
             {{RowBox[{"{", RowBox[{RowBox[{"-", "2"}], ",", "0"}], "}"}], 
               TagBox[RowBox[{"(", "\[NoBreak]", GridBox[
                   {{RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", 
                         RowBox[{"U", "-", RowBox[{"2", " ", RowBox[{"(", 
                          RowBox[{"\[Delta]d", "+", "\[Epsilon]s"}], 
                          ")"}]}]}], ")"}]}]}}, RowSpacings -> 1, 
                   ColumnSpacings -> 1, RowAlignments -> Baseline, 
                   ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
                Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, 
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", RowBox[
                    {"-", FractionBox["1", "2"]}]}], "}"}], TagBox[
                RowBox[{"(", "\[NoBreak]", GridBox[{{RowBox[{"-", 
                       "\[Epsilon]s"}], "0"}, {"0", RowBox[{FractionBox["1", 
                        "2"], " ", RowBox[{"(", RowBox[{"U", "-", RowBox[
                          {"2", " ", "\[Delta]d"}]}], ")"}]}]}}, 
                   RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
                    Baseline, ColumnAlignments -> Center], "\[NoBreak]", 
                  ")"}], Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, 
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                    "2"]}], "}"}], TagBox[RowBox[{"(", "\[NoBreak]", 
                  GridBox[{{RowBox[{"-", "\[Epsilon]s"}], "0"}, {"0", 
                     RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", 
                         RowBox[{"U", "-", RowBox[{"2", " ", "\[Delta]d"}]}], 
                         ")"}]}]}}, RowSpacings -> 1, ColumnSpacings -> 1, 
                   RowAlignments -> Baseline, ColumnAlignments -> Center], 
                  "\[NoBreak]", ")"}], Function[BoxForm`e$, MatrixForm[
                  BoxForm`e$]]]}, {RowBox[{"{", RowBox[{"0", ",", 
                   RowBox[{"-", "1"}]}], "}"}], TagBox[RowBox[{"(", 
                  "\[NoBreak]", GridBox[{{FractionBox["J", "4"]}}, 
                   RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
                    Baseline, ColumnAlignments -> Center], "\[NoBreak]", 
                  ")"}], Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, 
              {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], TagBox[
                RowBox[{"(", "\[NoBreak]", GridBox[{{RowBox[{FractionBox["U", 
                        "2"], "+", "\[Delta]d", "-", "\[Epsilon]s"}], "0", 
                     "0", "0"}, {"0", RowBox[{"-", FractionBox["J", "4"]}], 
                     FractionBox["J", "2"], "0"}, {"0", FractionBox["J", 
                      "2"], RowBox[{"-", FractionBox["J", "4"]}], "0"}, 
                    {"0", "0", "0", RowBox[{FractionBox["U", "2"], "-", 
                       "\[Delta]d", "+", "\[Epsilon]s"}]}}, RowSpacings -> 1, 
                   ColumnSpacings -> 1, RowAlignments -> Baseline, 
                   ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
                Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, 
              {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], TagBox[
                RowBox[{"(", "\[NoBreak]", GridBox[{{FractionBox["J", "4"]}}, 
                   RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
                    Baseline, ColumnAlignments -> Center], "\[NoBreak]", 
                  ")"}], Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, 
              {RowBox[{"{", RowBox[{"1", ",", RowBox[{"-", FractionBox["1", 
                      "2"]}]}], "}"}], TagBox[RowBox[{"(", "\[NoBreak]", 
                  GridBox[{{RowBox[{FractionBox["U", "2"], "+", 
                       "\[Delta]d"}], "0"}, {"0", "\[Epsilon]s"}}, 
                   RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
                    Baseline, ColumnAlignments -> Center], "\[NoBreak]", 
                  ")"}], Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, 
              {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
               TagBox[RowBox[{"(", "\[NoBreak]", GridBox[
                   {{RowBox[{FractionBox["U", "2"], "+", "\[Delta]d"}], "0"}, 
                    {"0", "\[Epsilon]s"}}, RowSpacings -> 1, 
                   ColumnSpacings -> 1, RowAlignments -> Baseline, 
                   ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
                Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, 
              {RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], TagBox[
                RowBox[{"(", "\[NoBreak]", GridBox[{{RowBox[{FractionBox["U", 
                        "2"], "+", "\[Delta]d", "+", "\[Epsilon]s"}]}}, 
                   RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
                    Baseline, ColumnAlignments -> Center], "\[NoBreak]", 
                  ")"}], Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}}, 
             RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> 
              Baseline, ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
          Function[BoxForm`e$, MatrixForm[BoxForm`e$]]]}, "RowDefault"]}}|>, 
   <|"Code" -> 
     "diagonalize[{\\[Epsilon]s -> 1, \\[Delta]d -> 0, J -> 1/5, U -> 1}]", 
    "Reset" -> False, "InLabel" -> "In[8]:=", "Cells" -> {}|>, 
   <|"Code" -> "deg[{q_, sz_}] := 1;", "Reset" -> False, 
    "InLabel" -> "In[9]:=", "Cells" -> {}|>, 
   <|"Code" -> 
     "sum1[eig, 1 &]\nsum1[eig, Length@First[#] &]\nZ = sum1expr[eig2, 1]", 
    "Reset" -> False, "InLabel" -> "In[10]:=", 
    "Cells" -> {{"Output", "9", "Out[10]="}, {"Output", "16", "Out[11]="}, 
      {"Output", "16", "Out[12]="}}|>, 
   <|"Code" -> "Z = tdtr1expr[eig2, 1]\ntdtr1expr[eig2, pow[number[d[1]], \
2]]/Z\n% /. beta -> 10.", "Reset" -> False, "InLabel" -> "In[13]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"2", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{RowBox[{"-", "3"}], " ", 
                "beta"}], "/", "2"}]]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"-", "beta"}]]}], "+", RowBox[{"4", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], 
              "/", "2"}]]}], "+", RowBox[{"3", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], 
         "+", SuperscriptBox["\[ExponentialE]", 
          RowBox[{RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"beta", "/", "2"}]]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}], 
       "Out[13]="}, {"Output", FractionBox[
        RowBox[{RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"8", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}], 
        RowBox[{RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}]], 
       "Out[14]="}, {"Output", "1.0066925036860068`", "Out[15]="}}|>, 
   <|"Code" -> "sum2[eig2, 1 &]\nsum2[eig2, Length @ First[#1]  Length @ \
First[#2] &]\nsum2expr[eig2, 1]", "Reset" -> False, "InLabel" -> "In[16]:=", 
    "Cells" -> {{"Output", "81", "Out[16]="}, {"Output", "256", "Out[17]="}, 
      {"Output", "16", "Out[18]="}}|>, 
   <|"Code" -> "Z = sum2expr[eig2, 1]\nsum2expr[eig2, \
number[d[1]]]/Z\nsum2expr[eig2, pow[number[d[1]], 2]]/Z", "Reset" -> False, 
    "InLabel" -> "In[19]:=", "Cells" -> {{"Output", "16", "Out[19]="}, 
      {"Output", "1", "Out[20]="}, {"Output", FractionBox["3", "2"], 
       "Out[21]="}}|>, <|"Code" -> "Z = tdtr2expr[eig2, 1]\ntdtr2expr[eig2, \
pow[number[d[1]], 2]]/Z\n% /. beta -> 0.", "Reset" -> False, 
    "InLabel" -> "In[22]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", "2"}]]}], 
         "+", RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"-", "beta"}]]}], "+", RowBox[{"4", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], 
              "/", "2"}]]}], "+", RowBox[{"3", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], 
         "+", SuperscriptBox["\[ExponentialE]", 
          RowBox[{RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"beta", "/", "2"}]]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}], 
       "Out[22]="}, {"Output", FractionBox[
        RowBox[{RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"8", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}], 
        RowBox[{RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}]], 
       "Out[23]="}, {"Output", "1.5`", "Out[24]="}}|>, 
   <|"Code" -> "tdtr2exprALT[eig2, pow[number[d[1]], 2]]/Z", 
    "Reset" -> False, "InLabel" -> "In[25]:=", 
    "Cells" -> {{"Output", FractionBox[
        RowBox[{RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"8", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}], 
        RowBox[{RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}]], 
       "Out[25]="}}|>, <|"Code" -> "specd = spectral2expr[eig2, d[CR, 1, \
UP]]/Z\nChop @ Simplify[specd /. beta -> 100.]", "Reset" -> False, 
    "InLabel" -> "In[26]:=", "Cells" -> 
     {{"Output", FractionBox[RowBox[{RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{RowBox[{"-", "beta"}], "/", "2"}]], "+", 
                SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"3", " ", 
                     "beta"}], "/", "20"}]]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{RowBox[{"-", FractionBox["13", 
                   "20"]}], "+", "omega"}], "]"}]}], "+", 
          RowBox[{RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
                   "2"}]], "+", SuperscriptBox["\[ExponentialE]", 
                 RowBox[{"-", "beta"}]]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{RowBox[{"-", FractionBox["1", 
                   "2"]}], "+", "omega"}], "]"}]}], "+", 
          RowBox[{RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{"beta", "/", "2"}]], "+", SuperscriptBox[
                 "\[ExponentialE]", "beta"]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{RowBox[{"-", FractionBox["1", 
                   "2"]}], "+", "omega"}], "]"}]}], "+", 
          RowBox[{FractionBox["3", "2"], " ", RowBox[
             {"(", RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[
                  {RowBox[{"-", "beta"}], "/", "2"}]], "+", SuperscriptBox[
                 "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", 
                   "20"}]]}], ")"}], " ", RowBox[{"Delta", "[", 
              RowBox[{RowBox[{"-", FractionBox["9", "20"]}], "+", "omega"}], 
              "]"}]}], "+", RowBox[{FractionBox["3", "2"], " ", 
            RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{RowBox[{"-", "beta"}], "/", "2"}]], "+", 
                SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", 
                     "beta"}], "/", "20"}]]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{FractionBox["9", "20"], "+", 
                "omega"}], "]"}]}], "+", RowBox[
           {RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
                   "2"}]], "+", SuperscriptBox["\[ExponentialE]", 
                 RowBox[{"-", "beta"}]]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{FractionBox["1", "2"], "+", 
                "omega"}], "]"}]}], "+", RowBox[
           {RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{"beta", "/", "2"}]], "+", SuperscriptBox[
                 "\[ExponentialE]", "beta"]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{FractionBox["1", "2"], "+", 
                "omega"}], "]"}]}], "+", RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{RowBox[{"-", "beta"}], "/", "2"}]], "+", 
                SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"3", " ", 
                     "beta"}], "/", "20"}]]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{FractionBox["13", "20"], "+", 
                "omega"}], "]"}]}]}], 
        RowBox[{RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}]], 
       "Out[26]="}, {"Output", RowBox[{RowBox[{"0.49999999999999994`", " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", FractionBox["1", 
                  "2"]}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"0.49999999999999994`", " ", RowBox[{"Delta", "[", 
             RowBox[{FractionBox["1", "2"], "+", "omega"}], "]"}]}]}], 
       "Out[27]="}}|>, <|"Code" -> "specc = spectral2expr[eig2, c[CR, 1, \
UP]]/Z\nChop @ Simplify[specc /. beta -> 100.]", "Reset" -> False, 
    "InLabel" -> "In[28]:=", "Cells" -> 
     {{"Output", FractionBox[RowBox[{RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
                SuperscriptBox["\[ExponentialE]", "beta"]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{FractionBox["17", "20"], "+", 
                "omega"}], "]"}]}], "+", RowBox[{FractionBox["3", "2"], " ", 
            RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{"-", "beta"}]], "+", SuperscriptBox[
                 "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", 
                   "20"}]]}], ")"}], " ", RowBox[{"Delta", "[", 
              RowBox[{FractionBox["19", "20"], "+", "omega"}], "]"}]}], "+", 
          RowBox[{"2", " ", RowBox[{"(", RowBox[{SuperscriptBox[
                 "\[ExponentialE]", RowBox[{RowBox[{RowBox[{"-", "3"}], " ", 
                     "beta"}], "/", "2"}]], "+", SuperscriptBox[
                 "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", 
                   "2"}]]}], ")"}], " ", RowBox[{"Delta", "[", 
              RowBox[{"1", "+", "omega"}], "]"}]}], "+", 
          RowBox[{"2", " ", RowBox[{"(", RowBox[{SuperscriptBox[
                 "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", 
                   "2"}]], "+", SuperscriptBox["\[ExponentialE]", 
                 RowBox[{"beta", "/", "2"}]]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{"1", "+", "omega"}], "]"}]}], "+", 
          RowBox[{FractionBox["3", "2"], " ", RowBox[
             {"(", RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[
                  {RowBox[{"-", "beta"}], "/", "20"}]], "+", SuperscriptBox[
                 "\[ExponentialE]", "beta"]}], ")"}], " ", 
            RowBox[{"Delta", "[", RowBox[{FractionBox["21", "20"], "+", 
                "omega"}], "]"}]}], "+", RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                 RowBox[{"-", "beta"}]], "+", SuperscriptBox[
                 "\[ExponentialE]", RowBox[{RowBox[{"3", " ", "beta"}], "/", 
                   "20"}]]}], ")"}], " ", RowBox[{"Delta", "[", 
              RowBox[{FractionBox["23", "20"], "+", "omega"}], "]"}]}]}], 
        RowBox[{RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{RowBox[{"-", "3"}], " ", "beta"}], "/", 
               "2"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
             "\[ExponentialE]", RowBox[{"-", "beta"}]]}], "+", 
          RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "2"}]]}], "+", 
          RowBox[{"3", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
          SuperscriptBox["\[ExponentialE]", RowBox[
            {RowBox[{"3", " ", "beta"}], "/", "20"}]], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
             RowBox[{"beta", "/", "2"}]]}], "+", 
          RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", "beta"]}]}]], 
       "Out[28]="}, {"Output", RowBox[
        {RowBox[{"0.25`", " ", RowBox[{"Delta", "[", RowBox[{FractionBox[
                "17", "20"], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"0.75`", " ", RowBox[{"Delta", "[", RowBox[{FractionBox[
                "21", "20"], "+", "omega"}], "]"}]}]}], "Out[29]="}}|>, 
   <|"Code" -> "evl = {number[d[1]], pow[number[d[1]], 2], number[c[1]], \n   \
pow[number[c[1]], 2], spinspin[c[1], d[1]]};\nspl = {d[CR, 1, UP], c[CR, 1, \
UP]};\ncalculate[evl, spl]", "Reset" -> False, "InLabel" -> "In[30]:=", 
    "Cells" -> {}|>, <|"Code" -> "Simplify[expvs /. beta -> 100.] // \
Chop\nSimplify[specs /. beta -> 100.] // Chop", "Reset" -> False, 
    "InLabel" -> "In[33]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[{"1", ",", "1.`", ",", "0", ",", "0", 
           ",", "0"}], "}"}], "Out[33]="}, {"Output", 
       RowBox[{"{", RowBox[{RowBox[{RowBox[{"0.49999999999999994`", " ", 
               RowBox[{"Delta", "[", RowBox[{RowBox[{"-", FractionBox["1", 
                      "2"]}], "+", "omega"}], "]"}]}], "+", 
             RowBox[{"0.49999999999999994`", " ", RowBox[{"Delta", "[", 
                 RowBox[{FractionBox["1", "2"], "+", "omega"}], "]"}]}]}], 
           ",", RowBox[{RowBox[{"0.25`", " ", RowBox[{"Delta", "[", 
                 RowBox[{FractionBox["17", "20"], "+", "omega"}], "]"}]}], 
             "+", RowBox[{"0.75`", " ", RowBox[{"Delta", "[", RowBox[
                  {FractionBox["21", "20"], "+", "omega"}], "]"}]}]}]}], 
         "}"}], "Out[34]="}}|>, <|"Code" -> "ClearAll[expvresults, \
specresults];\ndoit[value_, CALCCODE_ : calculate] := Module[{},\n   \
diagonalize[{\\[Epsilon]s -> value, \\[Delta]d -> 0, J -> 1/5, \n     U -> \
1}];\n   expvs = specs = Infinity;\n   CALCCODE[evl, spl];\n   expvs = \
Simplify[expvs /. beta -> 100.] // Chop;\n   specs = Simplify[specs /. beta \
-> 100.] // Chop;\n   AppendTo[values, value];\n   expvresults[value] = \
expvs;\n   specresults[value] = specs;\n   ];", "Reset" -> False, 
    "InLabel" -> "In[35]:=", "Cells" -> {}|>, 
   <|"Code" -> 
     "values = {};\nScan[(Print[#]; doit[#]) &, Table[x, {x, -1, 1, 0.2}]]", 
    "Reset" -> False, "InLabel" -> "In[37]:=", 
    "Cells" -> {{"Print", TemplateBox[{RowBox[{"-", "1.`"}]}, "RowDefault"]}, 
      {"Print", TemplateBox[{RowBox[{"-", "0.8`"}]}, "RowDefault"]}, 
      {"Print", TemplateBox[{RowBox[{"-", "0.6`"}]}, "RowDefault"]}, 
      {"Print", TemplateBox[{RowBox[{"-", "0.3999999999999999`"}]}, 
        "RowDefault"]}, {"Print", TemplateBox[
        {RowBox[{"-", "0.19999999999999996`"}]}, "RowDefault"]}, 
      {"Print", TemplateBox[{"0.`"}, "RowDefault"]}, 
      {"Print", TemplateBox[{"0.20000000000000018`"}, "RowDefault"]}, 
      {"Print", TemplateBox[{"0.40000000000000013`"}, "RowDefault"]}, 
      {"Print", TemplateBox[{"0.6000000000000001`"}, "RowDefault"]}, 
      {"Print", TemplateBox[{"0.8`"}, "RowDefault"]}, 
      {"Print", TemplateBox[{"1.`"}, "RowDefault"]}}|>, 
   <|"Code" -> "MatrixForm @ Map[{#, expvresults[#]} &, values]", 
    "Reset" -> False, "InLabel" -> "In[39]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[{"(", "\[NoBreak]", 
          GridBox[{{RowBox[{"-", "1.`"}], RowBox[{"{", RowBox[{"1.`", ",", 
                 "1.`", ",", "2.`", ",", "4.`", ",", RowBox[{"-", 
                   "4.560372362798426`*^-38"}]}], "}"}]}, 
            {RowBox[{"-", "0.8`"}], RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "2.`", ",", "4.`", ",", RowBox[{"-", 
                   "2.2125339485385057`*^-29"}]}], "}"}]}, 
            {RowBox[{"-", "0.6`"}], RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", 
                 "1.9999999999999998`", ",", "3.9999999999999996`", ",", 
                 RowBox[{"-", "1.073444465493471`*^-20"}]}], "}"}]}, 
            {RowBox[{"-", "0.3999999999999999`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.999999999993056`", ",", 
                 "3.9999999999791687`", ",", RowBox[{"-", 
                   "5.207978938590889`*^-12"}]}], "}"}]}, 
            {RowBox[{"-", "0.19999999999999996`"}], RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", 
                 "1.9966423383528051`", ",", "3.989927015058415`", ",", 
                 RowBox[{"-", "0.0025182462146341707`"}]}], "}"}]}, 
            {"0.`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", "1.`", ",", 
                 "1.0000012236077773`", ",", RowBox[{"-", 
                   "0.7499990761107137`"}]}], "}"}]}, 
            {"0.20000000000000018`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.0033576616471947913`", ",", 
                 "0.0033576616471947996`", ",", RowBox[{"-", 
                   "0.0025182462146341174`"}]}], "}"}]}, 
            {"0.40000000000000013`", RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", 
                 "6.943971975371409`*^-12", ",", "6.943971975371409`*^-12", 
                 ",", RowBox[{"-", "5.207978938590777`*^-12"}]}], "}"}]}, 
            {"0.6000000000000001`", RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", 
                 "1.4312592991248096`*^-20", ",", "1.4312592991248096`*^-20", 
                 ",", RowBox[{"-", "1.073444465493471`*^-20"}]}], "}"}]}, 
            {"0.8`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "2.950045289039994`*^-29", ",", "2.950045289039994`*^-29", 
                 ",", RowBox[{"-", "2.2125339485385057`*^-29"}]}], "}"}]}, 
            {"1.`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "6.080496533862585`*^-38", ",", "6.080496533862585`*^-38", 
                 ",", RowBox[{"-", "4.560372362798426`*^-38"}]}], "}"}]}}, 
           RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[39]//MatrixForm="}}|>, <|"Code" -> "rule[x_] := \n  weight_ \
Delta[omega + freq_.] :> weight  Point[{x, freq}];\ncfn[x_] := RGBColor[x, 0, \
1 - x];\npointswithsize[lst_] := \n  Flatten @ ( lst /. Plus -> List) /. \n   \
weight_ p_Point :> {cfn[weight], PointSize[scale weight], p};", 
    "Reset" -> False, "InLabel" -> "In[40]:=", "Cells" -> {}|>, 
   <|"Code" -> "scale = 0.1;\npts = Map[specresults[#] /. rule[#] &, \
values];\npts1 = pointswithsize @  pts[[All, 1]];\npts2 = pointswithsize @  \
pts[[All, 2]];", "Reset" -> False, "InLabel" -> "In[43]:=", "Cells" -> {}|>, 
   <|"Code" -> "GraphicsRow[{Graphics[pts1, Frame -> True], Graphics[pts2, \
Frame -> True]}, ImageSize -> 12 72]", "Reset" -> False, 
    "InLabel" -> "In[47]:=", "Cells" -> 
     {{"Output", GraphicsBox[
        {{}, {{InsetBox[GraphicsBox[{0., {RGBColor[3.040248248132038*^-38, 0, 
                1.], PointSize[3.040248248132038*^-39], PointBox[
                {-1., -0.6499999999999999}]}, {RGBColor[0.5, 0, 0.5], 
               PointSize[0.05], PointBox[{-1., -0.5}]}, {RGBColor[
                1.8799256069249643*^-46, 0, 1.], PointSize[
                1.8799256069249644*^-47], PointBox[{-1., -0.45}]}, 
              {RGBColor[1.8799256069249647*^-46, 0, 1.], PointSize[
                1.879925606924965*^-47], PointBox[{-1., 0.45}]}, 
              {RGBColor[0.5, 0, 0.5], PointSize[0.05], PointBox[{-1., 0.5}]}, 
              {RGBColor[3.040248248132036*^-38, 0, 1.], PointSize[
                3.0402482481320356*^-39], PointBox[{-1., 
                 0.6499999999999999}]}, 0., {RGBColor[1.475022635399253*^-29, 
                0, 1.], PointSize[1.4750226353992529*^-30], PointBox[
                {-0.8, -0.6499999999999999}]}, {RGBColor[0.5, 0, 0.5], 
               PointSize[0.05], PointBox[{-0.8, -0.5}]}, {RGBColor[
                9.120744744396192*^-38, 0, 1.], PointSize[
                9.120744744396192*^-39], PointBox[{-0.8, -0.45}]}, 
              {RGBColor[9.120744744396193*^-38, 0, 1.], PointSize[
                9.120744744396194*^-39], PointBox[{-0.8, 0.45}]}, 
              {RGBColor[0.5, 0, 0.5], PointSize[0.05], PointBox[
                {-0.8, 0.5}]}, {RGBColor[1.4750226353992518*^-29, 0, 1.], 
               PointSize[1.4750226353992518*^-30], PointBox[{-0.8, 
                 0.6499999999999999}]}, 0., {RGBColor[7.156296451373371*^-21, 
                0, 1.], PointSize[7.156296451373372*^-22], PointBox[
                {-0.6, -0.6499999999999998}]}, {RGBColor[0.49999999999999994, 
                0, 0.5], PointSize[0.049999999999999996], PointBox[
                {-0.6, -0.5000000000000001}]}, {RGBColor[
                4.425067906197764*^-29, 0, 1.], PointSize[
                4.425067906197764*^-30], PointBox[{-0.6, 
                 -0.4499999999999999}]}, {RGBColor[4.4250679061977643*^-29, 
                0, 1.], PointSize[4.425067906197764*^-30], PointBox[
                {-0.6, 0.4499999999999999}]}, {RGBColor[0.49999999999999994, 
                0, 0.5], PointSize[0.049999999999999996], PointBox[
                {-0.6, 0.5}]}, {RGBColor[7.156296451373367*^-21, 0, 1.], 
               PointSize[7.156296451373367*^-22], PointBox[{-0.6, 
                 0.6499999999999998}]}, 0., {RGBColor[3.471985966216891*^-12, 
                0, 0.999999999996528], PointSize[3.4719859662168914*^-13], 
               PointBox[{-0.3999999999999999, -0.6499999999999999}]}, 
              {RGBColor[0.49999999999652806, 0, 0.5000000000034719], 
               PointSize[0.04999999999965281], PointBox[{-0.3999999999999999, 
                 -0.5}]}, {RGBColor[2.1468889353971525*^-20, 0, 1.], 
               PointSize[2.1468889353971527*^-21], PointBox[
                {-0.3999999999999999, -0.45}]}, {RGBColor[
                2.1468889353971528*^-20, 0, 1.], PointSize[
                2.146888935397153*^-21], PointBox[{-0.3999999999999999, 
                 0.45}]}, {RGBColor[0.49999999999652806, 0, 
                0.5000000000034719], PointSize[0.04999999999965281], PointBox[
                {-0.3999999999999999, 0.5}]}, {RGBColor[
                3.4719859662168885*^-12, 0, 0.999999999996528], PointSize[
                3.471985966216889*^-13], PointBox[{-0.3999999999999999, 
                 0.6499999999999999}]}, 0., {RGBColor[0.0016788308132164426, 
                0, 0.9983211691867836], PointSize[0.00016788308132164426], 
               PointBox[{-0.19999999999999996, -0.6499999999999999}]}, 
              {RGBColor[0.4983211691764025, 0, 0.5016788308235975], PointSize[
                0.04983211691764025], PointBox[{-0.19999999999999996, 
                 -0.5}]}, {RGBColor[1.0380984636367708*^-11, 0, 
                0.999999999989619], PointSize[1.0380984636367708*^-12], 
               PointBox[{-0.19999999999999996, -0.45}]}, {RGBColor[
                1.0380984636367713*^-11, 0, 0.999999999989619], PointSize[
                1.0380984636367714*^-12], PointBox[{-0.19999999999999996, 
                 0.44999999999999996}]}, {RGBColor[0.4983211691764025, 0, 
                0.5016788308235975], PointSize[0.04983211691764025], PointBox[
                {-0.19999999999999996, 0.5}]}, {RGBColor[
                0.0016788308132164415, 0, 0.9983211691867836], PointSize[
                0.00016788308132164415], PointBox[{-0.19999999999999996, 
                 0.6499999999999999}]}, 0., {RGBColor[0.499999385104385, 0, 
                0.500000614895615], PointSize[0.049999938510438505], PointBox[
                {0., -0.6499999999999999}]}, {RGBColor[6.118038886116748*^-7, 
                0, 0.9999993881961113], PointSize[6.118038886116748*^-8], 
               PointBox[{0., -0.5}]}, {RGBColor[3.09172663147489*^-9, 0, 
                0.9999999969082733], PointSize[3.09172663147489*^-10], 
               PointBox[{0., -0.45}]}, {RGBColor[3.0917266314748904*^-9, 0, 
                0.9999999969082733], PointSize[3.0917266314748907*^-10], 
               PointBox[{0., 0.45}]}, {RGBColor[6.118038886116748*^-7, 0, 
                0.9999993881961113], PointSize[6.118038886116748*^-8], 
               PointBox[{0., 0.5}]}, {RGBColor[0.49999938510438463, 0, 
                0.5000006148956153], PointSize[0.04999993851043846], PointBox[
                {0., 0.6499999999999999}]}, 0., {RGBColor[
                0.0016788308132164075, 0, 0.9983211691867836], PointSize[
                0.00016788308132164076], PointBox[{0.20000000000000018, 
                 -0.6499999999999999}]}, {RGBColor[0.4983211691764026, 0, 
                0.5016788308235973], PointSize[0.049832116917640265], 
               PointBox[{0.20000000000000018, -0.5}]}, {RGBColor[
                0.4983211691764026, 0, 0.5016788308235973], PointSize[
                0.049832116917640265], PointBox[{0.20000000000000018, 0.5}]}, 
              {RGBColor[0.0016788308132164064, 0, 0.9983211691867836], 
               PointSize[0.00016788308132164066], PointBox[
                {0.20000000000000018, 0.6499999999999999}]}, 0., 
              {RGBColor[3.4719859662168167*^-12, 0, 0.999999999996528], 
               PointSize[3.4719859662168167*^-13], PointBox[
                {0.40000000000000013, -0.6499999999999999}]}, 
              {RGBColor[0.499999999996528, 0, 0.500000000003472], PointSize[
                0.0499999999996528], PointBox[{0.40000000000000013, -0.5}]}, 
              {RGBColor[2.1468889353971065*^-20, 0, 1.], PointSize[
                2.1468889353971068*^-21], PointBox[{0.40000000000000013, 
                 -0.45}]}, {RGBColor[2.1468889353971068*^-20, 0, 1.], 
               PointSize[2.1468889353971068*^-21], PointBox[
                {0.40000000000000013, 0.45}]}, {RGBColor[0.499999999996528, 
                0, 0.500000000003472], PointSize[0.0499999999996528], 
               PointBox[{0.40000000000000013, 0.5}]}, {RGBColor[
                3.4719859662168142*^-12, 0, 0.999999999996528], PointSize[
                3.4719859662168146*^-13], PointBox[{0.40000000000000013, 
                 0.6499999999999999}]}, 0., {RGBColor[7.156296451373371*^-21, 
                0, 1.], PointSize[7.156296451373372*^-22], PointBox[
                {0.6000000000000001, -0.6499999999999999}]}, 
              {RGBColor[0.49999999999999994, 0, 0.5], PointSize[
                0.049999999999999996], PointBox[{0.6000000000000001, -0.5}]}, 
              {RGBColor[4.425067906197764*^-29, 0, 1.], PointSize[
                4.425067906197764*^-30], PointBox[{0.6000000000000001, 
                 -0.45}]}, {RGBColor[4.4250679061977643*^-29, 0, 1.], 
               PointSize[4.425067906197764*^-30], PointBox[
                {0.6000000000000001, 0.45}]}, {RGBColor[0.49999999999999994, 
                0, 0.5], PointSize[0.049999999999999996], PointBox[
                {0.6000000000000001, 0.5}]}, {RGBColor[
                7.156296451373367*^-21, 0, 1.], PointSize[
                7.156296451373367*^-22], PointBox[{0.6000000000000001, 
                 0.6499999999999999}]}, 0., {RGBColor[1.475022635399253*^-29, 
                0, 1.], PointSize[1.4750226353992529*^-30], PointBox[
                {0.8, -0.6499999999999999}]}, {RGBColor[0.5, 0, 0.5], 
               PointSize[0.05], PointBox[{0.8, -0.5}]}, {RGBColor[
                9.120744744396192*^-38, 0, 1.], PointSize[
                9.120744744396192*^-39], PointBox[{0.8, -0.45}]}, 
              {RGBColor[9.120744744396193*^-38, 0, 1.], PointSize[
                9.120744744396194*^-39], PointBox[{0.8, 0.45}]}, 
              {RGBColor[0.5, 0, 0.5], PointSize[0.05], PointBox[{0.8, 0.5}]}, 
              {RGBColor[1.4750226353992518*^-29, 0, 1.], PointSize[
                1.4750226353992518*^-30], PointBox[{0.8, 
                 0.6499999999999999}]}, 0., {RGBColor[3.040248248132038*^-38, 
                0, 1.], PointSize[3.040248248132038*^-39], PointBox[
                {1., -0.6499999999999999}]}, {RGBColor[0.5, 0, 0.5], 
               PointSize[0.05], PointBox[{1., -0.5}]}, {RGBColor[
                1.8799256069249643*^-46, 0, 1.], PointSize[
                1.8799256069249644*^-47], PointBox[{1., -0.45}]}, 
              {RGBColor[1.8799256069249647*^-46, 0, 1.], PointSize[
                1.879925606924965*^-47], PointBox[{1., 0.45}]}, 
              {RGBColor[0.5, 0, 0.5], PointSize[0.05], PointBox[{1., 0.5}]}, 
              {RGBColor[3.040248248132036*^-38, 0, 1.], PointSize[
                3.0402482481320356*^-39], PointBox[{1., 
                 0.6499999999999999}]}}, {DisplayFunction -> Identity, 
              ImagePadding -> {{23., 1.6766169154228692}, {16., 
                 1.9448653124466375}}, Frame -> True}], {285.3343425081976, 
             -189.20764716854342}, ImageScaled[{0.5, 0.5}], 
            {541.6612985335186, 360.39551841627315}, BaseStyle -> 
             {Graphics3DBoxOptions -> {SphericalRegion -> False}}], 
           InsetBox[GraphicsBox[{0., {RGBColor[3.040248248132036*^-38, 0, 
                1.], PointSize[3.0402482481320356*^-39], PointBox[
                {-1., -1.15}]}, {RGBColor[0.7499999999999999, 0, 
                0.2500000000000001], PointSize[0.075], PointBox[
                {-1., -1.05}]}, {RGBColor[1.9287498479639174*^-22, 0, 1.], 
               PointSize[1.9287498479639174*^-23], PointBox[{-1., -1.}]}, 
              {RGBColor[1.8799256069249647*^-46, 0, 1.], PointSize[
                1.879925606924965*^-47], PointBox[{-1., -0.95}]}, 
              {RGBColor[0.25000000000000006, 0, 0.75], PointSize[
                0.02500000000000001], PointBox[{-1., -0.8500000000000001}]}, 
              0., {RGBColor[1.4750226353992518*^-29, 0, 1.], PointSize[
                1.4750226353992518*^-30], PointBox[{-0.8, -0.95}]}, 
              {RGBColor[0.75, 0, 0.25], PointSize[0.07500000000000001], 
               PointBox[{-0.8, -0.8500000000000001}]}, {RGBColor[
                1.9287498479639246*^-22, 0, 1.], PointSize[
                1.9287498479639247*^-23], PointBox[{-0.8, -0.8}]}, 
              {RGBColor[9.120744744396193*^-38, 0, 1.], PointSize[
                9.120744744396194*^-39], PointBox[{-0.8, -0.75}]}, 
              {RGBColor[0.25000000000000006, 0, 0.75], PointSize[
                0.02500000000000001], PointBox[{-0.8, -0.6500000000000001}]}, 
              0., {RGBColor[7.156296451373367*^-21, 0, 1.], PointSize[
                7.156296451373367*^-22], PointBox[{-0.6, -0.75}]}, 
              {RGBColor[0.7499999999999999, 0, 0.2500000000000001], PointSize[
                0.075], PointBox[{-0.6, -0.6500000000000001}]}, 
              {RGBColor[1.9287498479639004*^-22, 0, 1.], PointSize[
                1.9287498479639006*^-23], PointBox[{-0.6, 
                 -0.5999999999999999}]}, {RGBColor[4.4250679061977643*^-29, 
                0, 1.], PointSize[4.425067906197764*^-30], PointBox[
                {-0.6, -0.55}]}, {RGBColor[0.25, 0, 0.75], PointSize[0.025], 
               PointBox[{-0.6, -0.4500000000000002}]}, 0., {RGBColor[
                3.4719859662168885*^-12, 0, 0.999999999996528], PointSize[
                3.471985966216889*^-13], PointBox[{-0.3999999999999999, 
                 -0.5499999999999998}]}, {RGBColor[0.7499999999947919, 0, 
                0.25000000000520806], PointSize[0.07499999999947919], 
               PointBox[{-0.3999999999999999, -0.4499999999999999}]}, 
              {RGBColor[1.9287498479505212*^-22, 0, 1.], PointSize[
                1.9287498479505214*^-23], PointBox[{-0.3999999999999999, 
                 -0.3999999999999999}]}, {RGBColor[2.1468889353971543*^-20, 
                0, 1.], PointSize[2.1468889353971546*^-21], PointBox[
                {-0.3999999999999999, -0.3499999999999999}]}, 
              {RGBColor[0.25000000000173606, 0, 0.7499999999982639], 
               PointSize[0.025000000000173606], PointBox[
                {-0.3999999999999999, -0.25}]}, 0., {RGBColor[
                0.0016788308132164426, 0, 0.9983211691867836], PointSize[
                0.00016788308132164426], PointBox[{-0.19999999999999996, 
                 -0.34999999999999987}]}, {RGBColor[0.7474817537749847, 0, 
                0.2525182462250153], PointSize[0.07474817537749848], PointBox[
                {-0.19999999999999996, -0.24999999999999994}]}, 
              {RGBColor[1.9222737625344777*^-22, 0, 1.], PointSize[
                1.9222737625344778*^-23], PointBox[{-0.19999999999999996, 
                 -0.19999999999999996}]}, {RGBColor[1.0380987811935002*^-11, 
                0, 0.999999999989619], PointSize[1.0380987811935002*^-12], 
               PointBox[{-0.19999999999999996, -0.14999999999999997}]}, 
              {RGBColor[0.2508394154014178, 0, 0.7491605845985823], PointSize[
                0.02508394154014178], PointBox[{-0.19999999999999996, 
                 -0.050000000000000044}]}, 0., {RGBColor[0.4999995380553568, 
                0, 0.5000004619446432], PointSize[0.04999995380553568], 
               PointBox[{0., -0.1499999999999999}]}, {RGBColor[
                4.619446430902309*^-7, 0, 0.9999995380553569], PointSize[
                4.6194464309023095*^-8], PointBox[{0., -0.05}]}, 
              {RGBColor[4.61944643090231*^-7, 0, 0.9999995380553569], 
               PointSize[4.61944643090231*^-8], PointBox[{0., 0.05}]}, 
              {RGBColor[0.49999953805535713, 0, 0.5000004619446429], 
               PointSize[0.049999953805535714], PointBox[{0., 
                 0.1499999999999999}]}, 0., {RGBColor[0.25083941540141763, 0, 
                0.7491605845985824], PointSize[0.025083941540141763], 
               PointBox[{0.20000000000000018, 0.050000000000000266}]}, 
              {RGBColor[0.747481753774985, 0, 0.25251824622501495], PointSize[
                0.0747481753774985], PointBox[{0.20000000000000018, 
                 0.25000000000000017}]}, {RGBColor[0.0016788308132164084, 0, 
                0.9983211691867836], PointSize[0.00016788308132164085], 
               PointBox[{0.20000000000000018, 0.3500000000000001}]}, 0., 
              {RGBColor[0.2500000000017359, 0, 0.749999999998264], PointSize[
                0.02500000000017359], PointBox[{0.40000000000000013, 
                 0.2500000000000002}]}, {RGBColor[2.146888935397108*^-20, 0, 
                1.], PointSize[2.1468889353971083*^-21], PointBox[
                {0.40000000000000013, 0.35000000000000014}]}, 
              {RGBColor[1.9287498479505247*^-22, 0, 1.], PointSize[
                1.928749847950525*^-23], PointBox[{0.40000000000000013, 
                 0.40000000000000013}]}, {RGBColor[0.7499999999947922, 0, 
                0.25000000000520783], PointSize[0.07499999999947922], 
               PointBox[{0.40000000000000013, 0.4500000000000001}]}, 
              {RGBColor[3.4719859662168167*^-12, 0, 0.999999999996528], 
               PointSize[3.4719859662168167*^-13], PointBox[
                {0.40000000000000013, 0.55}]}, 0., {RGBColor[
                0.24999999999999986, 0, 0.7500000000000001], PointSize[
                0.024999999999999988], PointBox[{0.6000000000000001, 
                 0.4500000000000002}]}, {RGBColor[4.425067906197764*^-29, 0, 
                1.], PointSize[4.425067906197764*^-30], PointBox[
                {0.6000000000000001, 0.55}]}, {RGBColor[
                1.9287498479639209*^-22, 0, 1.], PointSize[
                1.928749847963921*^-23], PointBox[{0.6000000000000001, 
                 0.6000000000000001}]}, {RGBColor[0.75, 0, 0.25], PointSize[
                0.07500000000000001], PointBox[{0.6000000000000001, 
                 0.6500000000000001}]}, {RGBColor[7.156296451373371*^-21, 0, 
                1.], PointSize[7.156296451373372*^-22], PointBox[
                {0.6000000000000001, 0.75}]}, 0., {RGBColor[
                0.2499999999999999, 0, 0.7500000000000001], PointSize[
                0.02499999999999999], PointBox[{0.8, 0.6500000000000001}]}, 
              {RGBColor[9.120744744396192*^-38, 0, 1.], PointSize[
                9.120744744396192*^-39], PointBox[{0.8, 0.75}]}, 
              {RGBColor[1.9287498479639246*^-22, 0, 1.], PointSize[
                1.9287498479639247*^-23], PointBox[{0.8, 0.8}]}, 
              {RGBColor[0.75, 0, 0.25], PointSize[0.07500000000000001], 
               PointBox[{0.8, 0.8500000000000001}]}, {RGBColor[
                1.475022635399253*^-29, 0, 1.], PointSize[
                1.4750226353992529*^-30], PointBox[{0.8, 0.95}]}, 0., 
              {RGBColor[0.2499999999999999, 0, 0.7500000000000001], PointSize[
                0.02499999999999999], PointBox[{1., 0.8500000000000001}]}, 
              {RGBColor[1.8799256069249643*^-46, 0, 1.], PointSize[
                1.8799256069249644*^-47], PointBox[{1., 0.95}]}, 
              {RGBColor[1.9287498479639174*^-22, 0, 1.], PointSize[
                1.9287498479639174*^-23], PointBox[{1., 1.}]}, 
              {RGBColor[0.75, 0, 0.25], PointSize[0.07500000000000001], 
               PointBox[{1., 1.05}]}, {RGBColor[3.040248248132038*^-38, 0, 
                1.], PointSize[3.040248248132038*^-39], PointBox[
                {1., 1.15}]}}, {DisplayFunction -> Identity, ImagePadding -> {
                {23., 5.796068796068823}, {16., 1.9448653124466375}}, 
              Frame -> True}], {749.4525262342233, -189.20764716854342}, 
            ImageScaled[{0.5, 0.5}], {328.56029595277977, 
             360.39551841627315}, BaseStyle -> {Graphics3DBoxOptions -> {
                SphericalRegion -> False}}]}}, {}}, ImageSize -> 864, 
        {PlotRangePadding -> {6, 5}, PlotRange -> {{0, 928.2363674520516}, 
           {-378.41529433708683, 0}}}, ImageSize -> 864], "Out[47]="}}|>, 
   <|"Code" -> "Zmatrix = makematricesbzvc[1, bvc]\nx1 = \
makematricesbzvc[number[d[1]], bvc]", "Reset" -> False, 
    "InLabel" -> "In[48]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"-", "2"}], ",", 
                   "0"}], "}"}], ",", RowBox[{"{", RowBox[{"{", "1", "}"}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", RowBox[
                    {"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                    "2"]}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", 
                   RowBox[{"-", "1"}]}], "}"}], ",", RowBox[{"{", 
                 RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0", 
                       ",", "0", ",", "0"}], "}"}], ",", RowBox[{"{", 
                     RowBox[{"0", ",", "1", ",", "0", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "0", ",", "1", ",", "0"}], 
                     "}"}], ",", RowBox[{"{", RowBox[{"0", ",", "0", ",", 
                       "0", ",", "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                       "0"}], "}"}], ",", RowBox[{"{", RowBox[{"0", ",", 
                       "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}]}], 
         "}"}], "Out[48]="}, {"Output", 
       RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"-", "2"}], ",", "0"}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", "0", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                    "2"]}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", 
                   RowBox[{"-", "1"}]}], "}"}], ",", RowBox[{"{", 
                 RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0", 
                       ",", "0", ",", "0"}], "}"}], ",", RowBox[{"{", 
                     RowBox[{"0", ",", "1", ",", "0", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "0", ",", "1", ",", "0"}], 
                     "}"}], ",", RowBox[{"{", RowBox[{"0", ",", "0", ",", 
                       "0", ",", "0"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", 
                       "0"}], "}"}], ",", RowBox[{"{", RowBox[{"0", ",", 
                       "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "2", "}"}], "}"}]}], "}"}]}], 
         "}"}], "Out[49]="}}|>, 
   <|"Code" -> "tdtr1FAST[eig, Zmatrix]\ntdtr1expr[eig2, 1]", 
    "Reset" -> False, "InLabel" -> "In[50]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.5`"}], " ", 
              "beta"}]]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", 
              "beta"}]]}], "+", RowBox[{"4.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", 
              "beta"}]]}], "+", RowBox[{"0.9999999999999999`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], 
         "+", RowBox[{"0.9999999999999999`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{"0.1499999999999999`", " ", 
              "beta"}]]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]]}]}], "Out[50]="}, 
      {"Output", RowBox[{RowBox[{"1.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.5`"}], " ", 
              "beta"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], 
         "+", RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[
                      {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[
                      {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
               RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                    {RowBox[{"0.7071067811865476`", "\[VeryThinSpace]"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}], "-", RowBox[
                {"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                    {RowBox[{"-", "0.7071067811865474`"}], "+", RowBox[
                      {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
               RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                    {RowBox[{"0.7071067811865474`", "\[VeryThinSpace]"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}], "+", RowBox[
                {"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                    {RowBox[{"0.7071067811865476`", "\[VeryThinSpace]"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"1.`", 
                       "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                       "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"1.`", 
                       "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                       "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"1.`", 
                       "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                       "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          "0.`", "]"}]}], "]"}]}], ")"}]}]}], ")"}]}]}], 
       "Out[51]="}}|>, 
   <|"Code" -> "tdtr1FAST[eig, x1]\ntdtr1expr[eig2, number[d[1]]]", 
    "Reset" -> False, "InLabel" -> "In[52]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]]}], "+", 
         RowBox[{"4.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]]}], "+", 
         RowBox[{"0.9999999999999999`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], " ", 
              "beta"}]]}], "+", RowBox[{"2", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], 
         "+", RowBox[{"0.9999999999999999`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{"0.1499999999999999`", " ", 
              "beta"}]]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]]}]}], "Out[52]="}, 
      {"Output", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[
                      {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[
                      {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"2.`", "\[VeryThinSpace]"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "-", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"scalarproductvc", "[", 
                 RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                     RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                 "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                  {TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                     RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                 "]"}]}], ")"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "2.`"}], "+", RowBox[
                      {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "-", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"scalarproductvc", "[", 
                 RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                     RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                 "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                  {TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                     RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                 "]"}]}], ")"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"0.1499999999999999`", 
              " ", "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                 " ", RowBox[{"(", RowBox[{RowBox[{"0.7071067811865476`", 
                       "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                       "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}], "-", RowBox[{"0.7071067811865474`", 
                 " ", RowBox[{"(", RowBox[{RowBox[{"-", 
                       "0.7071067811865474`"}], "+", RowBox[
                      {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
               RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                    {RowBox[{"0.7071067811865474`", "\[VeryThinSpace]"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}], "+", RowBox[{"0.7071067811865476`", 
                 " ", RowBox[{"(", RowBox[{RowBox[{"0.7071067811865476`", 
                       "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                       "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"-", "2.`"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"scalarproductvc", "[", 
                 RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                     RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                 "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                  {TagBox[RowBox[{TagBox[StyleBox[
                        "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                         RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                        "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                        FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                         FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                       StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                         RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                        "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                        "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                     RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                 "]"}]}], ")"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], 
              " ", "beta"}]], " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                 RowBox[{"(", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
                     "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
               RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"1.`", 
                       "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                       "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}], "+", RowBox[{"scalarproductvc", "[", RowBox[
                        {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"d", 
                          RowBox[{"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"d", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                          "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], ",", "0.`"}], "]"}]}], 
                       "]"}]}], ")"}]}]}], ")"}]}]}], "Out[53]="}}|>, 
   <|"Code" -> "makeallmatricesbzvc[1, bvc]\n% /. {{qn1_?VectorQ, \
qn2_?VectorQ}, mat_?ArrayQ} :> {qn1, mat}\nmakematricesbzvc[1, bvc]", 
    "Reset" -> False, "InLabel" -> "In[54]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{RowBox[{"-", "2"}], ",", "0"}], 
                     "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"-", "2"}], 
                       ",", "0"}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {RowBox[{"-", "1"}], ",", RowBox[{"-", FractionBox["1", 
                          "2"]}]}], "}"}], ",", RowBox[{"{", RowBox[
                      {RowBox[{"-", "1"}], ",", RowBox[{"-", FractionBox["1", 
                          "2"]}]}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], 
                       ",", FractionBox["1", "2"]}], "}"}], ",", RowBox[
                    {"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                        "2"]}], "}"}]}], "}"}], ",", RowBox[{"{", 
                 RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"0", ",", RowBox[{"-", "1"}]}], 
                     "}"}], ",", RowBox[{"{", RowBox[{"0", ",", RowBox[
                        {"-", "1"}]}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"0", ",", "0"}], "}"}], ",", RowBox[{"{", RowBox[
                      {"0", ",", "0"}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0", ",", "0", 
                       ",", "0"}], "}"}], ",", RowBox[{"{", RowBox[{"0", ",", 
                       "1", ",", "0", ",", "0"}], "}"}], ",", RowBox[
                    {"{", RowBox[{"0", ",", "0", ",", "1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "0", ",", "0", ",", 
                       "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"0", ",", "1"}], "}"}], ",", RowBox[{"{", RowBox[
                      {"0", ",", "1"}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"1", ",", RowBox[{"-", FractionBox["1", "2"]}]}], 
                     "}"}], ",", RowBox[{"{", RowBox[{"1", ",", RowBox[
                        {"-", FractionBox["1", "2"]}]}], "}"}]}], "}"}], ",", 
               RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], 
                     "}"}], ",", RowBox[{"{", RowBox[{"0", ",", "1"}], 
                     "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"1", ",", FractionBox["1", "2"]}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], 
                     "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}]}], "}"}], ",", 
               RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}]}], "}"}], 
       "Out[54]="}, {"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"-", "2"}], ",", "0"}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                    "2"]}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", 
                   RowBox[{"-", "1"}]}], "}"}], ",", RowBox[{"{", 
                 RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0", 
                       ",", "0", ",", "0"}], "}"}], ",", RowBox[{"{", 
                     RowBox[{"0", ",", "1", ",", "0", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "0", ",", "1", ",", "0"}], 
                     "}"}], ",", RowBox[{"{", RowBox[{"0", ",", "0", ",", 
                       "0", ",", "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                       "0"}], "}"}], ",", RowBox[{"{", RowBox[{"0", ",", 
                       "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}]}], 
         "}"}], "Out[55]="}, {"Output", 
       RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"-", "2"}], ",", "0"}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                    "2"]}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", 
                   RowBox[{"-", "1"}]}], "}"}], ",", RowBox[{"{", 
                 RowBox[{"{", "1", "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0", 
                       ",", "0", ",", "0"}], "}"}], ",", RowBox[{"{", 
                     RowBox[{"0", ",", "1", ",", "0", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "0", ",", "1", ",", "0"}], 
                     "}"}], ",", RowBox[{"{", RowBox[{"0", ",", "0", ",", 
                       "0", ",", "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "}"}]}], "}"}], ",", RowBox[{"{", RowBox[
              {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                       "0"}], "}"}], ",", RowBox[{"{", RowBox[{"0", ",", 
                       "1"}], "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"{", "1", "}"}], "}"}]}], "}"}]}], 
         "}"}], "Out[56]="}}|>, 
   <|"Code" -> "cmat = makeallmatricesbzvc[c[CR, 1, UP], bvc]", 
    "Reset" -> False, "InLabel" -> "In[57]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox[
                        "1", "2"]}], "}"}], ",", RowBox[{"{", RowBox[
                      {RowBox[{"-", "2"}], ",", "0"}], "}"}]}], "}"}], ",", 
               RowBox[{"{", RowBox[{RowBox[{"{", "0", "}"}], ",", 
                   RowBox[{"{", "1", "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"0", ",", "0"}], "}"}], ",", RowBox[{"{", RowBox[
                      {RowBox[{"-", "1"}], ",", RowBox[{"-", FractionBox["1", 
                          "2"]}]}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
                   ",", RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox[
                        "1", "2"]}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", RowBox[{"-", FractionBox[
                          "1", "2"]}]}], "}"}], ",", RowBox[{"{", RowBox[
                      {"0", ",", RowBox[{"-", "1"}]}], "}"}]}], "}"}], ",", 
               RowBox[{"{", RowBox[{RowBox[{"{", "0", "}"}], ",", 
                   RowBox[{"{", "1", "}"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"1", ",", FractionBox["1", "2"]}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}]}], "}"}], ",", 
               RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", "0", ",", 
                       "0", ",", "0"}], "}"}], ",", RowBox[{"{", RowBox[
                      {"0", ",", "1", ",", "0", ",", "0"}], "}"}]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], ",", 
                   RowBox[{"{", RowBox[{"1", ",", RowBox[{"-", FractionBox[
                          "1", "2"]}]}], "}"}]}], "}"}], ",", RowBox[
                {"{", RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], "}"}]}], 
             "}"}]}], "}"}], "Out[57]="}}|>, 
   <|"Code" -> 
     "spectral2FAST[eig, cmat]\nExpand @ spectral2expr[eig2, c[CR, 1, UP]]", 
    "Reset" -> False, "InLabel" -> "In[58]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
         RowBox[{"0.4999999999999998`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{"0.1499999999999999`", " ", "beta"}]], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.8500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"0.4999999999999998`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{"1.`", " ", "beta"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.8500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.4999999999999998`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"0.4999999999999998`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], " ", 
              "beta"}]], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.95`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"1.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"4.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"0.5000000000000001`", 
           " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.5`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.05`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"0.5000000000000001`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], 
              " ", "beta"}]], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.15`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"0.5000000000000001`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.1499999999999999`", 
              " ", "beta"}]], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.15`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}]}], "Out[58]="}, {"Output", 
       RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "2.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "-", RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.65`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"0.1499999999999999`", 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.7071067811865476`", " ", RowBox[
                   {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                        {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "-", RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.65`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "+", RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.7071067811865474`", " ", RowBox[
                   {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                        {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "+", RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "-", RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.15`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.1499999999999999`", 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.7071067811865476`", " ", RowBox[
                   {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                        {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "-", RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.15`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.05`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.05`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.05`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.05`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                 {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "1.`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"1.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "1.`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.95`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.95`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "+", RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.95`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.7071067811865474`", " ", RowBox[
                   {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                        {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "+", RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.95`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.95`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.95`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.8500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.8500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.8500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.8500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "-", RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.6499999999999999`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "-", RowBox[
                 {"0.7071067811865474`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.6499999999999999`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.6499999999999999`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.6499999999999999`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.55`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"1.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                 {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.55`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.55`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.55`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.5`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.5`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], 
              "/", "20"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.7071067811865474`", " ", RowBox[
                   {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                        {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "+", RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.7071067811865474`", " ", RowBox[
                   {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                        {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], "+", RowBox[
                 {"0.7071067811865476`", " ", RowBox[{"scalarproductvc", "[", 
                    RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.05`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"-", "0.45`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"2", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "beta"}], 
              "/", "20"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", "0.45`"}], "+", 
               "omega"}], "]"}]}], "+", RowBox[{"1.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.1499999999999999`", 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.3500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.3500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.3500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.3500000000000001`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.1999999999999999`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"-", 
                 "0.1999999999999999`"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", 
         RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "-", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"4", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "-", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"4.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"4", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"4.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"4", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"4.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"4", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865474`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"4.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"4", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"4.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"4.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.1999999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.1999999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865474`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.1999999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865474`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.1999999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.1999999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.1999999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.3500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.3500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.5`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"0.5`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.55`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.55`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865474`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.55`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.55`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.55`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.55`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.6499999999999999`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"-", "1.`"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.8500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"-", "1.`"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.8500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865476`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.8500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "-", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.8500000000000001`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.7071067811865474`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.7071067811865474`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"0.95`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"1.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "-", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"1.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", "[", 
                RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"-", "1.`"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"1.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[{"scalarproductvc", 
                  "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"2.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "1.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                    {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"2.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{"scalarproductvc", 
                "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                    RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], ",", "0.`"}], "]"}]}], "]"}], 
              "]"}], "2"], " ", RowBox[{"Delta", "[", 
             RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], "+", "omega"}], 
             "]"}]}], "+", RowBox[{"1.`", " ", SuperscriptBox[
            "\[ExponentialE]", RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                 {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"1.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[{"-", "0.5`"}], 
              " ", "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865474`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"-", "1.`"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"-", "1.`"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"0.7071067811865474`", 
                  " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"0.7071067811865474`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}], "+", 
                RowBox[{"0.7071067811865476`", " ", RowBox[{"(", RowBox[
                     {RowBox[{"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"-", "1.`"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"-", "1.`"}], "+", RowBox[{"scalarproductvc", 
                  "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "beta"}], "/", "20"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"1.`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.05`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.15`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.15`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.7071067811865476`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.15`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.7071067811865476`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.15`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.05`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.45`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "-", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "-", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "-", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "0.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "-", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "-", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.65`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"1.65`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.65`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"0.1499999999999999`", " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"1.65`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", 
              "beta"}]], " ", SuperscriptBox[RowBox[{"Abs", "[", 
              RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], "+", 
                RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[{"0.`", 
                        "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", 
                        "[", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"1.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", RowBox[{"1.`", " ", 
           SuperscriptBox["\[ExponentialE]", RowBox[{"0.5`", " ", "beta"}]], 
           " ", SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[
                 {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                 {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"2.`", "\[VeryThinSpace]"}], 
               "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"1.`", " ", 
                  RowBox[{"(", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                      "+", RowBox[{"scalarproductvc", "[", RowBox[
                         {TagBox[RowBox[{TagBox[StyleBox[
                          "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"1.`", " ", RowBox[{"(", RowBox[{RowBox[
                       {"0.`", "\[VeryThinSpace]"}], "+", RowBox[
                       {"scalarproductvc", "[", RowBox[{TagBox[RowBox[
                          {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                          FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                          StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                          "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                          StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                          1, 0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                          "0.`"}], "]"}]}], "]"}]}], ")"}]}]}], "]"}], "2"], 
           " ", RowBox[{"Delta", "[", RowBox[{RowBox[{"2.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{RowBox[{"-", "1.5`"}], " ", "beta"}]], " ", 
           SuperscriptBox[RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", 
                  "\[VeryThinSpace]"}], "+", RowBox[{"scalarproductvc", "[", 
                  RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"2.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}], "+", 
         RowBox[{"2.`", " ", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"1.`", " ", "beta"}]], " ", SuperscriptBox[
            RowBox[{"Abs", "[", RowBox[{RowBox[{"0.`", "\[VeryThinSpace]"}], 
                "+", RowBox[{"scalarproductvc", "[", RowBox[
                   {TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], ",", RowBox[{"ap", "[", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                          {"1", TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                          "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                        "0.`"}], "]"}]}], "]"}]}], "]"}], "2"], " ", 
           RowBox[{"Delta", "[", RowBox[{RowBox[{"2.5`", 
                 "\[VeryThinSpace]"}], "+", "omega"}], "]"}]}]}], 
       "Out[59]="}}|>, <|"Code" -> "calculateSetup[evl, spl]", 
    "Reset" -> False, "InLabel" -> "In[60]:=", "Cells" -> {}|>, 
   <|"Code" -> "values = {};\nScan[(doit[#, calculateFAST]) &, Table[x, {x, \
-0.4, 0.4, 0.02}]]", "Reset" -> False, "InLabel" -> "In[61]:=", 
    "Cells" -> {}|>, 
   <|"Code" -> "MatrixForm @ Map[{#, expvresults[#]} &, values]", 
    "Reset" -> False, "InLabel" -> "In[63]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[{"(", "\[NoBreak]", 
          GridBox[{{RowBox[{"-", "0.4`"}], RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", 
                 "1.999999999993056`", ",", "3.999999999979168`", ",", "0"}], 
               "}"}]}, {RowBox[{"-", "0.38`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.9999999999486908`", ",", 
                 "3.999999999846072`", ",", "0"}], "}"}]}, 
            {RowBox[{"-", "0.36000000000000004`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.9999999996208722`", ",", 
                 "3.999999998862616`", ",", RowBox[{"-", 
                   "2.8434601535280756`*^-10"}]}], "}"}]}, 
            {RowBox[{"-", "0.34`"}], RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "1.9999999971986022`", ",", "3.9999999915958058`", ",", 
                 RowBox[{"-", "2.1010486538599985`*^-9"}]}], "}"}]}, 
            {RowBox[{"-", "0.32`"}], RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "1.9999999793003116`", ",", "3.999999937900935`", ",", 
                 RowBox[{"-", "1.552476609208748`*^-8"}]}], "}"}]}, 
            {RowBox[{"-", "0.30000000000000004`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.9999998470488622`", ",", 
                 "3.999999541146587`", ",", RowBox[{"-", 
                   "1.1471335240620089`*^-7"}]}], "}"}]}, 
            {RowBox[{"-", "0.28`"}], RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "1.9999988698365667`", ",", "3.9999966095097004`", ",", 
                 RowBox[{"-", "8.476225679176883`*^-7"}]}], "}"}]}, 
            {RowBox[{"-", "0.26`"}], RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", 
                 "1.9999916492192893`", ",", "3.999974947657868`", ",", 
                 RowBox[{"-", "6.263085481342585`*^-6"}]}], "}"}]}, 
            {RowBox[{"-", "0.24000000000000002`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.9999382989048353`", ",", 
                 "3.999814896714506`", ",", RowBox[{"-", 
                   "0.00004627582099209784`"}]}], "}"}]}, 
            {RowBox[{"-", "0.22000000000000003`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.999544266801847`", ",", 
                 "3.9986328004055407`", ",", RowBox[{"-", 
                   "0.0003417998957967496`"}]}], "}"}]}, 
            {RowBox[{"-", "0.2`"}], RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "1.9966423383528051`", ",", "3.9899270150584156`", ",", 
                 RowBox[{"-", "0.002518246214634162`"}]}], "}"}]}, 
            {RowBox[{"-", "0.18000000000000002`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.9757111021741953`", ",", 
                 "3.9271333065225864`", ",", RowBox[{"-", 
                   "0.018216673219163863`"}]}], "}"}]}, 
            {RowBox[{"-", "0.16000000000000003`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.844637595691594`", ",", 
                 "3.5339127870748035`", ",", RowBox[{"-", 
                   "0.11652180227061103`"}]}], "}"}]}, 
            {RowBox[{"-", "0.14`"}], RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "1.4238831137237165`", ",", "2.271649341171736`", ",", 
                 RowBox[{"-", "0.43208766114437663`"}]}], "}"}]}, 
            {RowBox[{"-", "0.12`"}], RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "1.0905570009742829`", ",", "1.2716710029296863`", ",", 
                 RowBox[{"-", "0.6820822436406547`"}]}], "}"}]}, 
            {RowBox[{"-", "0.10000000000000003`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.013296708848835`", ",", 
                 "1.0398901266013174`", ",", RowBox[{"-", 
                   "0.7400274622210229`"}]}], "}"}]}, 
            {RowBox[{"-", "0.08000000000000002`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.0018204436547649`", ",", 
                 "1.005461331374023`", ",", RowBox[{"-", 
                   "0.748634660779426`"}]}], "}"}]}, {RowBox[{"-", "0.06`"}], 
             RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "1.0002467571852494`", ",", "1.000740274588024`", ",", 
                 RowBox[{"-", "0.749814923654921`"}]}], "}"}]}, 
            {RowBox[{"-", "0.040000000000000036`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.0000333910800314`", ",", 
                 "1.0001001956505309`", ",", RowBox[{"-", 
                   "0.7499749336988947`"}]}], "}"}]}, 
            {RowBox[{"-", "0.020000000000000018`"}], RowBox[{"{", RowBox[
                {"1.`", ",", "1.`", ",", "1.0000044378396027`", ",", 
                 "1.0000134791155537`", ",", RowBox[{"-", 
                   "0.7499965412393065`"}]}], "}"}]}, 
            {"0.`", RowBox[{"{", RowBox[{"1", ",", "1.`", ",", "1", ",", 
                 "1.0000012236077773`", ",", RowBox[{"-", 
                   "0.7499990761107137`"}]}], "}"}]}, 
            {"0.019999999999999962`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.9999955621603973`", ",", "0.9999957277571427`", ",", 
                 RowBox[{"-", "0.7499965412393065`"}]}], "}"}]}, 
            {"0.03999999999999998`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.9999666089199687`", ",", "0.9999666313304054`", ",", 
                 RowBox[{"-", "0.7499749336988947`"}]}], "}"}]}, 
            {"0.06`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "0.9997532428147505`", ",", "0.9997532458470262`", ",", 
                 RowBox[{"-", "0.749814923654921`"}]}], "}"}]}, 
            {"0.07999999999999996`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.998179556345235`", ",", "0.998179556754963`", ",", 
                 RowBox[{"-", "0.748634660779426`"}]}], "}"}]}, 
            {"0.09999999999999998`", RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", 
                 "0.9867032911511653`", ",", "0.9867032912059784`", ",", 
                 RowBox[{"-", "0.7400274622210229`"}]}], "}"}]}, 
            {"0.12`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "0.9094429990257171`", ",", "0.9094429990325545`", ",", 
                 RowBox[{"-", "0.6820822436406547`"}]}], "}"}]}, 
            {"0.14`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "0.5761168862762833`", ",", "0.5761168862768695`", ",", 
                 RowBox[{"-", "0.43208766114437663`"}]}], "}"}]}, 
            {"0.16000000000000003`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.1553624043084059`", ",", "0.1553624043084273`", ",", 
                 RowBox[{"-", "0.11652180227061103`"}]}], "}"}]}, 
            {"0.17999999999999994`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.02428889782580512`", ",", "0.024288897825805573`", 
                 ",", RowBox[{"-", "0.018216673219164047`"}]}], "}"}]}, 
            {"0.19999999999999996`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.0033576616471948633`", ",", "0.003357661647194871`", 
                 ",", RowBox[{"-", "0.002518246214634171`"}]}], "}"}]}, 
            {"0.21999999999999997`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "0.000455733198153014`", ",", 
                 "0.00045573319815301423`", ",", RowBox[{"-", 
                   "0.000341799895796752`"}]}], "}"}]}, 
            {"0.24`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "0.00006170109516483242`", ",", "0.00006170109516483243`", 
                 ",", RowBox[{"-", "0.000046275820992098`"}]}], "}"}]}, 
            {"0.26`", RowBox[{"{", RowBox[{"0.9999999999999999`", ",", 
                 "0.9999999999999999`", ",", "8.350780710639082`*^-6", ",", 
                 "8.350780710639082`*^-6", ",", RowBox[{"-", 
                   "6.263085481342585`*^-6"}]}], "}"}]}, 
            {"0.28`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "1.130163433208013`*^-6", ",", "1.130163433208013`*^-6", 
                 ",", RowBox[{"-", "8.476225679176883`*^-7"}]}], "}"}]}, 
            {"0.30000000000000004`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "1.5295113780262438`*^-7", ",", 
                 "1.5295113780262438`*^-7", ",", RowBox[{"-", 
                   "1.1471335240620089`*^-7"}]}], "}"}]}, 
            {"0.31999999999999995`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "2.0699688293444327`*^-8", ",", 
                 "2.0699688293444327`*^-8", ",", RowBox[{"-", 
                   "1.5524766092087533`*^-8"}]}], "}"}]}, 
            {"0.33999999999999997`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", 
                 ",", "2.8013982282431135`*^-9", ",", 
                 "2.8013982282431135`*^-9", ",", RowBox[{"-", 
                   "2.1010486538599985`*^-9"}]}], "}"}]}, 
            {"0.36`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", 
                 "3.791280235961772`*^-10", ",", "3.791280235961772`*^-10", 
                 ",", RowBox[{"-", "2.843460153528096`*^-10"}]}], "}"}]}, 
            {"0.38`", RowBox[{"{", RowBox[{"1.`", ",", "1.`", ",", "0", ",", 
                 "0", ",", "0"}], "}"}]}, {"0.4`", RowBox[{"{", RowBox[
                {"0.9999999999999999`", ",", "0.9999999999999999`", ",", "0", 
                 ",", "0", ",", "0"}], "}"}]}}, RowSpacings -> 1, 
           ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[63]//MatrixForm="}}|>, <|"Code" -> "scale = 0.03;\npts = \
Map[specresults[#] /. rule[#] &, values];\npts1 = pointswithsize @  pts[[All, \
1]];\npts2 = pointswithsize @  pts[[All, 2]];\nGraphicsRow[{Graphics[pts1, \
Frame -> True], Graphics[pts2, Frame -> True]}, ImageSize -> 12 72]", 
    "Reset" -> False, "InLabel" -> "In[64]:=", 
    "Cells" -> {{"Output", GraphicsBox[
        {{}, {{InsetBox[GraphicsBox[{{RGBColor[0.499999999996528, 0, 
                0.500000000003472], PointSize[0.01499999999989584], PointBox[
                {-0.4, -0.5}]}, {RGBColor[0.499999999996528, 0, 
                0.500000000003472], PointSize[0.01499999999989584], PointBox[
                {-0.4, 0.5}]}, {RGBColor[0.4999999999743453, 0, 
                0.5000000000256547], PointSize[0.014999999999230358], 
               PointBox[{-0.38, -0.5}]}, {RGBColor[0.4999999999743453, 0, 
                0.5000000000256547], PointSize[0.014999999999230358], 
               PointBox[{-0.38, 0.5}]}, {RGBColor[1.8956401062592567*^-10, 0, 
                0.999999999810436], PointSize[5.68692031877777*^-12], 
               PointBox[{-0.36000000000000004, -0.6499999999999999}]}, 
              {RGBColor[0.499999999810436, 0, 0.5000000001895639], PointSize[
                0.01499999999431308], PointBox[{-0.36000000000000004, 
                 -0.5}]}, {RGBColor[0.499999999810436, 0, 
                0.5000000001895639], PointSize[0.01499999999431308], PointBox[
                {-0.36000000000000004, 0.5}]}, {RGBColor[
                1.8956401062592554*^-10, 0, 0.999999999810436], PointSize[
                5.686920318777766*^-12], PointBox[{-0.36000000000000004, 
                 0.6499999999999999}]}, {RGBColor[1.4006991054603893*^-9, 0, 
                0.9999999985993009], PointSize[4.2020973163811676*^-11], 
               PointBox[{-0.34, -0.6499999999999999}]}, {RGBColor[
                0.49999999859930094, 0, 0.5000000014006991], PointSize[
                0.014999999957979028], PointBox[{-0.34, -0.5}]}, 
              {RGBColor[0.49999999859930094, 0, 0.5000000014006991], 
               PointSize[0.014999999957979028], PointBox[{-0.34, 0.5}]}, 
              {RGBColor[1.4006991054603882*^-9, 0, 0.9999999985993009], 
               PointSize[4.2020973163811643*^-11], PointBox[{-0.34, 
                 0.6499999999999999}]}, {RGBColor[1.0349844082724278*^-8, 0, 
                0.9999999896501559], PointSize[3.104953224817283*^-10], 
               PointBox[{-0.32, -0.6499999999999999}]}, {RGBColor[
                0.49999998965015585, 0, 0.5000000103498441], PointSize[
                0.014999999689504676], PointBox[{-0.32, -0.5}]}, 
              {RGBColor[0.49999998965015585, 0, 0.5000000103498441], 
               PointSize[0.014999999689504676], PointBox[{-0.32, 0.5}]}, 
              {RGBColor[1.034984408272427*^-8, 0, 0.9999999896501559], 
               PointSize[3.104953224817281*^-10], PointBox[{-0.32, 
                 0.6499999999999999}]}, {RGBColor[7.647556842842853*^-8, 0, 
                0.9999999235244316], PointSize[2.294267052852856*^-9], 
               PointBox[{-0.30000000000000004, -0.6499999999999999}]}, 
              {RGBColor[0.4999999235244311, 0, 0.5000000764755689], PointSize[
                0.014999997705732933], PointBox[{-0.30000000000000004, 
                 -0.5}]}, {RGBColor[0.4999999235244311, 0, 
                0.5000000764755689], PointSize[0.014999997705732933], 
               PointBox[{-0.30000000000000004, 0.5}]}, {RGBColor[
                7.647556842842848*^-8, 0, 0.9999999235244316], PointSize[
                2.294267052852854*^-9], PointBox[{-0.30000000000000004, 
                 0.6499999999999999}]}, {RGBColor[5.65081713109846*^-7, 0, 
                0.9999994349182869], PointSize[1.695245139329538*^-8], 
               PointBox[{-0.28, -0.6499999999999999}]}, {RGBColor[
                0.4999994349182834, 0, 0.5000005650817165], PointSize[
                0.014999983047548501], PointBox[{-0.28, -0.5}]}, 
              {RGBColor[0.4999994349182834, 0, 0.5000005650817165], PointSize[
                0.014999983047548501], PointBox[{-0.28, 0.5}]}, 
              {RGBColor[5.650817131098457*^-7, 0, 0.9999994349182869], 
               PointSize[1.695245139329537*^-8], PointBox[{-0.28, 
                 0.6499999999999999}]}, {RGBColor[4.17539032950118*^-6, 0, 
                0.9999958246096705], PointSize[1.252617098850354*^-7], 
               PointBox[{-0.26, -0.6499999999999999}]}, {RGBColor[
                0.49999582460964465, 0, 0.5000041753903554], PointSize[
                0.01499987473828934], PointBox[{-0.26, -0.5}]}, 
              {RGBColor[0.49999582460964465, 0, 0.5000041753903554], 
               PointSize[0.01499987473828934], PointBox[{-0.26, 0.5}]}, 
              {RGBColor[4.175390329501177*^-6, 0, 0.9999958246096705], 
               PointSize[1.2526170988503532*^-7], PointBox[{-0.26, 
                 0.6499999999999999}]}, {RGBColor[0.00003085054739165296, 0, 
                0.9999691494526084], PointSize[9.255164217495887*^-7], 
               PointBox[{-0.24000000000000002, -0.6499999999999999}]}, 
              {RGBColor[0.4999691494524176, 0, 0.5000308505475823], PointSize[
                0.014999074483572527], PointBox[{-0.24000000000000002, 
                 -0.5}]}, {RGBColor[0.4999691494524176, 0, 
                0.5000308505475823], PointSize[0.014999074483572527], 
               PointBox[{-0.24000000000000002, 0.5}]}, {RGBColor[
                0.00003085054739165294, 0, 0.9999691494526084], PointSize[
                9.255164217495881*^-7], PointBox[{-0.24000000000000002, 
                 0.6499999999999999}]}, {RGBColor[0.00022786659766750125, 0, 
                0.9997721334023325], PointSize[6.835997930025038*^-6], 
               PointBox[{-0.22000000000000003, -0.6499999999999999}]}, 
              {RGBColor[0.49977213340092347, 0, 0.5002278665990765], 
               PointSize[0.014993164002027704], PointBox[
                {-0.22000000000000003, -0.5}]}, {RGBColor[
                0.49977213340092347, 0, 0.5002278665990765], PointSize[
                0.014993164002027704], PointBox[{-0.22000000000000003, 
                 0.49999999999999994}]}, {RGBColor[0.0002278665976675011, 0, 
                0.9997721334023325], PointSize[6.8359979300250325*^-6], 
               PointBox[{-0.22000000000000003, 0.6499999999999999}]}, 
              {RGBColor[0.0016788308132164372, 0, 0.9983211691867836], 
               PointSize[0.000050364924396493116], PointBox[{-0.2, 
                 -0.6499999999999999}]}, {RGBColor[0.49832116917640257, 0, 
                0.5016788308235974], PointSize[0.014949635075292076], 
               PointBox[{-0.2, -0.5}]}, {RGBColor[0.49832116917640257, 0, 
                0.5016788308235974], PointSize[0.014949635075292076], 
               PointBox[{-0.2, 0.49999999999999994}]}, {RGBColor[
                0.0016788308132164361, 0, 0.9983211691867836], PointSize[
                0.00005036492439649308], PointBox[{-0.2, 
                 0.6499999999999999}]}, {RGBColor[0.01214444883780749, 0, 
                0.9878555511621925], PointSize[0.0003643334651342247], 
               PointBox[{-0.18000000000000002, -0.6499999999999999}]}, 
              {RGBColor[0.4878555510870978, 0, 0.5121444489129021], PointSize[
                0.014635666532612935], PointBox[{-0.18000000000000002, 
                 -0.5}]}, {RGBColor[0.4878555510870978, 0, 
                0.5121444489129021], PointSize[0.014635666532612935], 
               PointBox[{-0.18000000000000002, 0.5}]}, {RGBColor[
                0.012144448837807482, 0, 0.9878555511621925], PointSize[
                0.00036433346513422443], PointBox[{-0.18000000000000002, 
                 0.6499999999999999}]}, {RGBColor[0.07768120167385362, 0, 
                0.9223187983261464], PointSize[0.0023304360502156085], 
               PointBox[{-0.16000000000000003, -0.6499999999999999}]}, 
              {RGBColor[0.4223187978458077, 0, 0.5776812021541923], PointSize[
                0.012669563935374231], PointBox[{-0.16000000000000003, 
                 -0.5}]}, {RGBColor[4.803386706763347*^-10, 0, 
                0.9999999995196613], PointSize[1.441016012029004*^-11], 
               PointBox[{-0.16000000000000003, -0.45}]}, {RGBColor[
                4.803386706763348*^-10, 0, 0.9999999995196613], PointSize[
                1.4410160120290043*^-11], PointBox[{-0.16000000000000003, 
                 0.45}]}, {RGBColor[0.4223187978458077, 0, 
                0.5776812021541923], PointSize[0.012669563935374231], 
               PointBox[{-0.16000000000000003, 0.5}]}, {RGBColor[
                0.07768120167385356, 0, 0.9223187983261465], PointSize[
                0.002330436050215607], PointBox[{-0.16000000000000003, 
                 0.6499999999999999}]}, {RGBColor[0.2880584413566506, 0, 
                0.7119415586433494], PointSize[0.008641753240699518], 
               PointBox[{-0.14, -0.6499999999999999}]}, {RGBColor[
                0.21194155686215135, 0, 0.7880584431378487], PointSize[
                0.00635824670586454], PointBox[{-0.14, -0.5}]}, 
              {RGBColor[1.781198099628811*^-9, 0, 0.9999999982188019], 
               PointSize[5.343594298886433*^-11], PointBox[{-0.14, -0.45}]}, 
              {RGBColor[1.7811980996288112*^-9, 0, 0.9999999982188019], 
               PointSize[5.3435942988864335*^-11], PointBox[{-0.14, 0.45}]}, 
              {RGBColor[0.21194155686215135, 0, 0.7880584431378487], 
               PointSize[0.00635824670586454], PointBox[{-0.14, 0.5}]}, 
              {RGBColor[0.28805844135665043, 0, 0.7119415586433495], 
               PointSize[0.008641753240699513], PointBox[{-0.14, 
                 0.6499999999999999}]}, {RGBColor[0.4547214966976876, 0, 
                0.5452785033023124], PointSize[0.013641644900930627], 
               PointBox[{-0.12, -0.6499999999999999}]}, {RGBColor[
                0.04527850049056009, 0, 0.95472149950944], PointSize[
                0.0013583550147168028], PointBox[{-0.12, -0.5}]}, 
              {RGBColor[2.811752580357388*^-9, 0, 0.9999999971882474], 
               PointSize[8.435257741072164*^-11], PointBox[{-0.12, -0.45}]}, 
              {RGBColor[2.8117525803573886*^-9, 0, 0.9999999971882474], 
               PointSize[8.435257741072165*^-11], PointBox[{-0.12, 0.45}]}, 
              {RGBColor[0.04527850049056009, 0, 0.95472149950944], PointSize[
                0.0013583550147168028], PointBox[{-0.12, 0.5}]}, 
              {RGBColor[0.45472149669768724, 0, 0.5452785033023128], 
               PointSize[0.013641644900930616], PointBox[{-0.12, 
                 0.6499999999999999}]}, {RGBColor[0.49335164249755575, 0, 
                0.5066483575024443], PointSize[0.014800549274926671], 
               PointBox[{-0.10000000000000003, -0.6499999999999999}]}, 
              {RGBColor[0.006648354451823944, 0, 0.993351645548176], 
               PointSize[0.00019945063355471831], PointBox[
                {-0.10000000000000003, -0.5}]}, {RGBColor[
                3.0506205752095738*^-9, 0, 0.9999999969493795], PointSize[
                9.151861725628721*^-11], PointBox[{-0.10000000000000003, 
                 -0.45}]}, {RGBColor[3.050620575209574*^-9, 0, 
                0.9999999969493795], PointSize[9.151861725628722*^-11], 
               PointBox[{-0.10000000000000003, 0.45}]}, {RGBColor[
                0.006648354451823944, 0, 0.993351645548176], PointSize[
                0.00019945063355471831], PointBox[{-0.10000000000000003, 
                 0.5}]}, {RGBColor[0.49335164249755536, 0, 
                0.5066483575024446], PointSize[0.014800549274926661], 
               PointBox[{-0.10000000000000003, 0.6499999999999999}]}, 
              {RGBColor[0.4990897748816516, 0, 0.5009102251183484], PointSize[
                0.014972693246449549], PointBox[{-0.08000000000000002, 
                 -0.6499999999999999}]}, {RGBColor[0.0009102220322464764, 0, 
                0.9990897779677536], PointSize[0.00002730666096739429], 
               PointBox[{-0.08000000000000002, -0.5}]}, {RGBColor[
                3.086102092258108*^-9, 0, 0.999999996913898], PointSize[
                9.258306276774323*^-11], PointBox[{-0.08000000000000002, 
                 -0.45}]}, {RGBColor[3.0861020922581087*^-9, 0, 
                0.999999996913898], PointSize[9.258306276774325*^-11], 
               PointBox[{-0.08000000000000002, 0.45}]}, {RGBColor[
                0.0009102220322464764, 0, 0.9990897779677536], PointSize[
                0.00002730666096739429], PointBox[{-0.08000000000000002, 
                 0.5}]}, {RGBColor[0.4990897748816513, 0, 
                0.5009102251183487], PointSize[0.014972693246449538], 
               PointBox[{-0.08000000000000002, 0.6499999999999999}]}, 
              {RGBColor[0.4998766168002701, 0, 0.5001233831997298], PointSize[
                0.014996298504008103], PointBox[{-0.06, 
                 -0.6499999999999999}]}, {RGBColor[0.00012338010876259878, 0, 
                0.9998766198912374], PointSize[3.7014032628779632*^-6], 
               PointBox[{-0.06, -0.5}]}, {RGBColor[3.090967498470649*^-9, 0, 
                0.9999999969090325], PointSize[9.272902495411947*^-11], 
               PointBox[{-0.06, -0.45}]}, {RGBColor[3.0909674984706495*^-9, 
                0, 0.9999999969090325], PointSize[9.272902495411948*^-11], 
               PointBox[{-0.06, 0.45}]}, {RGBColor[0.00012338010876259878, 0, 
                0.9998766198912374], PointSize[3.7014032628779632*^-6], 
               PointBox[{-0.06, 0.5}]}, {RGBColor[0.49987661680026974, 0, 
                0.5001233831997303], PointSize[0.014996298504008092], 
               PointBox[{-0.06, 0.6499999999999999}]}, {RGBColor[
                0.4999832901631391, 0, 0.5000167098368609], PointSize[
                0.014999498704894173], PointBox[{-0.040000000000000036, 
                 -0.6499999999999999}]}, {RGBColor[0.00001670674523404876, 0, 
                0.999983293254766], PointSize[5.012023570214628*^-7], 
               PointBox[{-0.040000000000000036, -0.5}]}, {RGBColor[
                3.091627109035534*^-9, 0, 0.9999999969083729], PointSize[
                9.274881327106602*^-11], PointBox[{-0.040000000000000036, 
                 -0.45}]}, {RGBColor[3.0916271090355344*^-9, 0, 
                0.9999999969083729], PointSize[9.274881327106604*^-11], 
               PointBox[{-0.040000000000000036, 0.45}]}, {RGBColor[
                0.00001670674523404876, 0, 0.999983293254766], PointSize[
                5.012023570214628*^-7], PointBox[{-0.040000000000000036, 
                 0.5}]}, {RGBColor[0.4999832901631387, 0, 
                0.5000167098368613], PointSize[0.01499949870489416], PointBox[
                {-0.040000000000000036, 0.6499999999999999}]}, 
              {RGBColor[0.49999769519011, 0, 0.50000230480989], PointSize[
                0.0149999308557033], PointBox[{-0.020000000000000018, 
                 -0.6499999999999999}]}, {RGBColor[2.301718174074398*^-6, 0, 
                0.9999976982818259], PointSize[6.905154522223194*^-8], 
               PointBox[{-0.020000000000000018, -0.5}]}, {RGBColor[
                3.0917161819561015*^-9, 0, 0.9999999969082838], PointSize[
                9.275148545868304*^-11], PointBox[{-0.020000000000000018, 
                 -0.45}]}, {RGBColor[3.091716181956102*^-9, 0, 
                0.9999999969082838], PointSize[9.275148545868305*^-11], 
               PointBox[{-0.020000000000000018, 0.45}]}, {RGBColor[
                2.301718174074398*^-6, 0, 0.9999976982818259], PointSize[
                6.905154522223194*^-8], PointBox[{-0.020000000000000018, 
                 0.5}]}, {RGBColor[0.4999976951901096, 0, 
                0.5000023048098904], PointSize[0.014999930855703288], 
               PointBox[{-0.020000000000000018, 0.6499999999999999}]}, 
              {RGBColor[0.499999385104385, 0, 0.500000614895615], PointSize[
                0.01499998155313155], PointBox[{0., -0.6499999999999999}]}, 
              {RGBColor[6.118038886116748*^-7, 0, 0.9999993881961113], 
               PointSize[1.8354116658350244*^-8], PointBox[{0., -0.5}]}, 
              {RGBColor[3.09172663147489*^-9, 0, 0.9999999969082733], 
               PointSize[9.27517989442467*^-11], PointBox[{0., -0.45}]}, 
              {RGBColor[3.0917266314748904*^-9, 0, 0.9999999969082733], 
               PointSize[9.275179894424671*^-11], PointBox[{0., 0.45}]}, 
              {RGBColor[6.118038886116748*^-7, 0, 0.9999993881961113], 
               PointSize[1.8354116658350244*^-8], PointBox[{0., 0.5}]}, 
              {RGBColor[0.49999938510438463, 0, 0.5000006148956153], 
               PointSize[0.014999981553131538], PointBox[{0., 
                 0.6499999999999999}]}, {RGBColor[0.49999769519011, 0, 
                0.50000230480989], PointSize[0.0149999308557033], PointBox[
                {0.019999999999999962, -0.6499999999999999}]}, 
              {RGBColor[2.3017181740743856*^-6, 0, 0.9999976982818259], 
               PointSize[6.905154522223157*^-8], PointBox[
                {0.019999999999999962, -0.5}]}, {RGBColor[
                3.0917161819561015*^-9, 0, 0.9999999969082838], PointSize[
                9.275148545868304*^-11], PointBox[{0.019999999999999962, 
                 -0.45}]}, {RGBColor[3.091716181956102*^-9, 0, 
                0.9999999969082838], PointSize[9.275148545868305*^-11], 
               PointBox[{0.019999999999999962, 0.45}]}, {RGBColor[
                2.3017181740743856*^-6, 0, 0.9999976982818259], PointSize[
                6.905154522223157*^-8], PointBox[{0.019999999999999962, 
                 0.5}]}, {RGBColor[0.4999976951901096, 0, 
                0.5000023048098904], PointSize[0.014999930855703288], 
               PointBox[{0.019999999999999962, 0.6499999999999999}]}, 
              {RGBColor[0.4999832901631391, 0, 0.5000167098368609], PointSize[
                0.014999498704894173], PointBox[{0.03999999999999998, 
                 -0.6499999999999999}]}, {RGBColor[0.00001670674523404867, 0, 
                0.999983293254766], PointSize[5.012023570214602*^-7], 
               PointBox[{0.03999999999999998, -0.5}]}, {RGBColor[
                3.091627109035534*^-9, 0, 0.9999999969083729], PointSize[
                9.274881327106602*^-11], PointBox[{0.03999999999999998, 
                 -0.45}]}, {RGBColor[3.0916271090355344*^-9, 0, 
                0.9999999969083729], PointSize[9.274881327106604*^-11], 
               PointBox[{0.03999999999999998, 0.45}]}, {RGBColor[
                0.00001670674523404867, 0, 0.999983293254766], PointSize[
                5.012023570214602*^-7], PointBox[{0.03999999999999998, 
                 0.5}]}, {RGBColor[0.4999832901631387, 0, 
                0.5000167098368613], PointSize[0.01499949870489416], PointBox[
                {0.03999999999999998, 0.6499999999999999}]}, 
              {RGBColor[0.4998766168002701, 0, 0.5001233831997298], PointSize[
                0.014996298504008103], PointBox[{0.06, 
                 -0.6499999999999999}]}, {RGBColor[0.00012338010876259878, 0, 
                0.9998766198912374], PointSize[3.7014032628779632*^-6], 
               PointBox[{0.06, -0.5}]}, {RGBColor[3.090967498470649*^-9, 0, 
                0.9999999969090325], PointSize[9.272902495411947*^-11], 
               PointBox[{0.06, -0.45}]}, {RGBColor[3.0909674984706495*^-9, 0, 
                0.9999999969090325], PointSize[9.272902495411948*^-11], 
               PointBox[{0.06, 0.45}]}, {RGBColor[0.00012338010876259878, 0, 
                0.9998766198912374], PointSize[3.7014032628779632*^-6], 
               PointBox[{0.06, 0.5}]}, {RGBColor[0.49987661680026974, 0, 
                0.5001233831997303], PointSize[0.014996298504008092], 
               PointBox[{0.06, 0.6499999999999999}]}, {RGBColor[
                0.4990897748816516, 0, 0.5009102251183484], PointSize[
                0.014972693246449549], PointBox[{0.07999999999999996, 
                 -0.6499999999999999}]}, {RGBColor[0.0009102220322464715, 0, 
                0.9990897779677536], PointSize[0.00002730666096739414], 
               PointBox[{0.07999999999999996, -0.5}]}, {RGBColor[
                3.086102092258108*^-9, 0, 0.999999996913898], PointSize[
                9.258306276774323*^-11], PointBox[{0.07999999999999996, 
                 -0.45}]}, {RGBColor[3.0861020922581087*^-9, 0, 
                0.999999996913898], PointSize[9.258306276774325*^-11], 
               PointBox[{0.07999999999999996, 0.45}]}, {RGBColor[
                0.0009102220322464715, 0, 0.9990897779677536], PointSize[
                0.00002730666096739414], PointBox[{0.07999999999999996, 
                 0.5}]}, {RGBColor[0.4990897748816513, 0, 
                0.5009102251183487], PointSize[0.014972693246449538], 
               PointBox[{0.07999999999999996, 0.6499999999999999}]}, 
              {RGBColor[0.49335164249755575, 0, 0.5066483575024443], 
               PointSize[0.014800549274926671], PointBox[
                {0.09999999999999998, -0.6499999999999999}]}, 
              {RGBColor[0.0066483544518239086, 0, 0.9933516455481761], 
               PointSize[0.00019945063355471726], PointBox[
                {0.09999999999999998, -0.5}]}, {RGBColor[
                3.0506205752095738*^-9, 0, 0.9999999969493795], PointSize[
                9.151861725628721*^-11], PointBox[{0.09999999999999998, 
                 -0.45}]}, {RGBColor[3.050620575209574*^-9, 0, 
                0.9999999969493795], PointSize[9.151861725628722*^-11], 
               PointBox[{0.09999999999999998, 0.45}]}, {RGBColor[
                0.0066483544518239086, 0, 0.9933516455481761], PointSize[
                0.00019945063355471726], PointBox[{0.09999999999999998, 
                 0.5}]}, {RGBColor[0.49335164249755536, 0, 
                0.5066483575024446], PointSize[0.014800549274926661], 
               PointBox[{0.09999999999999998, 0.6499999999999999}]}, 
              {RGBColor[0.4547214966976876, 0, 0.5452785033023124], PointSize[
                0.013641644900930627], PointBox[{0.12, 
                 -0.6499999999999999}]}, {RGBColor[0.04527850049056009, 0, 
                0.95472149950944], PointSize[0.0013583550147168028], PointBox[
                {0.12, -0.5}]}, {RGBColor[2.811752580357388*^-9, 0, 
                0.9999999971882474], PointSize[8.435257741072164*^-11], 
               PointBox[{0.12, -0.45}]}, {RGBColor[2.8117525803573886*^-9, 0, 
                0.9999999971882474], PointSize[8.435257741072165*^-11], 
               PointBox[{0.12, 0.45}]}, {RGBColor[0.04527850049056009, 0, 
                0.95472149950944], PointSize[0.0013583550147168028], PointBox[
                {0.12, 0.5}]}, {RGBColor[0.45472149669768724, 0, 
                0.5452785033023128], PointSize[0.013641644900930616], 
               PointBox[{0.12, 0.6499999999999999}]}, {RGBColor[
                0.2880584413566506, 0, 0.7119415586433494], PointSize[
                0.008641753240699518], PointBox[{0.14, 
                 -0.6499999999999999}]}, {RGBColor[0.21194155686215135, 0, 
                0.7880584431378487], PointSize[0.00635824670586454], PointBox[
                {0.14, -0.5}]}, {RGBColor[1.781198099628811*^-9, 0, 
                0.9999999982188019], PointSize[5.343594298886433*^-11], 
               PointBox[{0.14, -0.45}]}, {RGBColor[1.7811980996288112*^-9, 0, 
                0.9999999982188019], PointSize[5.3435942988864335*^-11], 
               PointBox[{0.14, 0.45}]}, {RGBColor[0.21194155686215135, 0, 
                0.7880584431378487], PointSize[0.00635824670586454], PointBox[
                {0.14, 0.5}]}, {RGBColor[0.28805844135665043, 0, 
                0.7119415586433495], PointSize[0.008641753240699513], 
               PointBox[{0.14, 0.6499999999999999}]}, {RGBColor[
                0.07768120167385362, 0, 0.9223187983261464], PointSize[
                0.0023304360502156085], PointBox[{0.16000000000000003, 
                 -0.6499999999999999}]}, {RGBColor[0.4223187978458077, 0, 
                0.5776812021541923], PointSize[0.012669563935374231], 
               PointBox[{0.16000000000000003, -0.5}]}, {RGBColor[
                4.803386706763347*^-10, 0, 0.9999999995196613], PointSize[
                1.441016012029004*^-11], PointBox[{0.16000000000000003, 
                 -0.45}]}, {RGBColor[4.803386706763348*^-10, 0, 
                0.9999999995196613], PointSize[1.4410160120290043*^-11], 
               PointBox[{0.16000000000000003, 0.45}]}, {RGBColor[
                0.4223187978458077, 0, 0.5776812021541923], PointSize[
                0.012669563935374231], PointBox[{0.16000000000000003, 0.5}]}, 
              {RGBColor[0.07768120167385356, 0, 0.9223187983261465], 
               PointSize[0.002330436050215607], PointBox[
                {0.16000000000000003, 0.6499999999999999}]}, 
              {RGBColor[0.012144448837807614, 0, 0.9878555511621924], 
               PointSize[0.0003643334651342284], PointBox[
                {0.17999999999999994, -0.6499999999999999}]}, 
              {RGBColor[0.4878555510870976, 0, 0.5121444489129023], PointSize[
                0.014635666532612928], PointBox[{0.17999999999999994, 
                 -0.5}]}, {RGBColor[0.4878555510870976, 0, 
                0.5121444489129023], PointSize[0.014635666532612928], 
               PointBox[{0.17999999999999994, 0.5}]}, {RGBColor[
                0.012144448837807605, 0, 0.9878555511621924], PointSize[
                0.0003643334651342281], PointBox[{0.17999999999999994, 
                 0.6499999999999999}]}, {RGBColor[0.0016788308132164433, 0, 
                0.9983211691867836], PointSize[0.0000503649243964933], 
               PointBox[{0.19999999999999996, -0.6499999999999999}]}, 
              {RGBColor[0.4983211691764026, 0, 0.5016788308235973], PointSize[
                0.014949635075292077], PointBox[{0.19999999999999996, 
                 -0.5}]}, {RGBColor[0.4983211691764026, 0, 
                0.5016788308235973], PointSize[0.014949635075292077], 
               PointBox[{0.19999999999999996, 0.5}]}, {RGBColor[
                0.0016788308132164422, 0, 0.9983211691867836], PointSize[
                0.000050364924396493265], PointBox[{0.19999999999999996, 
                 0.6499999999999999}]}, {RGBColor[0.00022786659766750285, 0, 
                0.9997721334023325], PointSize[6.835997930025085*^-6], 
               PointBox[{0.21999999999999997, -0.6499999999999999}]}, 
              {RGBColor[0.49977213340092347, 0, 0.5002278665990765], 
               PointSize[0.014993164002027704], PointBox[
                {0.21999999999999997, -0.5}]}, {RGBColor[0.49977213340092347, 
                0, 0.5002278665990765], PointSize[0.014993164002027704], 
               PointBox[{0.21999999999999997, 0.5}]}, {RGBColor[
                0.0002278665976675027, 0, 0.9997721334023325], PointSize[
                6.835997930025081*^-6], PointBox[{0.21999999999999997, 
                 0.6499999999999999}]}, {RGBColor[0.000030850547391653074, 0, 
                0.9999691494526084], PointSize[9.255164217495922*^-7], 
               PointBox[{0.24, -0.6499999999999999}]}, {RGBColor[
                0.4999691494524176, 0, 0.5000308505475823], PointSize[
                0.014999074483572527], PointBox[{0.24, -0.5}]}, 
              {RGBColor[0.4999691494524176, 0, 0.5000308505475823], PointSize[
                0.014999074483572527], PointBox[{0.24, 0.5}]}, 
              {RGBColor[0.000030850547391653046, 0, 0.9999691494526084], 
               PointSize[9.255164217495914*^-7], PointBox[{0.24, 
                 0.6499999999999999}]}, {RGBColor[4.17539032950118*^-6, 0, 
                0.9999958246096705], PointSize[1.252617098850354*^-7], 
               PointBox[{0.26, -0.6499999999999999}]}, {RGBColor[
                0.49999582460964465, 0, 0.5000041753903554], PointSize[
                0.01499987473828934], PointBox[{0.26, -0.5}]}, 
              {RGBColor[0.49999582460964465, 0, 0.5000041753903554], 
               PointSize[0.01499987473828934], PointBox[{0.26, 0.5}]}, 
              {RGBColor[4.175390329501177*^-6, 0, 0.9999958246096705], 
               PointSize[1.2526170988503532*^-7], PointBox[{0.26, 
                 0.6499999999999999}]}, {RGBColor[5.65081713109846*^-7, 0, 
                0.9999994349182869], PointSize[1.695245139329538*^-8], 
               PointBox[{0.28, -0.6499999999999999}]}, {RGBColor[
                0.4999994349182834, 0, 0.5000005650817165], PointSize[
                0.014999983047548501], PointBox[{0.28, -0.5}]}, 
              {RGBColor[0.4999994349182834, 0, 0.5000005650817165], PointSize[
                0.014999983047548501], PointBox[{0.28, 0.5}]}, 
              {RGBColor[5.650817131098457*^-7, 0, 0.9999994349182869], 
               PointSize[1.695245139329537*^-8], PointBox[{0.28, 
                 0.6499999999999999}]}, {RGBColor[7.647556842842853*^-8, 0, 
                0.9999999235244316], PointSize[2.294267052852856*^-9], 
               PointBox[{0.30000000000000004, -0.6499999999999999}]}, 
              {RGBColor[0.4999999235244311, 0, 0.5000000764755689], PointSize[
                0.014999997705732933], PointBox[{0.30000000000000004, 
                 -0.5}]}, {RGBColor[0.4999999235244311, 0, 
                0.5000000764755689], PointSize[0.014999997705732933], 
               PointBox[{0.30000000000000004, 0.5}]}, {RGBColor[
                7.647556842842848*^-8, 0, 0.9999999235244316], PointSize[
                2.294267052852854*^-9], PointBox[{0.30000000000000004, 
                 0.6499999999999999}]}, {RGBColor[1.0349844082724313*^-8, 0, 
                0.9999999896501559], PointSize[3.104953224817294*^-10], 
               PointBox[{0.31999999999999995, -0.6499999999999999}]}, 
              {RGBColor[0.49999998965015585, 0, 0.5000000103498441], 
               PointSize[0.014999999689504676], PointBox[
                {0.31999999999999995, -0.5}]}, {RGBColor[0.49999998965015585, 
                0, 0.5000000103498441], PointSize[0.014999999689504676], 
               PointBox[{0.31999999999999995, 0.5}]}, {RGBColor[
                1.0349844082724305*^-8, 0, 0.9999999896501559], PointSize[
                3.1049532248172914*^-10], PointBox[{0.31999999999999995, 
                 0.6499999999999999}]}, {RGBColor[1.4006991054603893*^-9, 0, 
                0.9999999985993009], PointSize[4.2020973163811676*^-11], 
               PointBox[{0.33999999999999997, -0.6499999999999999}]}, 
              {RGBColor[0.49999999859930094, 0, 0.5000000014006991], 
               PointSize[0.014999999957979028], PointBox[
                {0.33999999999999997, -0.5}]}, {RGBColor[0.49999999859930094, 
                0, 0.5000000014006991], PointSize[0.014999999957979028], 
               PointBox[{0.33999999999999997, 0.5}]}, {RGBColor[
                1.4006991054603882*^-9, 0, 0.9999999985993009], PointSize[
                4.2020973163811643*^-11], PointBox[{0.33999999999999997, 
                 0.6499999999999999}]}, {RGBColor[1.8956401062592704*^-10, 0, 
                0.999999999810436], PointSize[5.686920318777811*^-12], 
               PointBox[{0.36, -0.6499999999999999}]}, {RGBColor[
                0.499999999810436, 0, 0.5000000001895639], PointSize[
                0.01499999999431308], PointBox[{0.36, -0.5}]}, 
              {RGBColor[0.499999999810436, 0, 0.5000000001895639], PointSize[
                0.01499999999431308], PointBox[{0.36, 0.5}]}, 
              {RGBColor[1.8956401062592691*^-10, 0, 0.999999999810436], 
               PointSize[5.686920318777807*^-12], PointBox[{0.36, 
                 0.6499999999999999}]}, {RGBColor[0.4999999999743453, 0, 
                0.5000000000256547], PointSize[0.014999999999230358], 
               PointBox[{0.38, -0.5}]}, {RGBColor[0.4999999999743453, 0, 
                0.5000000000256547], PointSize[0.014999999999230358], 
               PointBox[{0.38, 0.5}]}, {RGBColor[0.499999999996528, 0, 
                0.500000000003472], PointSize[0.01499999999989584], PointBox[
                {0.4, -0.5}]}, {RGBColor[0.499999999996528, 0, 
                0.500000000003472], PointSize[0.01499999999989584], PointBox[
                {0.4, 0.5}]}}, {DisplayFunction -> Identity, ImagePadding -> {
                {23., 1.8010510510510471}, {16., 0.5000000000001137}}, 
              Frame -> True}], {208.59914888980182, -313.5636716822693}, 
            ImageScaled[{0.5, 0.5}], {388.1419773133482, 597.2641365376558}, 
            BaseStyle -> {Graphics3DBoxOptions -> {SphericalRegion -> 
                 False}}], InsetBox[GraphicsBox[
             {{RGBColor[0.7499999999947918, 0, 0.25000000000520817], 
               PointSize[0.022499999999843753], PointBox[{-0.4, -0.45}]}, 
              {RGBColor[0.25000000000173606, 0, 0.7499999999982639], 
               PointSize[0.007500000000052081], PointBox[{-0.4, 
                 -0.2500000000000001}]}, {RGBColor[0.7499999999615178, 0, 
                0.2500000000384822], PointSize[0.022499999998845534], 
               PointBox[{-0.38, -0.43}]}, {RGBColor[0.2500000000128274, 0, 
                0.7499999999871726], PointSize[0.007500000000384822], 
               PointBox[{-0.38, -0.2300000000000001}]}, {RGBColor[
                1.8956401062592554*^-10, 0, 0.999999999810436], PointSize[
                5.686920318777766*^-12], PointBox[{-0.36000000000000004, 
                 -0.51}]}, {RGBColor[0.7499999997156539, 0, 
                0.2500000002843461], PointSize[0.022499999991469614], 
               PointBox[{-0.36000000000000004, -0.41000000000000003}]}, 
              {RGBColor[0.25000000009478207, 0, 0.7499999999052179], 
               PointSize[0.007500000002843462], PointBox[
                {-0.36000000000000004, -0.21000000000000013}]}, 
              {RGBColor[1.4006991054603882*^-9, 0, 0.9999999985993009], 
               PointSize[4.2020973163811643*^-11], PointBox[{-0.34, 
                 -0.48999999999999994}]}, {RGBColor[0.7499999978989513, 0, 
                0.25000000210104867], PointSize[0.02249999993696854], 
               PointBox[{-0.34, -0.39}]}, {RGBColor[0.25000000070034967, 0, 
                0.7499999992996503], PointSize[0.00750000002101049], PointBox[
                {-0.34, -0.1900000000000001}]}, {RGBColor[
                1.034984408272427*^-8, 0, 0.9999999896501559], PointSize[
                3.104953224817281*^-10], PointBox[{-0.32, 
                 -0.4699999999999999}]}, {RGBColor[0.7499999844752337, 0, 
                0.25000001552476625], PointSize[0.022499999534257013], 
               PointBox[{-0.32, -0.37}]}, {RGBColor[0.25000000517492205, 0, 
                0.749999994825078], PointSize[0.007500000155247661], PointBox[
                {-0.32, -0.1700000000000001}]}, {RGBColor[
                7.647556842842848*^-8, 0, 0.9999999235244316], PointSize[
                2.294267052852854*^-9], PointBox[{-0.30000000000000004, 
                 -0.44999999999999996}]}, {RGBColor[0.7499998852866471, 0, 
                0.25000011471335293], PointSize[0.02249999655859941], 
               PointBox[{-0.30000000000000004, -0.35000000000000003}]}, 
              {RGBColor[0.25000003823778405, 0, 0.749999961762216], PointSize[
                0.007500001147133522], PointBox[{-0.30000000000000004, 
                 -0.15000000000000013}]}, {RGBColor[5.650817131098457*^-7, 0, 
                0.9999994349182869], PointSize[1.695245139329537*^-8], 
               PointBox[{-0.28, -0.42999999999999994}]}, {RGBColor[
                0.7499991523774284, 0, 0.2500008476225716], PointSize[
                0.022499974571322853], PointBox[{-0.28, -0.33}]}, 
              {RGBColor[0.2500002825408549, 0, 0.7499997174591451], PointSize[
                0.0075000084762256464], PointBox[{-0.28, 
                 -0.13000000000000012}]}, {RGBColor[4.175390329501177*^-6, 0, 
                0.9999958246096705], PointSize[1.2526170988503532*^-7], 
               PointBox[{-0.26, -0.4099999999999999}]}, {RGBColor[
                0.7499937369144927, 0, 0.25000626308550733], PointSize[
                0.02249981210743478], PointBox[{-0.26, -0.31}]}, 
              {RGBColor[0.25000208769515186, 0, 0.7499979123048481], 
               PointSize[0.007500062630854555], PointBox[{-0.26, 
                 -0.1100000000000001}]}, {RGBColor[0.00003085054739165294, 0, 
                0.9999691494526084], PointSize[9.255164217495881*^-7], 
               PointBox[{-0.24000000000000002, -0.3899999999999999}]}, 
              {RGBColor[0.7499537241788171, 0, 0.2500462758211829], PointSize[
                0.022498611725364513], PointBox[{-0.24000000000000002, 
                 -0.29000000000000004}]}, {RGBColor[0.25001542527360054, 0, 
                0.7499845747263995], PointSize[0.007500462758208016], 
               PointBox[{-0.24000000000000002, -0.09000000000000011}]}, 
              {RGBColor[0.00022786659766750112, 0, 0.9997721334023325], 
               PointSize[6.835997930025033*^-6], PointBox[
                {-0.22000000000000003, -0.36999999999999994}]}, 
              {RGBColor[0.7496582001027942, 0, 0.25034179989720584], 
               PointSize[0.022489746003083823], PointBox[
                {-0.22000000000000003, -0.27}]}, {RGBColor[
                0.2501139332981293, 0, 0.7498860667018707], PointSize[
                0.007503417998943879], PointBox[{-0.22000000000000003, 
                 -0.07000000000000012}]}, {RGBColor[0.001678830813216437, 0, 
                0.9983211691867836], PointSize[0.00005036492439649311], 
               PointBox[{-0.2, -0.3499999999999999}]}, {RGBColor[
                0.7474817537749847, 0, 0.2525182462250153], PointSize[
                0.02242445261324954], PointBox[{-0.2, -0.25}]}, 
              {RGBColor[0.2508394154014178, 0, 0.7491605845985823], PointSize[
                0.007525182462042534], PointBox[{-0.2, 
                 -0.0500000000000001}]}, {RGBColor[0.012144448837807539, 0, 
                0.9878555511621925], PointSize[0.00036433346513422616], 
               PointBox[{-0.18000000000000002, -0.32999999999999996}]}, 
              {RGBColor[0.7317833267057412, 0, 0.2682166732942588], PointSize[
                0.021953499801172234], PointBox[{-0.18000000000000002, 
                 -0.23000000000000004}]}, {RGBColor[0.2560722243813564, 0, 
                0.7439277756186435], PointSize[0.007682166731440692], 
               PointBox[{-0.18000000000000002, -0.03000000000000011}]}, 
              {RGBColor[0.07768120167385624, 0, 0.9223187983261437], 
               PointSize[0.002330436050215687], PointBox[
                {-0.16000000000000003, -0.30999999999999994}]}, 
              {RGBColor[0.6334781972490422, 0, 0.3665218027509578], PointSize[
                0.019004345917471265], PointBox[{-0.16000000000000003, 
                 -0.21000000000000002}]}, {RGBColor[4.803466931490904*^-10, 
                0, 0.9999999995196533], PointSize[1.4410400794472712*^-11], 
               PointBox[{-0.16000000000000003, -0.11000000000000003}]}, 
              {RGBColor[0.28884060059675487, 0, 0.7111593994032451], 
               PointSize[0.008665218017902645], PointBox[
                {-0.16000000000000003, -0.01000000000000012}]}, 
              {RGBColor[0.2880584413567237, 0, 0.7119415586432762], PointSize[
                0.00864175324070171], PointBox[{-0.14, 
                 -0.2899999999999999}]}, {RGBColor[0.3179123370742053, 0, 
                0.6820876629257947], PointSize[0.009537370112226159], 
               PointBox[{-0.14, -0.19}]}, {RGBColor[1.781417916937326*^-9, 0, 
                0.9999999982185821], PointSize[5.344253750811978*^-11], 
               PointBox[{-0.14, -0.09000000000000001}]}, {RGBColor[
                0.39402921978765304, 0, 0.605970780212347], PointSize[
                0.011820876593629591], PointBox[{-0.14, 
                 0.009999999999999898}]}, {RGBColor[0.45472149669854195, 0, 
                0.545278503301458], PointSize[0.013641644900956257], PointBox[
                {-0.12, -0.2699999999999999}]}, {RGBColor[
                0.06791775354502871, 0, 0.9320822464549713], PointSize[
                0.0020375326063508613], PointBox[{-0.12, 
                 -0.16999999999999998}]}, {RGBColor[2.8143165668270176*^-9, 
                0, 0.9999999971856834], PointSize[8.442949700481052*^-11], 
               PointBox[{-0.12, -0.06999999999999999}]}, {RGBColor[
                0.477360746942113, 0, 0.5226392530578869], PointSize[
                0.014320822408263389], PointBox[{-0.12, 
                 0.029999999999999916}]}, {RGBColor[0.49335164250440705, 0, 
                0.5066483574955929], PointSize[0.014800549275132212], 
               PointBox[{-0.10000000000000003, -0.24999999999999994}]}, 
              {RGBColor[0.009972534707801569, 0, 0.9900274652921984], 
               PointSize[0.00029917604123404706], PointBox[
                {-0.10000000000000003, -0.15000000000000002}]}, 
              {RGBColor[3.071175494959656*^-9, 0, 0.9999999969288245], 
               PointSize[9.213526484878967*^-11], PointBox[
                {-0.10000000000000003, -0.05000000000000003}]}, 
              {RGBColor[0.49667581971661606, 0, 0.5033241802833839], 
               PointSize[0.014900274591498482], PointBox[
                {-0.10000000000000003, 0.04999999999999988}]}, 
              {RGBColor[0.4990897749328673, 0, 0.5009102250671327], PointSize[
                0.01497269324798602], PointBox[{-0.08000000000000002, 
                 -0.22999999999999993}]}, {RGBColor[0.0013653359808238309, 0, 
                0.9986346640191762], PointSize[0.00004096007942471493], 
               PointBox[{-0.08000000000000002, -0.13}]}, {RGBColor[
                3.2397500681155703*^-9, 0, 0.99999999676025], PointSize[
                9.71925020434671*^-11], PointBox[{-0.08000000000000002, 
                 -0.030000000000000013}]}, {RGBColor[0.4995448858465589, 0, 
                0.5004551141534411], PointSize[0.014986346575396766], 
               PointBox[{-0.08000000000000002, 0.0699999999999999}]}, 
              {RGBColor[0.49987661717930426, 0, 0.5001233828206957], 
               PointSize[0.014996298515379126], PointBox[{-0.06, 
                 -0.2099999999999999}]}, {RGBColor[0.00018507211700800056, 0, 
                0.999814927882992], PointSize[5.552163510240017*^-6], 
               PointBox[{-0.06, -0.11}]}, {RGBColor[4.228070894487123*^-9, 0, 
                0.9999999957719291], PointSize[1.2684212683461368*^-10], 
               PointBox[{-0.06, -0.009999999999999995}]}, {RGBColor[
                0.49993830647561693, 0, 0.5000616935243831], PointSize[
                0.014998149194268508], PointBox[{-0.06, 
                 0.08999999999999991}]}, {RGBColor[0.4999832929644433, 0, 
                0.5000167070355567], PointSize[0.014999498788933299], 
               PointBox[{-0.040000000000000036, -0.18999999999999995}]}, 
              {RGBColor[0.00002505480556439131, 0, 0.9999749451944356], 
               PointSize[7.516441669317393*^-7], PointBox[
                {-0.040000000000000036, -0.09000000000000004}]}, 
              {RGBColor[1.1495540899898171*^-8, 0, 0.9999999885044591], 
               PointSize[3.448662269969451*^-10], PointBox[
                {-0.040000000000000036, 0.009999999999999967}]}, 
              {RGBColor[0.49999164073445146, 0, 0.5000083592655485], 
               PointSize[0.014999749222033544], PointBox[
                {-0.040000000000000036, 0.10999999999999988}]}, 
              {RGBColor[0.4999977158897028, 0, 0.5000022841102971], PointSize[
                0.014999931476691084], PointBox[{-0.020000000000000018, 
                 -0.16999999999999993}]}, {RGBColor[3.393570197764857*^-6, 0, 
                0.9999966064298023], PointSize[1.018071059329457*^-7], 
               PointBox[{-0.020000000000000018, -0.07000000000000002}]}, 
              {RGBColor[6.519049571065208*^-8, 0, 0.9999999348095043], 
               PointSize[1.9557148713195624*^-9], PointBox[
                {-0.020000000000000018, 0.029999999999999985}]}, 
              {RGBColor[0.4999988253496039, 0, 0.5000011746503961], PointSize[
                0.014999964760488116], PointBox[{-0.020000000000000018, 
                 0.1299999999999999}]}, {RGBColor[0.4999995380553568, 0, 
                0.5000004619446432], PointSize[0.014999986141660704], 
               PointBox[{0., -0.1499999999999999}]}, {RGBColor[
                4.619446430902309*^-7, 0, 0.9999995380553569], PointSize[
                1.3858339292706927*^-8], PointBox[{0., -0.05}]}, 
              {RGBColor[4.61944643090231*^-7, 0, 0.9999995380553569], 
               PointSize[1.385833929270693*^-8], PointBox[{0., 0.05}]}, 
              {RGBColor[0.49999953805535713, 0, 0.5000004619446429], 
               PointSize[0.014999986141660713], PointBox[{0., 
                 0.1499999999999999}]}, {RGBColor[0.4999988253496035, 0, 
                0.5000011746503965], PointSize[0.014999964760488104], 
               PointBox[{0.019999999999999962, -0.12999999999999995}]}, 
              {RGBColor[6.519049571065241*^-8, 0, 0.9999999348095043], 
               PointSize[1.9557148713195723*^-9], PointBox[
                {0.019999999999999962, -0.03000000000000004}]}, 
              {RGBColor[3.393570197764838*^-6, 0, 0.9999966064298023], 
               PointSize[1.0180710593294513*^-7], PointBox[
                {0.019999999999999962, 0.06999999999999997}]}, 
              {RGBColor[0.4999977158897032, 0, 0.5000022841102968], PointSize[
                0.014999931476691096], PointBox[{0.019999999999999962, 
                 0.16999999999999987}]}, {RGBColor[0.4999916407344511, 0, 
                0.5000083592655489], PointSize[0.014999749222033534], 
               PointBox[{0.03999999999999998, -0.10999999999999993}]}, 
              {RGBColor[1.1495540899898212*^-8, 0, 0.9999999885044591], 
               PointSize[3.4486622699694635*^-10], PointBox[
                {0.03999999999999998, -0.010000000000000023}]}, 
              {RGBColor[0.000025054805564391178, 0, 0.9999749451944356], 
               PointSize[7.516441669317353*^-7], PointBox[
                {0.03999999999999998, 0.08999999999999998}]}, 
              {RGBColor[0.49998329296444366, 0, 0.5000167070355563], 
               PointSize[0.01499949878893331], PointBox[{0.03999999999999998, 
                 0.1899999999999999}]}, {RGBColor[0.4999383064756166, 0, 
                0.5000616935243833], PointSize[0.014998149194268498], 
               PointBox[{0.06, -0.08999999999999991}]}, {RGBColor[
                4.228070894487123*^-9, 0, 0.9999999957719291], PointSize[
                1.2684212683461368*^-10], PointBox[{0.06, 
                 0.009999999999999995}]}, {RGBColor[0.0001850721170080006, 0, 
                0.999814927882992], PointSize[5.552163510240018*^-6], 
               PointBox[{0.06, 0.11}]}, {RGBColor[0.4998766171793046, 0, 
                0.5001233828206955], PointSize[0.014996298515379137], 
               PointBox[{0.06, 0.2099999999999999}]}, {RGBColor[
                0.49954488584655854, 0, 0.5004551141534415], PointSize[
                0.014986346575396756], PointBox[{0.07999999999999996, 
                 -0.06999999999999995}]}, {RGBColor[3.2397500681155707*^-9, 
                0, 0.99999999676025], PointSize[9.719250204346711*^-11], 
               PointBox[{0.07999999999999996, 0.029999999999999957}]}, 
              {RGBColor[0.0013653359808238235, 0, 0.9986346640191762], 
               PointSize[0.000040960079424714704], PointBox[
                {0.07999999999999996, 0.12999999999999995}]}, 
              {RGBColor[0.49908977493286766, 0, 0.5009102250671323], 
               PointSize[0.01497269324798603], PointBox[{0.07999999999999996, 
                 0.22999999999999987}]}, {RGBColor[0.49667581971661573, 0, 
                0.5033241802833843], PointSize[0.014900274591498472], 
               PointBox[{0.09999999999999998, -0.04999999999999993}]}, 
              {RGBColor[3.0711754949596555*^-9, 0, 0.9999999969288245], 
               PointSize[9.213526484878966*^-11], PointBox[
                {0.09999999999999998, 0.049999999999999975}]}, 
              {RGBColor[0.009972534707801519, 0, 0.9900274652921984], 
               PointSize[0.00029917604123404554], PointBox[
                {0.09999999999999998, 0.14999999999999997}]}, 
              {RGBColor[0.4933516425044074, 0, 0.5066483574955927], PointSize[
                0.01480054927513222], PointBox[{0.09999999999999998, 
                 0.2499999999999999}]}, {RGBColor[0.47736074694211267, 0, 
                0.5226392530578874], PointSize[0.01432082240826338], PointBox[
                {0.12, -0.029999999999999916}]}, {RGBColor[
                2.814316566827017*^-9, 0, 0.9999999971856834], PointSize[
                8.442949700481051*^-11], PointBox[{0.12, 
                 0.06999999999999999}]}, {RGBColor[0.06791775354502873, 0, 
                0.9320822464549713], PointSize[0.0020375326063508618], 
               PointBox[{0.12, 0.16999999999999998}]}, {RGBColor[
                0.4547214966985423, 0, 0.5452785033014578], PointSize[
                0.013641644900956268], PointBox[{0.12, 0.2699999999999999}]}, 
              {RGBColor[0.39402921978765276, 0, 0.6059707802123473], 
               PointSize[0.011820876593629582], PointBox[{0.14, 
                 -0.009999999999999898}]}, {RGBColor[1.7814179169373256*^-9, 
                0, 0.9999999982185821], PointSize[5.3442537508119766*^-11], 
               PointBox[{0.14, 0.09000000000000001}]}, {RGBColor[
                0.3179123370742053, 0, 0.6820876629257947], PointSize[
                0.009537370112226159], PointBox[{0.14, 0.19}]}, 
              {RGBColor[0.2880584413567239, 0, 0.711941558643276], PointSize[
                0.008641753240701718], PointBox[{0.14, 0.2899999999999999}]}, 
              {RGBColor[0.28884060059675465, 0, 0.7111593994032454], 
               PointSize[0.008665218017902638], PointBox[
                {0.16000000000000003, 0.01000000000000012}]}, 
              {RGBColor[4.803466931490903*^-10, 0, 0.9999999995196533], 
               PointSize[1.4410400794472709*^-11], PointBox[
                {0.16000000000000003, 0.11000000000000003}]}, 
              {RGBColor[0.6334781972490423, 0, 0.3665218027509577], PointSize[
                0.019004345917471268], PointBox[{0.16000000000000003, 
                 0.21000000000000002}]}, {RGBColor[0.0776812016738563, 0, 
                0.9223187983261437], PointSize[0.0023304360502156888], 
               PointBox[{0.16000000000000003, 0.30999999999999994}]}, 
              {RGBColor[0.25607222438135624, 0, 0.7439277756186438], 
               PointSize[0.0076821667314406865], PointBox[
                {0.17999999999999994, 0.030000000000000027}]}, 
              {RGBColor[0.731783326705741, 0, 0.268216673294259], PointSize[
                0.021953499801172227], PointBox[{0.17999999999999994, 
                 0.22999999999999993}]}, {RGBColor[0.01214444883780767, 0, 
                0.9878555511621924], PointSize[0.0003643334651342301], 
               PointBox[{0.17999999999999994, 0.32999999999999985}]}, 
              {RGBColor[0.25083941540141763, 0, 0.7491605845985824], 
               PointSize[0.007525182462042528], PointBox[
                {0.19999999999999996, 0.050000000000000044}]}, 
              {RGBColor[0.7474817537749849, 0, 0.25251824622501506], 
               PointSize[0.022424452613249546], PointBox[
                {0.19999999999999996, 0.24999999999999994}]}, 
              {RGBColor[0.0016788308132164444, 0, 0.9983211691867836], 
               PointSize[0.000050364924396493326], PointBox[
                {0.19999999999999996, 0.34999999999999987}]}, 
              {RGBColor[0.25011393329812914, 0, 0.7498860667018709], 
               PointSize[0.007503417998943874], PointBox[
                {0.21999999999999997, 0.07000000000000006}]}, 
              {RGBColor[0.7496582001027943, 0, 0.25034179989720573], 
               PointSize[0.022489746003083826], PointBox[
                {0.21999999999999997, 0.26999999999999996}]}, 
              {RGBColor[0.00022786659766750288, 0, 0.9997721334023325], 
               PointSize[6.835997930025086*^-6], PointBox[
                {0.21999999999999997, 0.3699999999999999}]}, 
              {RGBColor[0.2500154252736003, 0, 0.7499845747263997], PointSize[
                0.00750046275820801], PointBox[{0.24, 0.09000000000000008}]}, 
              {RGBColor[0.7499537241788172, 0, 0.2500462758211828], PointSize[
                0.022498611725364517], PointBox[{0.24, 0.29}]}, 
              {RGBColor[0.000030850547391653074, 0, 0.9999691494526084], 
               PointSize[9.255164217495922*^-7], PointBox[{0.24, 
                 0.3899999999999999}]}, {RGBColor[0.2500020876951517, 0, 
                0.7499979123048484], PointSize[0.007500062630854551], 
               PointBox[{0.26, 0.1100000000000001}]}, {RGBColor[
                0.7499937369144929, 0, 0.2500062630855071], PointSize[
                0.022499812107434784], PointBox[{0.26, 0.31}]}, 
              {RGBColor[4.17539032950118*^-6, 0, 0.9999958246096705], 
               PointSize[1.252617098850354*^-7], PointBox[{0.26, 
                 0.4099999999999999}]}, {RGBColor[0.2500002825408547, 0, 
                0.7499997174591453], PointSize[0.007500008476225641], 
               PointBox[{0.28, 0.13000000000000012}]}, {RGBColor[
                0.7499991523774285, 0, 0.25000084762257146], PointSize[
                0.022499974571322856], PointBox[{0.28, 0.33}]}, 
              {RGBColor[5.65081713109846*^-7, 0, 0.9999994349182869], 
               PointSize[1.695245139329538*^-8], PointBox[{0.28, 
                 0.42999999999999994}]}, {RGBColor[0.25000003823778394, 0, 
                0.7499999617622161], PointSize[0.007500001147133518], 
               PointBox[{0.30000000000000004, 0.15000000000000013}]}, 
              {RGBColor[0.7499998852866472, 0, 0.2500001147133528], PointSize[
                0.022499996558599415], PointBox[{0.30000000000000004, 
                 0.35000000000000003}]}, {RGBColor[7.647556842842853*^-8, 0, 
                0.9999999235244316], PointSize[2.294267052852856*^-9], 
               PointBox[{0.30000000000000004, 0.44999999999999996}]}, 
              {RGBColor[0.2500000051749219, 0, 0.7499999948250782], PointSize[
                0.0075000001552476565], PointBox[{0.31999999999999995, 
                 0.17000000000000004}]}, {RGBColor[0.7499999844752337, 0, 
                0.25000001552476625], PointSize[0.022499999534257013], 
               PointBox[{0.31999999999999995, 0.36999999999999994}]}, 
              {RGBColor[1.0349844082724313*^-8, 0, 0.9999999896501559], 
               PointSize[3.104953224817294*^-10], PointBox[
                {0.31999999999999995, 0.46999999999999986}]}, 
              {RGBColor[0.2500000007003495, 0, 0.7499999992996504], PointSize[
                0.007500000021010485], PointBox[{0.33999999999999997, 
                 0.19000000000000006}]}, {RGBColor[0.7499999978989514, 0, 
                0.25000000210104856], PointSize[0.022499999936968544], 
               PointBox[{0.33999999999999997, 0.38999999999999996}]}, 
              {RGBColor[1.4006991054603893*^-9, 0, 0.9999999985993009], 
               PointSize[4.2020973163811676*^-11], PointBox[
                {0.33999999999999997, 0.4899999999999999}]}, 
              {RGBColor[0.2500000000947819, 0, 0.749999999905218], PointSize[
                0.007500000002843457], PointBox[{0.36, 
                 0.21000000000000008}]}, {RGBColor[0.749999999715654, 0, 
                0.250000000284346], PointSize[0.022499999991469618], PointBox[
                {0.36, 0.41}]}, {RGBColor[1.8956401062592704*^-10, 0, 
                0.999999999810436], PointSize[5.686920318777811*^-12], 
               PointBox[{0.36, 0.5099999999999999}]}, {RGBColor[
                0.25000000001282724, 0, 0.7499999999871727], PointSize[
                0.007500000000384817], PointBox[{0.38, 0.2300000000000001}]}, 
              {RGBColor[0.7499999999615179, 0, 0.2500000000384821], PointSize[
                0.022499999998845537], PointBox[{0.38, 0.43}]}, 
              {RGBColor[0.2500000000017359, 0, 0.749999999998264], PointSize[
                0.007500000000052076], PointBox[{0.4, 0.2500000000000001}]}, 
              {RGBColor[0.7499999999947919, 0, 0.25000000000520806], 
               PointSize[0.022499999999843756], PointBox[{0.4, 0.45}]}}, 
             {DisplayFunction -> Identity, ImagePadding -> {{23., 0.5}, 
                {16., 0.5000000000001137}}, Frame -> True}], 
            {673.5002763498891, -313.5636716822693}, ImageScaled[{0.5, 0.5}], 
            {483.54763667431536, 597.2641365376558}, BaseStyle -> 
             {Graphics3DBoxOptions -> {SphericalRegion -> False}}]}}, {}}, 
        ImageSize -> 864, {PlotRangePadding -> {6, 5}, 
         PlotRange -> {{0, 929.8022549201745}, {-627.1273433645385, 0}}}, 
        ImageSize -> 864], "Out[68]="}}|>, 
   <|"Code" -> "values = {};\nScan[(doit[#, calculateFAST]) &, Table[x, {x, \
0.1, 0.2, 0.005}]]", "Reset" -> False, "InLabel" -> "In[69]:=", 
    "Cells" -> {}|>, <|"Code" -> "scale = 0.03;\npts = Map[specresults[#] /. \
rule[#] &, values];\npts1 = pointswithsize @  pts[[All, 1]];\npts2 = \
pointswithsize @  pts[[All, 2]];\nGraphicsRow[{Graphics[pts1, Frame -> True], \
Graphics[pts2, Frame -> True]}, ImageSize -> 12 72]", "Reset" -> False, 
    "InLabel" -> "In[71]:=", "Cells" -> 
     {{"Output", GraphicsBox[
        {{}, {{InsetBox[GraphicsBox[{{RGBColor[0.49335164249755575, 0, 
                0.5066483575024443], PointSize[0.014800549274926671], 
               PointBox[{0.1, -0.6499999999999999}]}, {RGBColor[
                0.006648354451823921, 0, 0.9933516455481761], PointSize[
                0.0001994506335547176], PointBox[{0.1, -0.5}]}, 
              {RGBColor[3.0506205752095738*^-9, 0, 0.9999999969493795], 
               PointSize[9.151861725628721*^-11], PointBox[{0.1, -0.45}]}, 
              {RGBColor[3.050620575209574*^-9, 0, 0.9999999969493795], 
               PointSize[9.151861725628722*^-11], PointBox[{0.1, 0.45}]}, 
              {RGBColor[0.006648354451823921, 0, 0.9933516455481761], 
               PointSize[0.0001994506335547176], PointBox[{0.1, 0.5}]}, 
              {RGBColor[0.49335164249755536, 0, 0.5066483575024446], 
               PointSize[0.014800549274926661], PointBox[{0.1, 
                 0.6499999999999999}]}, {RGBColor[0.48913245545837036, 0, 
                0.5108675445416296], PointSize[0.01467397366375111], PointBox[
                {0.10500000000000001, -0.6499999999999999}]}, 
              {RGBColor[0.010867541517098482, 0, 0.9891324584829015], 
               PointSize[0.00032602624551295446], PointBox[
                {0.10500000000000001, -0.5}]}, {RGBColor[
                3.0245313972608854*^-9, 0, 0.9999999969754686], PointSize[
                9.073594191782656*^-11], PointBox[{0.10500000000000001, 
                 -0.45}]}, {RGBColor[3.024531397260886*^-9, 0, 
                0.9999999969754686], PointSize[9.073594191782657*^-11], 
               PointBox[{0.10500000000000001, 0.45}]}, {RGBColor[
                0.010867541517098482, 0, 0.9891324584829015], PointSize[
                0.00032602624551295446], PointBox[{0.10500000000000001, 
                 0.5}]}, {RGBColor[0.48913245545837003, 0, 0.51086754454163], 
               PointSize[0.0146739736637511], PointBox[{0.10500000000000001, 
                 0.6499999999999999}]}, {RGBColor[0.48233157510411057, 0, 
                0.5176684248958894], PointSize[0.014469947253123316], 
               PointBox[{0.11, -0.6499999999999999}]}, {RGBColor[
                0.017668421913411215, 0, 0.9823315780865888], PointSize[
                0.0005300526574023364], PointBox[{0.11, -0.5}]}, 
              {RGBColor[2.9824784197270236*^-9, 0, 0.9999999970175216], 
               PointSize[8.94743525918107*^-11], PointBox[{0.11, -0.45}]}, 
              {RGBColor[2.982478419727024*^-9, 0, 0.9999999970175216], 
               PointSize[8.947435259181072*^-11], PointBox[{0.11, 0.45}]}, 
              {RGBColor[0.017668421913411215, 0, 0.9823315780865888], 
               PointSize[0.0005300526574023364], PointBox[{0.11, 0.5}]}, 
              {RGBColor[0.48233157510411023, 0, 0.5176684248958898], 
               PointSize[0.014469947253123306], PointBox[{0.11, 
                 0.6499999999999999}]}, {RGBColor[0.47152250531116957, 0, 
                0.5284774946888304], PointSize[0.014145675159335087], 
               PointBox[{0.115, -0.6499999999999999}]}, {RGBColor[
                0.028477491773189766, 0, 0.9715225082268102], PointSize[
                0.0008543247531956929], PointBox[{0.115, -0.5}]}, 
              {RGBColor[2.9156409596502885*^-9, 0, 0.999999997084359], 
               PointSize[8.746922878950865*^-11], PointBox[{0.115, -0.45}]}, 
              {RGBColor[2.915640959650289*^-9, 0, 0.999999997084359], 
               PointSize[8.746922878950866*^-11], PointBox[{0.115, 0.45}]}, 
              {RGBColor[0.028477491773189766, 0, 0.9715225082268102], 
               PointSize[0.0008543247531956929], PointBox[{0.115, 0.5}]}, 
              {RGBColor[0.47152250531116924, 0, 0.5284774946888308], 
               PointSize[0.014145675159335076], PointBox[{0.115, 
                 0.6499999999999999}]}, {RGBColor[0.45472149669768747, 0, 
                0.5452785033023125], PointSize[0.013641644900930623], 
               PointBox[{0.12000000000000001, -0.6499999999999999}]}, 
              {RGBColor[0.04527850049056016, 0, 0.9547214995094399], 
               PointSize[0.0013583550147168047], PointBox[
                {0.12000000000000001, -0.5}]}, {RGBColor[
                2.8117525803573874*^-9, 0, 0.9999999971882474], PointSize[
                8.435257741072162*^-11], PointBox[{0.12000000000000001, 
                 -0.45}]}, {RGBColor[2.811752580357388*^-9, 0, 
                0.9999999971882474], PointSize[8.435257741072164*^-11], 
               PointBox[{0.12000000000000001, 0.45}]}, {RGBColor[
                0.04527850049056016, 0, 0.9547214995094399], PointSize[
                0.0013583550147168047], PointBox[{0.12000000000000001, 
                 0.5}]}, {RGBColor[0.45472149669768713, 0, 
                0.5452785033023129], PointSize[0.013641644900930613], 
               PointBox[{0.12000000000000001, 0.6499999999999999}]}, 
              {RGBColor[0.4294905370567248, 0, 0.5705094629432752], PointSize[
                0.012884716111701744], PointBox[{0.125, 
                 -0.6499999999999999}]}, {RGBColor[0.07050946028753745, 0, 
                0.9294905397124625], PointSize[0.0021152838086261234], 
               PointBox[{0.125, -0.5}]}, {RGBColor[2.6557379287726723*^-9, 0, 
                0.999999997344262], PointSize[7.967213786318017*^-11], 
               PointBox[{0.125, -0.45}]}, {RGBColor[2.6557379287726727*^-9, 
                0, 0.999999997344262], PointSize[7.967213786318018*^-11], 
               PointBox[{0.125, 0.45}]}, {RGBColor[0.07050946028753745, 0, 
                0.9294905397124625], PointSize[0.0021152838086261234], 
               PointBox[{0.125, 0.5}]}, {RGBColor[0.42949053705672446, 0, 
                0.5705094629432755], PointSize[0.012884716111701734], 
               PointBox[{0.125, 0.6499999999999999}]}, {RGBColor[
                0.39349301916551643, 0, 0.6065069808344836], PointSize[
                0.011804790574965493], PointBox[{0.13, 
                 -0.6499999999999999}]}, {RGBColor[0.10650697840133512, 0, 
                0.8934930215986648], PointSize[0.0031952093520400534], 
               PointBox[{0.13, -0.5}]}, {RGBColor[2.4331486855718877*^-9, 0, 
                0.9999999975668513], PointSize[7.299446056715663*^-11], 
               PointBox[{0.13, -0.45}]}, {RGBColor[2.433148685571888*^-9, 0, 
                0.9999999975668513], PointSize[7.299446056715665*^-11], 
               PointBox[{0.13, 0.45}]}, {RGBColor[0.10650697840133512, 0, 
                0.8934930215986648], PointSize[0.0031952093520400534], 
               PointBox[{0.13, 0.5}]}, {RGBColor[0.39349301916551616, 0, 
                0.6065069808344838], PointSize[0.011804790574965484], 
               PointBox[{0.13, 0.6499999999999999}]}, {RGBColor[
                0.3457192255397959, 0, 0.6542807744602042], PointSize[
                0.010371576766193876], PointBox[{0.135, 
                 -0.6499999999999999}]}, {RGBColor[0.15428077232246287, 0, 
                0.8457192276775372], PointSize[0.004628423169673886], 
               PointBox[{0.135, -0.5}]}, {RGBColor[2.1377413022040274*^-9, 0, 
                0.9999999978622587], PointSize[6.413223906612082*^-11], 
               PointBox[{0.135, -0.45}]}, {RGBColor[2.137741302204028*^-9, 0, 
                0.9999999978622587], PointSize[6.413223906612083*^-11], 
               PointBox[{0.135, 0.45}]}, {RGBColor[0.15428077232246287, 0, 
                0.8457192276775372], PointSize[0.004628423169673886], 
               PointBox[{0.135, 0.5}]}, {RGBColor[0.34571922553979567, 0, 
                0.6542807744602044], PointSize[0.01037157676619387], PointBox[
                {0.135, 0.6499999999999999}]}, {RGBColor[0.2880584413566506, 
                0, 0.7119415586433494], PointSize[0.008641753240699518], 
               PointBox[{0.14, -0.6499999999999999}]}, {RGBColor[
                0.21194155686215135, 0, 0.7880584431378487], PointSize[
                0.00635824670586454], PointBox[{0.14, -0.5}]}, 
              {RGBColor[1.781198099628811*^-9, 0, 0.9999999982188019], 
               PointSize[5.343594298886433*^-11], PointBox[{0.14, -0.45}]}, 
              {RGBColor[1.7811980996288112*^-9, 0, 0.9999999982188019], 
               PointSize[5.3435942988864335*^-11], PointBox[{0.14, 0.45}]}, 
              {RGBColor[0.21194155686215135, 0, 0.7880584431378487], 
               PointSize[0.00635824670586454], PointBox[{0.14, 0.5}]}, 
              {RGBColor[0.28805844135665043, 0, 0.7119415586433495], 
               PointSize[0.008641753240699513], PointBox[{0.14, 
                 0.6499999999999999}]}, {RGBColor[0.2259313803075009, 0, 
                0.7740686196924991], PointSize[0.006777941409225027], 
               PointBox[{0.14500000000000002, -0.6499999999999999}]}, 
              {RGBColor[0.2740686182954613, 0, 0.7259313817045387], PointSize[
                0.008222058548863839], PointBox[{0.14500000000000002, 
                 -0.5}]}, {RGBColor[1.3970378488300586*^-9, 0, 
                0.9999999986029622], PointSize[4.191113546490176*^-11], 
               PointBox[{0.14500000000000002, -0.45}]}, {RGBColor[
                1.3970378488300588*^-9, 0, 0.9999999986029622], PointSize[
                4.1911135464901764*^-11], PointBox[{0.14500000000000002, 
                 0.45}]}, {RGBColor[0.2740686182954613, 0, 
                0.7259313817045387], PointSize[0.008222058548863839], 
               PointBox[{0.14500000000000002, 0.5}]}, {RGBColor[
                0.22593138030750073, 0, 0.7740686196924993], PointSize[
                0.006777941409225022], PointBox[{0.14500000000000002, 
                 0.6499999999999999}]}, {RGBColor[0.16666666632312954, 0, 
                0.8333333336768705], PointSize[0.0049999999896938865], 
               PointBox[{0.15000000000000002, -0.6499999999999999}]}, 
              {RGBColor[0.3333333326462937, 0, 0.6666666673537063], PointSize[
                0.009999999979388812], PointBox[{0.15000000000000002, 
                 -0.5}]}, {RGBColor[1.0305768090950392*^-9, 0, 
                0.9999999989694232], PointSize[3.0917304272851176*^-11], 
               PointBox[{0.15000000000000002, -0.45}]}, {RGBColor[
                1.0305768090950394*^-9, 0, 0.9999999989694232], PointSize[
                3.091730427285118*^-11], PointBox[{0.15000000000000002, 
                 0.45}]}, {RGBColor[0.3333333326462937, 0, 
                0.6666666673537063], PointSize[0.009999999979388812], 
               PointBox[{0.15000000000000002, 0.5}]}, {RGBColor[
                0.16666666632312943, 0, 0.8333333336768706], PointSize[
                0.004999999989693883], PointBox[{0.15000000000000002, 
                 0.6499999999999999}]}, {RGBColor[0.11634826864203547, 0, 
                0.8836517313579645], PointSize[0.003490448059261064], 
               PointBox[{0.155, -0.6499999999999999}]}, {RGBColor[
                0.38365173063852964, 0, 0.6163482693614704], PointSize[
                0.011509551919155888], PointBox[{0.155, -0.5}]}, 
              {RGBColor[7.194349661279637*^-10, 0, 0.999999999280565], 
               PointSize[2.158304898383891*^-11], PointBox[{0.155, -0.45}]}, 
              {RGBColor[7.194349661279638*^-10, 0, 0.999999999280565], 
               PointSize[2.1583048983838914*^-11], PointBox[{0.155, 0.45}]}, 
              {RGBColor[0.38365173063852964, 0, 0.6163482693614704], 
               PointSize[0.011509551919155888], PointBox[{0.155, 0.5}]}, 
              {RGBColor[0.11634826864203539, 0, 0.8836517313579646], 
               PointSize[0.0034904480592610615], PointBox[{0.155, 
                 0.6499999999999999}]}, {RGBColor[0.07768120167385385, 0, 
                0.9223187983261462], PointSize[0.0023304360502156155], 
               PointBox[{0.16, -0.6499999999999999}]}, {RGBColor[
                0.4223187978458075, 0, 0.5776812021541925], PointSize[
                0.012669563935374224], PointBox[{0.16, -0.5}]}, 
              {RGBColor[4.803386706763362*^-10, 0, 0.9999999995196613], 
               PointSize[1.4410160120290083*^-11], PointBox[{0.16, -0.45}]}, 
              {RGBColor[4.803386706763363*^-10, 0, 0.9999999995196613], 
               PointSize[1.4410160120290087*^-11], PointBox[{0.16, 0.45}]}, 
              {RGBColor[0.4223187978458075, 0, 0.5776812021541925], PointSize[
                0.012669563935374224], PointBox[{0.16, 0.5}]}, 
              {RGBColor[0.0776812016738538, 0, 0.9223187983261462], PointSize[
                0.0023304360502156138], PointBox[{0.16, 
                 0.6499999999999999}]}, {RGBColor[0.050183782310580245, 0, 
                0.9498162176894197], PointSize[0.0015055134693174074], 
               PointBox[{0.165, -0.6499999999999999}]}, {RGBColor[
                0.4498162173791104, 0, 0.5501837826208896], PointSize[
                0.01349448652137331], PointBox[{0.165, -0.5}]}, 
              {RGBColor[3.1030945409136406*^-10, 0, 0.9999999996896906], 
               PointSize[9.309283622740922*^-12], PointBox[{0.165, -0.45}]}, 
              {RGBColor[3.103094540913641*^-10, 0, 0.9999999996896906], 
               PointSize[9.309283622740923*^-12], PointBox[{0.165, 0.45}]}, 
              {RGBColor[0.4498162173791104, 0, 0.5501837826208896], PointSize[
                0.01349448652137331], PointBox[{0.165, 0.5}]}, 
              {RGBColor[0.050183782310580204, 0, 0.9498162176894198], 
               PointSize[0.001505513469317406], PointBox[{0.165, 
                 0.6499999999999999}]}, {RGBColor[0.03168946915409936, 0, 
                0.9683105308459007], PointSize[0.0009506840746229809], 
               PointBox[{0.17, -0.6499999999999999}]}, {RGBColor[
                0.46831053064995004, 0, 0.53168946935005], PointSize[
                0.014049315919498501], PointBox[{0.17, -0.5}]}, 
              {RGBColor[1.959505924203822*^-10, 0, 0.9999999998040494], 
               PointSize[5.878517772611466*^-12], PointBox[{0.17, -0.45}]}, 
              {RGBColor[1.9595059242038222*^-10, 0, 0.9999999998040494], 
               PointSize[5.8785177726114665*^-12], PointBox[{0.17, 0.45}]}, 
              {RGBColor[0.46831053064995004, 0, 0.53168946935005], PointSize[
                0.014049315919498501], PointBox[{0.17, 0.5}]}, 
              {RGBColor[0.03168946915409934, 0, 0.9683105308459007], 
               PointSize[0.0009506840746229802], PointBox[{0.17, 
                 0.6499999999999999}]}, {RGBColor[0.019712211234925434, 0, 
                0.9802877887650746], PointSize[0.000591366337047763], 
               PointBox[{0.175, -0.6499999999999999}]}, {RGBColor[
                0.4802877886431849, 0, 0.5197122113568151], PointSize[
                0.014408633659295546], PointBox[{0.175, -0.5}]}, 
              {RGBColor[1.2188968677942281*^-10, 0, 0.9999999998781103], 
               PointSize[3.656690603382684*^-12], PointBox[{0.175, -0.45}]}, 
              {RGBColor[1.2188968677942284*^-10, 0, 0.9999999998781103], 
               PointSize[3.656690603382685*^-12], PointBox[{0.175, 0.45}]}, 
              {RGBColor[0.4802877886431849, 0, 0.5197122113568151], PointSize[
                0.014408633659295546], PointBox[{0.175, 0.5}]}, 
              {RGBColor[0.01971221123492542, 0, 0.9802877887650746], 
               PointSize[0.0005913663370477626], PointBox[{0.175, 
                 0.6499999999999999}]}, {RGBColor[0.01214444883780753, 0, 
                0.9878555511621925], PointSize[0.0003643334651342259], 
               PointBox[{0.18, -0.6499999999999999}]}, {RGBColor[
                0.48785555108709766, 0, 0.5121444489129023], PointSize[
                0.01463566653261293], PointBox[{0.18, -0.5}]}, 
              {RGBColor[0.48785555108709766, 0, 0.5121444489129023], 
               PointSize[0.01463566653261293], PointBox[{0.18, 
                 0.49999999999999994}]}, {RGBColor[0.012144448837807522, 0, 
                0.9878555511621925], PointSize[0.0003643334651342256], 
               PointBox[{0.18, 0.6499999999999999}]}, {RGBColor[
                0.007437056038520977, 0, 0.992562943961479], PointSize[
                0.0002231116811556293], PointBox[{0.185, 
                 -0.6499999999999999}]}, {RGBColor[0.49256294391549227, 0, 
                0.5074370560845077], PointSize[0.014776888317464768], 
               PointBox[{0.185, -0.5}]}, {RGBColor[0.49256294391549227, 0, 
                0.5074370560845077], PointSize[0.014776888317464768], 
               PointBox[{0.185, 0.5}]}, {RGBColor[0.007437056038520972, 0, 
                0.992562943961479], PointSize[0.00022311168115562915], 
               PointBox[{0.185, 0.6499999999999999}]}, {RGBColor[
                0.00453735742190223, 0, 0.9954626425780978], PointSize[
                0.00013612072265706688], PointBox[{0.19, 
                 -0.6499999999999999}]}, {RGBColor[0.4954626425500412, 0, 
                0.5045373574499588], PointSize[0.014863879276501235], 
               PointBox[{0.19, -0.5}]}, {RGBColor[0.4954626425500412, 0, 
                0.5045373574499588], PointSize[0.014863879276501235], 
               PointBox[{0.19, 0.49999999999999994}]}, {RGBColor[
                0.004537357421902226, 0, 0.9954626425780978], PointSize[
                0.00013612072265706677], PointBox[{0.19, 
                 0.6499999999999999}]}, {RGBColor[0.002761908120590402, 0, 
                0.9972380918794096], PointSize[0.00008285724361771205], 
               PointBox[{0.195, -0.6499999999999999}]}, {RGBColor[
                0.4972380918623315, 0, 0.5027619081376685], PointSize[
                0.014917142755869944], PointBox[{0.195, -0.5}]}, 
              {RGBColor[0.4972380918623315, 0, 0.5027619081376685], PointSize[
                0.014917142755869944], PointBox[{0.195, 0.5}]}, 
              {RGBColor[0.0027619081205903996, 0, 0.9972380918794096], 
               PointSize[0.00008285724361771199], PointBox[{0.195, 
                 0.6499999999999999}]}, {RGBColor[0.0016788308132164372, 0, 
                0.9983211691867836], PointSize[0.000050364924396493116], 
               PointBox[{0.2, -0.6499999999999999}]}, {RGBColor[
                0.49832116917640257, 0, 0.5016788308235974], PointSize[
                0.014949635075292076], PointBox[{0.2, -0.5}]}, 
              {RGBColor[0.49832116917640257, 0, 0.5016788308235974], 
               PointSize[0.014949635075292076], PointBox[{0.2, 
                 0.49999999999999994}]}, {RGBColor[0.0016788308132164361, 0, 
                0.9983211691867836], PointSize[0.00005036492439649308], 
               PointBox[{0.2, 0.6499999999999999}]}}, 
             {DisplayFunction -> Identity, ImagePadding -> {{23., 
                8.836177147239269}, {16.000000000000007, 0.5}}, 
              Frame -> True}], {55.47512498038532, -453.6}, 
            ImageScaled[{0.5, 0.5}], {99.53652223926382, 864}, 
            BaseStyle -> {Graphics3DBoxOptions -> {SphericalRegion -> 
                 False}}], InsetBox[GraphicsBox[
             {{RGBColor[0.49667581971661573, 0, 0.5033241802833843], 
               PointSize[0.014900274591498472], PointBox[{0.1, 
                 -0.049999999999999906}]}, {RGBColor[3.0711754949596555*^-9, 
                0, 0.9999999969288245], PointSize[9.213526484878966*^-11], 
               PointBox[{0.1, 0.05}]}, {RGBColor[0.009972534707801536, 0, 
                0.9900274652921984], PointSize[0.0002991760412340461], 
               PointBox[{0.1, 0.15000000000000002}]}, {RGBColor[
                0.4933516425044074, 0, 0.5066483574955927], PointSize[
                0.01480054927513222], PointBox[{0.1, 0.24999999999999992}]}, 
              {RGBColor[0.49456622621279905, 0, 0.505433773787201], PointSize[
                0.014836986786383972], PointBox[{0.10500000000000001, 
                 -0.0449999999999999}]}, {RGBColor[3.0368919657899486*^-9, 0, 
                0.999999996963108], PointSize[9.110675897369845*^-11], 
               PointBox[{0.10500000000000001, 0.05500000000000001}]}, 
              {RGBColor[0.01630131528781855, 0, 0.9836986847121815], 
               PointSize[0.0004890394586345565], PointBox[
                {0.10500000000000001, 0.15500000000000003}]}, 
              {RGBColor[0.48913245546249057, 0, 0.5108675445375095], 
               PointSize[0.014673973663874717], PointBox[
                {0.10500000000000001, 0.2549999999999999}]}, 
              {RGBColor[0.49116578605835154, 0, 0.5088342139416484], 
               PointSize[0.014734973581750545], PointBox[{0.11, 
                 -0.03999999999999991}]}, {RGBColor[2.989871244601782*^-9, 0, 
                0.9999999970101288], PointSize[8.969613733805345*^-11], 
               PointBox[{0.11, 0.06}]}, {RGBColor[0.02650263584520242, 0, 
                0.9734973641547976], PointSize[0.0007950790753560725], 
               PointBox[{0.11, 0.16}]}, {RGBColor[0.4823315751065749, 0, 
                0.5176684248934251], PointSize[0.014469947253197245], 
               PointBox[{0.11, 0.2599999999999999}]}, {RGBColor[
                0.48576125119630287, 0, 0.5142387488036971], PointSize[
                0.014572837535889085], PointBox[{0.115, 
                 -0.034999999999999906}]}, {RGBColor[2.920024448541677*^-9, 
                0, 0.9999999970799756], PointSize[8.760073345625031*^-11], 
               PointBox[{0.115, 0.065}]}, {RGBColor[0.04271624057104212, 0, 
                0.9572837594289578], PointSize[0.0012814872171312635], 
               PointBox[{0.115, 0.165}]}, {RGBColor[0.4715225053126307, 0, 
                0.5284774946873694], PointSize[0.01414567515937892], PointBox[
                {0.115, 0.2649999999999999}]}, {RGBColor[0.47736074694211256, 
                0, 0.5226392530578874], PointSize[0.014320822408263377], 
               PointBox[{0.12000000000000001, -0.029999999999999902}]}, 
              {RGBColor[2.8143165668270167*^-9, 0, 0.9999999971856834], 
               PointSize[8.44294970048105*^-11], PointBox[
                {0.12000000000000001, 0.07}]}, {RGBColor[0.06791775354502884, 
                0, 0.9320822464549712], PointSize[0.0020375326063508652], 
               PointBox[{0.12000000000000001, 0.17}]}, {RGBColor[
                0.45472149669854217, 0, 0.5452785033014578], PointSize[
                0.013641644900956264], PointBox[{0.12000000000000001, 
                 0.2699999999999999}]}, {RGBColor[0.46474526720000353, 0, 
                0.5352547327999965], PointSize[0.013942358016000106], 
               PointBox[{0.125, -0.02499999999999991}]}, {RGBColor[
                2.657206775912285*^-9, 0, 0.9999999973427932], PointSize[
                7.971620327736854*^-11], PointBox[{0.125, 0.075}]}, 
              {RGBColor[0.10576419308557526, 0, 0.8942358069144247], 
               PointSize[0.0031729257925672575], PointBox[{0.125, 0.175}]}, 
              {RGBColor[0.4294905370572144, 0, 0.5705094629427856], PointSize[
                0.012884716111716432], PointBox[{0.125, 
                 0.2749999999999999}]}, {RGBColor[0.4467465083659116, 0, 
                0.5532534916340883], PointSize[0.013402395250977348], 
               PointBox[{0.13, -0.019999999999999907}]}, {RGBColor[
                2.4339649160240267*^-9, 0, 0.9999999975660351], PointSize[
                7.30189474807208*^-11], PointBox[{0.13, 0.08}]}, 
              {RGBColor[0.15976047003433516, 0, 0.8402395299656649], 
               PointSize[0.004792814101030054], PointBox[{0.13, 0.18}]}, 
              {RGBColor[0.3934930191657885, 0, 0.6065069808342115], PointSize[
                0.011804790574973655], PointBox[{0.13, 0.2799999999999999}]}, 
              {RGBColor[0.4228596117008821, 0, 0.577140388299118], PointSize[
                0.012685788351026463], PointBox[{0.135, 
                 -0.014999999999999902}]}, {RGBColor[2.1381762649401534*^-9, 
                0, 0.9999999978618237], PointSize[6.41452879482046*^-11], 
               PointBox[{0.135, 0.085}]}, {RGBColor[0.23142116062100063, 0, 
                0.7685788393789994], PointSize[0.006942634818630018], 
               PointBox[{0.135, 0.185}]}, {RGBColor[0.3457192255399409, 0, 
                0.6542807744600592], PointSize[0.010371576766198227], 
               PointBox[{0.135, 0.2849999999999999}]}, {RGBColor[
                0.39402921978765276, 0, 0.6059707802123473], PointSize[
                0.011820876593629582], PointBox[{0.14, 
                 -0.009999999999999898}]}, {RGBColor[1.7814179169373256*^-9, 
                0, 0.9999999982185821], PointSize[5.3442537508119766*^-11], 
               PointBox[{0.14, 0.09000000000000001}]}, {RGBColor[
                0.3179123370742053, 0, 0.6820876629257947], PointSize[
                0.009537370112226159], PointBox[{0.14, 0.19}]}, 
              {RGBColor[0.2880584413567239, 0, 0.711941558643276], PointSize[
                0.008641753240701718], PointBox[{0.14, 0.2899999999999999}]}, 
              {RGBColor[0.3629656894551965, 0, 0.6370343105448035], PointSize[
                0.010888970683655895], PointBox[{0.14500000000000002, 
                 -0.004999999999999893}]}, {RGBColor[1.3971424196694657*^-9, 
                0, 0.9999999986028576], PointSize[4.191427259008397*^-11], 
               PointBox[{0.14500000000000002, 0.09500000000000001}]}, 
              {RGBColor[0.4111029288401253, 0, 0.5888970711598747], PointSize[
                0.012333087865203757], PointBox[{0.14500000000000002, 
                 0.195}]}, {RGBColor[0.22593138030753573, 0, 
                0.7740686196924642], PointSize[0.006777941409226071], 
               PointBox[{0.14500000000000002, 0.29499999999999993}]}, 
              {RGBColor[0.33333333264626064, 0, 0.6666666673537394], 
               PointSize[0.009999999979387818], PointBox[
                {0.15000000000000002, 0}]}, {RGBColor[1.030623597209787*^-9, 
                0, 0.9999999989693764], PointSize[3.091870791629361*^-11], 
               PointBox[{0.15000000000000002, 0.10000000000000002}]}, 
              {RGBColor[0.4999999999999705, 0, 0.5000000000000295], PointSize[
                0.014999999999999115], PointBox[{0.15000000000000002, 0.2}]}, 
              {RGBColor[0.16666666632314514, 0, 0.8333333336768549], 
               PointSize[0.004999999989694354], PointBox[
                {0.15000000000000002, 0.29999999999999993}]}, 
              {RGBColor[0.3081741339612935, 0, 0.6918258660387064], PointSize[
                0.009245224018838805], PointBox[{0.155, 
                 0.005000000000000088}]}, {RGBColor[7.194547768124688*^-10, 
                0, 0.9999999992805452], PointSize[2.1583643304374064*^-11], 
               PointBox[{0.155, 0.105}]}, {RGBColor[0.5754775966772097, 0, 
                0.42452240332279034], PointSize[0.01726432790031629], 
               PointBox[{0.155, 0.20500000000000002}]}, {RGBColor[
                0.11634826864204208, 0, 0.8836517313579579], PointSize[
                0.0034904480592612623], PointBox[{0.155, 
                 0.30499999999999994}]}, {RGBColor[0.2888406005967548, 0, 
                0.7111593994032452], PointSize[0.008665218017902643], 
               PointBox[{0.16, 0.010000000000000092}]}, {RGBColor[
                4.803466931490917*^-10, 0, 0.9999999995196533], PointSize[
                1.441040079447275*^-11], PointBox[{0.16, 0.11}]}, 
              {RGBColor[0.633478197249042, 0, 0.366521802750958], PointSize[
                0.019004345917471258], PointBox[{0.16, 
                 0.21000000000000002}]}, {RGBColor[0.07768120167385653, 0, 
                0.9223187983261435], PointSize[0.0023304360502156957], 
               PointBox[{0.16, 0.30999999999999994}]}, {RGBColor[
                0.2750918910001342, 0, 0.7249081089998658], PointSize[
                0.008252756730004026], PointBox[{0.165, 
                 0.015000000000000097}]}, {RGBColor[3.103125975551785*^-10, 
                0, 0.9999999996896874], PointSize[9.309377926655355*^-12], 
               PointBox[{0.165, 0.115}]}, {RGBColor[0.6747243263789718, 0, 
                0.32527567362102816], PointSize[0.020241729791369154], 
               PointBox[{0.165, 0.21500000000000002}]}, {RGBColor[
                0.05018378231058129, 0, 0.9498162176894187], PointSize[
                0.0015055134693174386], PointBox[{0.165, 
                 0.31499999999999995}]}, {RGBColor[0.26584473447907386, 0, 
                0.7341552655209261], PointSize[0.007975342034372215], 
               PointBox[{0.17, 0.0200000000000001}]}, {RGBColor[
                1.9595179638243277*^-10, 0, 0.9999999998040482], PointSize[
                5.878553891472983*^-12], PointBox[{0.17, 
                 0.12000000000000001}]}, {RGBColor[0.7024657961708745, 0, 
                0.29753420382912554], PointSize[0.021073973885126232], 
               PointBox[{0.17, 0.22000000000000003}]}, {RGBColor[
                0.031689469154099766, 0, 0.9683105308459002], PointSize[
                0.0009506840746229929], PointBox[{0.17, 
                 0.31999999999999995}]}, {RGBColor[0.2598561055565176, 0, 
                0.7401438944434824], PointSize[0.007795683166695528], 
               PointBox[{0.175, 0.025000000000000078}]}, {RGBColor[
                1.218901410200107*^-10, 0, 0.9999999998781098], PointSize[
                3.6567042306003205*^-12], PointBox[{0.175, 
                 0.12499999999999999}]}, {RGBColor[0.7204316830866666, 0, 
                0.2795683169133334], PointSize[0.021612950492599998], 
               PointBox[{0.175, 0.22499999999999998}]}, {RGBColor[
                0.019712211234925583, 0, 0.9802877887650744], PointSize[
                0.0005913663370477675], PointBox[{0.175, 
                 0.3249999999999999}]}, {RGBColor[0.25607222438135624, 0, 
                0.7439277756186438], PointSize[0.0076821667314406865], 
               PointBox[{0.18, 0.030000000000000082}]}, {RGBColor[
                0.7317833267057411, 0, 0.2682166732942589], PointSize[
                0.02195349980117223], PointBox[{0.18, 0.22999999999999998}]}, 
              {RGBColor[0.012144448837807588, 0, 0.9878555511621924], 
               PointSize[0.0003643334651342276], PointBox[{0.18, 
                 0.3299999999999999}]}, {RGBColor[0.253718527996267, 0, 
                0.746281472003733], PointSize[0.007611555839888009], PointBox[
                {0.185, 0.03500000000000009}]}, {RGBColor[0.738844415919225, 
                0, 0.261155584080775], PointSize[0.02216533247757675], 
               PointBox[{0.185, 0.235}]}, {RGBColor[0.007437056038520999, 0, 
                0.992562943961479], PointSize[0.00022311168115562996], 
               PointBox[{0.185, 0.3349999999999999}]}, {RGBColor[
                0.25226867869692265, 0, 0.7477313213030774], PointSize[
                0.007568060360907679], PointBox[{0.19, 
                 0.04000000000000009}]}, {RGBColor[0.7431939638531183, 0, 
                0.2568060361468817], PointSize[0.022295818915593547], 
               PointBox[{0.19, 0.24}]}, {RGBColor[0.004537357421902238, 0, 
                0.9954626425780978], PointSize[0.00013612072265706713], 
               PointBox[{0.19, 0.3399999999999999}]}, {RGBColor[
                0.2513809540517561, 0, 0.7486190459482439], PointSize[
                0.007541428621552683], PointBox[{0.195, 
                 0.045000000000000095}]}, {RGBColor[0.7458571378105754, 0, 
                0.2541428621894246], PointSize[0.02237571413431726], PointBox[
                {0.195, 0.245}]}, {RGBColor[0.0027619081205904044, 0, 
                0.9972380918794096], PointSize[0.00008285724361771213], 
               PointBox[{0.195, 0.3449999999999999}]}, {RGBColor[
                0.25083941540141763, 0, 0.7491605845985824], PointSize[
                0.007525182462042528], PointBox[{0.2, 0.0500000000000001}]}, 
              {RGBColor[0.7474817537749848, 0, 0.2525182462250152], PointSize[
                0.022424452613249542], PointBox[{0.2, 0.25}]}, 
              {RGBColor[0.0016788308132164383, 0, 0.9983211691867836], 
               PointSize[0.00005036492439649315], PointBox[{0.2, 
                 0.3499999999999999}]}}, {DisplayFunction -> Identity, 
              ImagePadding -> {{17., 7.357363861386162}, {16.000000000000007, 
                 0.5}}, Frame -> True}], {238.09476852449444, -453.6}, 
            ImageScaled[{0.5, 0.5}], {242.87530940594075, 864}, 
            BaseStyle -> {Graphics3DBoxOptions -> {SphericalRegion -> 
                 False}}]}}, {}}, ImageSize -> 864, 
        {PlotRangePadding -> {6, 5}, PlotRange -> {{0, 365.23928708821825}, 
           {-907.2, 0}}}, ImageSize -> 864], "Out[75]="}}|>}|>
