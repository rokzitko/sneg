<|"Source" -> "snegspinlessfermionoperators.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegspinlessfermionoperators[f];\n{spinof[f], \
number[f[1]], hop[f[1], f[2]]}", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{"0", ",", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"f", RowBox[{"1"}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{"1"}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}], ",", RowBox[{RowBox[{TagBox[StyleBox[
                 TemplateBox[{"f", RowBox[{"1"}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"f", RowBox[{"2"}], "\"\""}, "Subsuperscript", 
                  SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                  1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"f", RowBox[{"2"}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"f", RowBox[{"1"}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}]}]}], "}"}], "Out[2]="}}|>, 
   <|"Code" -> "{antikomutator[f[AN, 1], f[CR, 1]], nc[f[CR, 1], f[CR, 1]]}", 
    "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}], 
       "Out[3]="}}|>, 
   <|"Code" -> "snegspinlessfermionoperators[f];\nbasis[f[]]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{"1", ",", 
           TagBox[StyleBox[TemplateBox[{"f", "\"\[Dagger]\""}, "Superscript", 
              SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}], 
       "Out[2]="}}|>, <|"Code" -> "snegspinlessfermionoperators[f];\nsnegreal\
constants[t, mu, Dl];\nH = Sum[-t hop[f[j], f[j + 1]] + Dl (nc[f[CR, j], \
f[CR, j + 1]] + nc[f[AN, j + 1], f[AN, j]]), {j, 2}] - mu Sum[number[f[j]], \
{j, 3}];\nFirst[bogoliubov[H /. {t -> 1, Dl -> 1, mu -> 0}, {f[1], f[2], \
f[3]}]]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{"0.`", ",", "2.`", ",", 
           "2.`"}], "}"}], "Out[4]="}}|>, 
   <|"Code" -> "snegspinlessfermionoperators[f];\n{number[f[1]], \
antikomutator[f[AN, 1], f[CR, 1]], antikomutator[f[AN, 1], f[CR, 1, 0]]}", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"f", 
                 RowBox[{"1"}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{"1"}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}], ",", "1", ",", "0"}], "}"}], "Out[2]="}}|>, 
   <|"Code" -> 
     "snegfermionoperators[{g, 0}];\n{number[g[1]] // InputForm, g[CR, 1, \
0]}", "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{InterpretationBox[StyleBox[
             "nc[g[0, 1, 0], g[1, 1, 0]]", ShowStringCharacters -> True, 
             NumberMarks -> True], InputForm[Sneg`nc[g[0, 1, 0], 
              g[1, 1, 0]]], Editable -> True, AutoDelete -> True], ",", 
           TagBox[StyleBox[TemplateBox[{"g", RowBox[{"1", "0"}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}], 
       "Out[4]="}}|>}|>
