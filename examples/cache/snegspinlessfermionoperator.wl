<|"Source" -> "snegspinlessfermionoperator.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegspinlessfermionoperators[c];\n{c[CR], \
c[AN]}\n{c[CR, 0], c[AN, 0]}\n{c[CR, 1], c[AN, 1]}\n{c[CR, 0, 1], c[AN, 0, \
1]}\n{c[CR, 1, 2, 3], c[AN, 1, 2, 3]}\n{c[CR, i, j, k], c[AN, k, l, m]}", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{TagBox[StyleBox[TemplateBox[{"c", "\"\[Dagger]\""}, 
              "Superscript", SyntaxForm -> SuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], ",", TagBox[StyleBox[TemplateBox[{"c", "\"\""}, 
              "Superscript", SyntaxForm -> SuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "}"}], "Out[2]="}, 
      {"Output", RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[
              {"c", RowBox[{"0"}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"0"}], "\"\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "}"}], "Out[3]="}, 
      {"Output", RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[
              {"c", RowBox[{"1"}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"1"}], "\"\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "}"}], "Out[4]="}, 
      {"Output", RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[
              {"c", RowBox[{"0", "1"}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"0", "1"}], "\"\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "}"}], "Out[5]="}, 
      {"Output", RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[
              {"c", RowBox[{"1", "2", "3"}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], ",", TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"1", "2", "3"}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}], 
       "Out[6]="}, {"Output", RowBox[
        {"{", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"i", "j", 
                 "k"}], "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", "m"}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "}"}], "Out[7]="}}|>, 
   <|"Code" -> "number[c[]]\nnumber[c[2]]", "Reset" -> False, 
    "InLabel" -> "In[8]:=", "Cells" -> 
     {{"Output", RowBox[{TagBox[StyleBox[TemplateBox[{"c", "\"\[Dagger]\""}, 
            "Superscript", SyntaxForm -> SuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", "\"\""}, 
            "Superscript", SyntaxForm -> SuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[8]="}, {"Output", 
       RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2"}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2"}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[9]="}}|>, 
   <|"Code" -> "{number[c[2]] - nc[c[CR, 2], c[AN, 2]], makebasis[{c[1], \
c[2]}], antikomutator[c[AN, 0], c[CR, 0]]}", "Reset" -> False, 
    "InLabel" -> "In[10]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[{"0", ",", 
           RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                   RowBox[{"1"}], "\"\[Dagger]\""}, "Subsuperscript", 
                  SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                  1, ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
               TagBox[StyleBox[TemplateBox[{"c", RowBox[{"2"}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}], ",", 
           "1"}], "}"}], "Out[10]="}}|>, 
   <|"Code" -> "snegfermionoperators[{g, 0}];\n{number[g[2]], g[CR, 2, 0]}", 
    "Reset" -> False, "InLabel" -> "In[11]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"g", 
                 RowBox[{"2", "0"}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"g", RowBox[{"2", "0"}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}], ",", TagBox[StyleBox[TemplateBox[
              {"g", RowBox[{"2", "0"}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}], 
       "Out[12]="}}|>}|>
