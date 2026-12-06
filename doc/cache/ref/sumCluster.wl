<|"Source" -> "sumCluster.md", "SnegVersion" -> "2.2.2", 
 "Results" -> {<|"Code" -> "snegspinlessfermionoperators[f]; \
sneglatticeindexes[{R}, Ns];\nring = sumCluster[sum[hop[f[R], f[R+1]], {R}], \
{3}];\nExpand[ring - clusterhop[1, f, f, 1, {3}]]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {{"Output", "0", "Out[3]="}}|>, 
   <|"Code" -> "snegspinlessfermionoperators[f]; sneglatticeindexes[{R}, Ns]; \
sneglatticevectors[a1];\nsq = sumCluster[sum[hop[f[R], f[R + a1]], {R}], {2, \
2}, {a1 -> {1, 0}}]\nExpand[sq - clusterhop[1, f, f, {1, 0}, {2, 2}]]", 
    "Reset" -> False, "InLabel" -> "In[4]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{"2", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"f", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{RowBox[{"{", 
                     RowBox[{"1", ",", "0"}], "}"}]}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}], "+", RowBox[{"2", " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"f", RowBox[
                  {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{RowBox[{"{", 
                     RowBox[{"1", ",", "1"}], "}"}]}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}], "+", RowBox[{"2", " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"f", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{RowBox[{"{", 
                     RowBox[{"0", ",", "0"}], "}"}]}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}], "+", RowBox[{"2", " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"f", RowBox[
                  {RowBox[{"{", RowBox[{"1", ",", "1"}], "}"}]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{RowBox[{"{", 
                     RowBox[{"0", ",", "1"}], "}"}]}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}]}], "Out[5]="}, {"Output", "0", "Out[6]="}}|>, 
   <|"Code" -> "snegfermionoperators[c]; sneglatticeindexes[{R}, \
Ns];\nsumCluster[sum[number[c[R+3]] - number[c[R]], {R}], {3}]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", "0", "Out[2]="}}|>}|>
