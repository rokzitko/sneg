<|"Source" -> "lindbladadjoint.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegbosonoperators[a];\nsnegrealconstants[w, g, \
nb];\njumps = {{g (nb + 1), a[AN]}, {g nb, \
a[CR]}};\nSimplify[{lindbladadjoint[number[a[]], w number[a[]], jumps], \
lindbladadjoint[a[AN], w number[a[]], jumps]}]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[{RowBox[{"g", " ", 
             RowBox[{"(", RowBox[{"nb", "-", RowBox[{TagBox[StyleBox[
                     TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                      SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                      1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                      SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                      1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}], ",", RowBox[{RowBox[{"-", FractionBox["1", "2"]}], 
             " ", RowBox[{"(", RowBox[{"g", "+", RowBox[{"2", " ", 
                   "\[ImaginaryI]", " ", "w"}]}], ")"}], " ", 
             TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "}"}], 
       "Out[4]="}}|>, <|"Code" -> "snegspinoperators[{S, \
1/2}];\nsnegrealconstants[w, g, gp];\njumps = {{g, S[5]}, {gp, \
S[3]}};\nSimplify[{lindbladadjoint[S[5], w S[3], jumps], \
lindbladadjoint[S[3], w S[3], jumps]}]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {RowBox[{RowBox[{"-", FractionBox["1", "2"]}], " ", 
             RowBox[{"(", RowBox[{"g", "+", "gp", "+", RowBox[{"2", " ", 
                   "\[ImaginaryI]", " ", "w"}]}], ")"}], " ", 
             TagBox[StyleBox[TemplateBox[{"S", TagBox[StyleBox["\"-\"", 
                   FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                    FontColor -> RGBColor[0, 0, 1]] & ]}, "Superscript", 
                SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
           RowBox[{RowBox[{"-", FractionBox["1", "2"]}], " ", "g", " ", 
             RowBox[{"(", RowBox[{"1", "+", RowBox[{"2", " ", TagBox[
                    StyleBox[TemplateBox[{"S", TagBox[StyleBox["\"z\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}, 
                      "Superscript", SyntaxForm -> SuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}]}], ")"}]}]}], "}"}], 
       "Out[4]="}}|>, <|"Code" -> "snegspinlessfermionoperators[f];\nsnegreal\
constants[e, gin, gout];\nSimplify[lindbladadjoint[number[f[]], e \
number[f[]], {{gin, f[CR]}, {gout, f[AN]}}]]", "Reset" -> False, 
    "InLabel" -> "In[5]:=", "Cells" -> 
     {{"Output", RowBox[{"gin", "-", RowBox[
          {RowBox[{"(", RowBox[{"gin", "+", "gout"}], ")"}], " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"f", "\"\[Dagger]\""}, 
                "Superscript", SyntaxForm -> SuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"f", "\"\""}, 
                "Superscript", SyntaxForm -> SuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}]}], "Out[7]="}}|>, 
   <|"Code" -> "snegbosonoperators[a];\nsnegrealconstants[w, \
g];\nlindbladadjoint[1, w number[a[]], {{g, a[AN]}}]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {{"Output", "0", "Out[3]="}}|>, 
   <|"Code" -> "snegfermionoperators[c];\nsnegrealconstants[t];\nh = -t \
hop[c[1], c[2]];\nExpand[lindbladadjoint[c[AN, 1, UP], h, {}] + I \
liouvillian[c[AN, 1, UP], h, 1][[2]]]", "Reset" -> False, 
    "InLabel" -> "In[4]:=", "Cells" -> {{"Output", "0", "Out[7]="}}|>, 
   <|"Code" -> "snegbosonoperators[a];\nlindbladadjoint[a[AN], w number[a[]], \
{{1, a[AN]}}]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{"-", FractionBox[TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm], "2"]}], "-", RowBox[{"\[ImaginaryI]", " ", "w", 
           " ", TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
              SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
       "Out[2]="}}|>, <|"Code" -> "snegrealconstants[w];\nlindbladadjoint[a[A\
N], w number[a[]], {{1, a[AN]}}]", "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{"-", FractionBox[TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm], "2"]}], "-", RowBox[{"\[ImaginaryI]", " ", "w", 
           " ", TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
              SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
       "Out[4]="}}|>}|>
