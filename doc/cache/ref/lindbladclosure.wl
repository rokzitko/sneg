<|"Source" -> "lindbladclosure.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegspinlessfermionoperators[f];\nsnegrealconstan\
ts[e, gin, gout];\n{ops, m, coef} = lindbladclosure[number[f[]], e \
number[f[]], {{gin, f[CR]}, {gout, f[AN]}}]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {RowBox[{"{", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                    {"f", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                     SuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"f", "\"\""}, "Superscript", 
                    SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                    1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
               "1"}], "}"}], ",", RowBox[{"{", RowBox[{RowBox[
                {"{", RowBox[{RowBox[{RowBox[{"-", "gin"}], "-", "gout"}], 
                   ",", "gin"}], "}"}], ",", RowBox[{"{", RowBox[{"0", ",", 
                   "0"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{"1", ",", "0"}], "}"}]}], "}"}], 
       "Out[3]="}}|>, <|"Code" -> "Solve[First[m . {n, 1}] == 0, n]", 
    "Reset" -> False, "InLabel" -> "In[4]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{"{", RowBox[{"n", "\[Rule]", FractionBox["gin", 
              RowBox[{"gin", "+", "gout"}]]}], "}"}], "}"}], "Out[4]="}}|>, 
   <|"Code" -> "snegspinlessfermionoperators[f];\nsnegrealconstants[t, \
g];\n{ops, m, coef} = lindbladclosure[number[f[1]], -t hop[f[1], f[2]], {{g, \
f[CR, 1]}, {g, f[AN, 2]}}];\nops", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"f", 
                 RowBox[{"1"}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{"1"}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}], ",", "1", ",", RowBox[
            {TagBox[StyleBox[TemplateBox[{"f", RowBox[{"1"}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{"2"}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}], ",", RowBox[{TagBox[StyleBox[TemplateBox[
                {"f", RowBox[{"2"}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{"1"}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}], ",", RowBox[{TagBox[StyleBox[TemplateBox[
                {"f", RowBox[{"2"}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"f", RowBox[{"2"}], "\"\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}], "}"}], "Out[4]="}}|>, 
   <|"Code" -> "mn = m /. {t -> 1, g -> 1};\nvars = ReplacePart[Array[x, \
Length[ops]], FirstPosition[ops, 1, Null, {1}] -> 1];\n{vars /. \
First[Solve[Thread[mn . vars == 0], DeleteCases[vars, 1]]], Eigenvalues[mn]}"\
, "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{FractionBox["3", "5"], ",", "1", 
               ",", FractionBox["\[ImaginaryI]", "5"], ",", RowBox[
                {"-", FractionBox["\[ImaginaryI]", "5"]}], ",", FractionBox[
                "2", "5"]}], "}"}], ",", RowBox[
            {"{", RowBox[{RowBox[{RowBox[{"-", "1"}], "+", RowBox[{"2", " ", 
                   "\[ImaginaryI]"}]}], ",", RowBox[{RowBox[{"-", "1"}], "-", 
                 RowBox[{"2", " ", "\[ImaginaryI]"}]}], ",", RowBox[
                {"-", "1"}], ",", RowBox[{"-", "1"}], ",", "0"}], "}"}]}], 
         "}"}], "Out[7]="}}|>, <|"Code" -> "snegbosonoperators[a];\nsnegrealc\
onstants[w, g, nb];\njumps = {{g (nb + 1), a[AN]}, {g nb, a[CR]}};\n{ops, m, \
coef} = lindbladclosure[number[a[]], w number[a[]], \
jumps];\nExpand[(lindbladadjoint[#, w number[a[]], jumps] & /@ ops) - m . \
ops]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
       "Out[5]="}}|>, <|"Code" -> "snegbosonoperators[a];\nsnegrealconstants[\
u, g];\nlindbladclosure[a[AN], u nc[a[CR], a[CR], a[AN], a[AN]], {{g, \
a[AN]}}, \"MaxOperators\" -> 5]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Message", "lindbladclosure::open: The equations of motion \
do not close within 5 operators."}, {"Output", "$Failed", "Out[3]="}}|>}|>
