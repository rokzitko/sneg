<|"Source" -> "exponentials.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegrealconstants[\\[Alpha], \
\\[Beta]];\nsnegbosonoperators[b];\nxp = \\[Alpha] b[CR]\nxm = \\[Beta] \
b[AN]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"\[Alpha]", " ", 
         TagBox[StyleBox[TemplateBox[{"b", "\"\[Dagger]\""}, "Superscript", 
            SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[3]="}, 
      {"Output", RowBox[{"\[Beta]", " ", TagBox[StyleBox[
           TemplateBox[{"b", "\"\""}, "Superscript", SyntaxForm -> 
             SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[4]="}}|>, 
   <|"Code" -> "x = nc[Exp[xm], Exp[xp]]\nx = Simplify[x]", "Reset" -> False, 
    "InLabel" -> "In[5]:=", "Cells" -> 
     {{"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"\[Alpha]", " ", TagBox[StyleBox[TemplateBox[{"b", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
          RowBox[{"\[Beta]", " ", TagBox[StyleBox[TemplateBox[{"b", "\"\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm]}], "+", RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "\[Alpha]"}], " ", 
                  "\[Beta]", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                       {"b", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                        SuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                    StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                    TagBox[StyleBox[TemplateBox[{"b", "\"\""}, "Superscript", 
                       SyntaxForm -> SuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm]}]}], "+", RowBox[{"\[Alpha]", 
                  " ", "\[Beta]", " ", RowBox[{"(", RowBox[{"1", "+", 
                      RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                        StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"b", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
       "Out[5]="}, {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{FractionBox[RowBox[{"\[Alpha]", " ", "\[Beta]"}], "2"], "+", 
          RowBox[{"\[Alpha]", " ", TagBox[StyleBox[TemplateBox[{"b", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
          RowBox[{"\[Beta]", " ", TagBox[StyleBox[TemplateBox[{"b", "\"\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm]}]}]], "Out[6]="}}|>, 
   <|"Code" -> "y = komutator[b[AN], x] // Expand\ny == \\[Alpha] x", 
    "Reset" -> False, "InLabel" -> "In[7]:=", 
    "Cells" -> {{"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{FractionBox[RowBox[{"\[Alpha]", " ", "\[Beta]"}], "2"], 
            "+", RowBox[{"\[Alpha]", " ", TagBox[StyleBox[TemplateBox[
                 {"b", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                  SuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
            RowBox[{"\[Beta]", " ", TagBox[StyleBox[TemplateBox[
                 {"b", "\"\""}, "Superscript", SyntaxForm -> SuperscriptBox], 
                ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
               DisplayForm]}]}]], " ", "\[Alpha]"}], "Out[7]="}, 
      {"Output", "True", "Out[8]="}}|>, 
   <|"Code" -> "nc[conj[x], y] // Simplify", "Reset" -> False, 
    "InLabel" -> "In[9]:=", "Cells" -> 
     {{"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{FractionBox[SuperscriptBox["\[Alpha]", "2"], "2"], "-", 
            FractionBox[SuperscriptBox["\[Beta]", "2"], "2"], "+", 
            RowBox[{"\[Beta]", " ", RowBox[{"(", RowBox[{TagBox[StyleBox[
                    TemplateBox[{"b", "\"\[Dagger]\""}, "Superscript", 
                     SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                     1, ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                  TagBox[StyleBox[TemplateBox[{"b", "\"\""}, "Superscript", 
                     SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                     1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                ")"}]}], "+", RowBox[{"\[Alpha]", " ", RowBox[{"(", 
                RowBox[{"\[Beta]", "+", TagBox[StyleBox[TemplateBox[
                     {"b", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                      SuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                  TagBox[StyleBox[TemplateBox[{"b", "\"\""}, "Superscript", 
                     SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                     1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                ")"}]}]}]], " ", "\[Alpha]"}], "Out[9]="}}|>, 
   <|"Code" -> "z = komutator[b[CR], x] // Expand\nz == -\\[Beta] x", 
    "Reset" -> False, "InLabel" -> "In[10]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{"-", SuperscriptBox["\[ExponentialE]", 
            RowBox[{FractionBox[RowBox[{"\[Alpha]", " ", "\[Beta]"}], "2"], 
              "+", RowBox[{"\[Alpha]", " ", TagBox[StyleBox[TemplateBox[
                   {"b", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                    SuperscriptBox], ScriptSizeMultipliers -> 1, 
                  ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
              RowBox[{"\[Beta]", " ", TagBox[StyleBox[TemplateBox[
                   {"b", "\"\""}, "Superscript", SyntaxForm -> 
                    SuperscriptBox], ScriptSizeMultipliers -> 1, 
                  ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]]}], " ", 
         "\[Beta]"}], "Out[10]="}, {"Output", "True", "Out[11]="}}|>, 
   <|"Code" -> "nc[Exp[b[CR]], b[CR], Exp[-b[CR]]]\nnc[b[CR], \
Exp[-b[CR]]]\nnc[Exp[b[CR]], b[CR]]", "Reset" -> False, 
    "InLabel" -> "In[12]:=", "Cells" -> 
     {{"Output", TagBox[StyleBox[TemplateBox[{"b", "\"\[Dagger]\""}, 
          "Superscript", SyntaxForm -> SuperscriptBox], 
         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
        DisplayForm], "Out[12]="}, {"Output", 
       RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{"-", TagBox[StyleBox[TemplateBox[{"b", "\"\[Dagger]\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm]}]], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
            {"b", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
             SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[13]="}, 
      {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          TagBox[StyleBox[TemplateBox[{"b", "\"\[Dagger]\""}, "Superscript", 
             SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
            ScriptBaselineShifts -> {1, 1}], DisplayForm]], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"b", "\"\[Dagger]\""}, "Superscript", 
            SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[14]="}}|>, 
   <|"Code" -> "nc[Exp[b[CR]], b[AN], Exp[-b[CR]]]\nnc[b[AN], \
Exp[-b[CR]]]\nnc[Exp[b[CR]], b[AN]]", "Reset" -> False, 
    "InLabel" -> "In[15]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"-", "1"}], "+", 
         TagBox[StyleBox[TemplateBox[{"b", "\"\""}, "Superscript", 
            SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[15]="}, 
      {"Output", RowBox[{RowBox[{"-", SuperscriptBox["\[ExponentialE]", 
            RowBox[{"-", TagBox[StyleBox[TemplateBox[{"b", "\"\[Dagger]\""}, 
                 "Superscript", SyntaxForm -> SuperscriptBox], 
                ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
               DisplayForm]}]]}], "+", RowBox[
          {SuperscriptBox["\[ExponentialE]", RowBox[{"-", TagBox[StyleBox[
                TemplateBox[{"b", "\"\[Dagger]\""}, "Superscript", 
                 SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}]], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"b", "\"\""}, "Superscript", 
              SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "Out[16]="}, 
      {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          TagBox[StyleBox[TemplateBox[{"b", "\"\[Dagger]\""}, "Superscript", 
             SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
            ScriptBaselineShifts -> {1, 1}], DisplayForm]], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"b", "\"\""}, "Superscript", 
            SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[17]="}}|>}|>
