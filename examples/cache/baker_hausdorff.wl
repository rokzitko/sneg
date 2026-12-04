<|"Source" -> "baker_hausdorff.md", "SnegVersion" -> "2.2.1", 
 "Results" -> 
  {<|"Code" -> "snegfermionoperators[c]\nsnegrealconstants[l, m, n]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "x1 = l number[c[], UP]\nx2 = m number[c[], DO]\nkomutator[x1, \
x2]\nnc[Exp[x1], Exp[x2]]", "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", RowBox[{"l", " ", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[3]="}, {"Output", 
       RowBox[{"m", " ", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                  StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[4]="}, {"Output", "0", "Out[5]="}, 
      {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"m", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                 {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ]}], 
                  "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                      "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                     StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                  "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
          RowBox[{"l", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                 {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                       RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                 "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
               DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                 {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                       RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
                 SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                 1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}]], 
       "Out[6]="}}|>, <|"Code" -> "x1 = l number[c[]]\nx2 = m \
pow[number[c[]], 2]\nkomutator[x1, x2]\nnc[Exp[x1], Exp[x2]]\nSimplify[%]", 
    "Reset" -> False, "InLabel" -> "In[7]:=", 
    "Cells" -> {{"Output", RowBox[{"l", " ", 
         RowBox[{"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                       "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                      StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                    {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[
                         1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                  SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                  1, ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], ")"}]}], 
       "Out[7]="}, {"Output", RowBox[{"m", " ", 
         RowBox[{"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                       "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                      StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                    {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[
                         1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                  SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                  1, ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
             RowBox[{"2", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
           ")"}]}], "Out[8]="}, {"Output", "0", "Out[9]="}, 
      {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"l", " ", RowBox[{"(", RowBox[{RowBox[
                 {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                   FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                       {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                   FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
              ")"}]}], "+", RowBox[{"m", " ", RowBox[
             {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                      RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                       {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                   FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
                RowBox[{"2", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                       {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                        "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                        SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                    StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                    TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                       SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                      TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                        SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                    StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                    TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                        SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
              ")"}]}]}]], "Out[10]="}, {"Output", SuperscriptBox[
        "\[ExponentialE]", RowBox[
         {RowBox[{RowBox[{"(", RowBox[{"l", "+", "m"}], ")"}], " ", 
            RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                   {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                       RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                        RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                 "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
               DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                 {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                 "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
               DisplayForm]}]}], "+", RowBox[
           {RowBox[{"(", RowBox[{"l", "+", "m"}], ")"}], " ", 
            RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                   {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[
                        1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                 SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                 1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                      "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                     StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                  "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
          RowBox[{"2", " ", "m", " ", RowBox[{TagBox[StyleBox[TemplateBox[
                 {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ]}], 
                  "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                      "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                     StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                  "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                      "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                     StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                  "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                      "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                     StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                  "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}]], 
       "Out[11]="}}|>, <|"Code" -> "x1 = l number[c[], UP]\nx2 = number[c[], \
DO]\nkomutator[x1, x2]\nnc[Exp[x1], x2, Exp[-x1]]", "Reset" -> False, 
    "InLabel" -> "In[12]:=", "Cells" -> 
     {{"Output", RowBox[{"l", " ", RowBox[
          {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[12]="}, {"Output", 
       RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[
                StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[13]="}, {"Output", "0", "Out[14]="}, 
      {"Output", RowBox[{TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                  RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                    0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[15]="}}|>, 
   <|"Code" -> "x1 = l number[c[], UP]\nx2 = number[c[], DO]\nkomutator[x1, \
x2]\nnc[Exp[-x1], x2, Exp[x1]]", "Reset" -> False, "InLabel" -> "In[16]:=", 
    "Cells" -> {{"Output", RowBox[{"l", " ", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[16]="}, {"Output", 
       RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[
                StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[17]="}, {"Output", "0", "Out[18]="}, 
      {"Output", RowBox[{TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                  RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                    0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[19]="}}|>, 
   <|"Code" -> "x1 = m number[c[], UP]\nx2 = c[CR, UP]\nk = komutator[x1, \
x2]\nnc[Exp[x1], x2, Exp[-x1]]", "Reset" -> False, "InLabel" -> "In[20]:=", 
    "Cells" -> {{"Output", RowBox[{"m", " ", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[20]="}, {"Output", 
       TagBox[StyleBox[TemplateBox[{"c", RowBox[
            {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
           "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
           SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
         ScriptBaselineShifts -> {1, 1}], DisplayForm], "Out[21]="}, 
      {"Output", RowBox[{"m", " ", TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[22]="}, 
      {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", "m"], " ", 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[23]="}}|>, 
   <|"Code" -> "x1 = m number[c[], UP]\nx2 = c[AN, UP]\nk = komutator[x1, \
x2]\nnc[Exp[x1], x2, Exp[-x1]]", "Reset" -> False, "InLabel" -> "In[24]:=", 
    "Cells" -> {{"Output", RowBox[{"m", " ", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[24]="}, {"Output", 
       TagBox[StyleBox[TemplateBox[{"c", RowBox[
            {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
           "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
        DisplayForm], "Out[25]="}, {"Output", 
       RowBox[{RowBox[{"-", "m"}], " ", TagBox[StyleBox[
           TemplateBox[{"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                 FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[26]="}, 
      {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{"-", "m"}]], " ", TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ]}], "\"\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[27]="}}|>, 
   <|"Code" -> "x1 = m number[c[], UP]\nx2 = c[CR, UP]\nk = komutator[x1, \
x2]\nnc[Exp[-x1], x2, Exp[x1]]", "Reset" -> False, "InLabel" -> "In[28]:=", 
    "Cells" -> {{"Output", RowBox[{"m", " ", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[28]="}, {"Output", 
       TagBox[StyleBox[TemplateBox[{"c", RowBox[
            {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
           "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
           SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
         ScriptBaselineShifts -> {1, 1}], DisplayForm], "Out[29]="}, 
      {"Output", RowBox[{"m", " ", TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[30]="}, 
      {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{"-", "m"}]], " ", TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[31]="}}|>, 
   <|"Code" -> "x1 = m number[c[], UP]\nx2 = c[AN, UP]\nk = komutator[x1, \
x2]\nnc[Exp[-x1], x2, Exp[x1]]", "Reset" -> False, "InLabel" -> "In[32]:=", 
    "Cells" -> {{"Output", RowBox[{"m", " ", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[32]="}, {"Output", 
       TagBox[StyleBox[TemplateBox[{"c", RowBox[
            {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
           "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
        DisplayForm], "Out[33]="}, {"Output", 
       RowBox[{RowBox[{"-", "m"}], " ", TagBox[StyleBox[
           TemplateBox[{"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                 FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[34]="}, 
      {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", "m"], " ", 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[35]="}}|>, 
   <|"Code" -> "nc[a___, \\[Sigma][x_], \\[Sigma][y_], b___] /; (x != y) := \
\n  nc[a, I Sum[Signature[{x, y, z}] \\[Sigma][z], {z, 3}], b];\nnc[a___, \
\\[Sigma][x_], \\[Sigma][x_], b___] := nc[a, b];", "Reset" -> False, 
    "InLabel" -> "In[36]:=", "Cells" -> {}|>, 
   <|"Code" -> "komutator[\\[Sigma][1], \\[Sigma][2]] == 2 I \
\\[Sigma][3]\nkomutator[\\[Sigma][2], \\[Sigma][3]] == 2 I \
\\[Sigma][1]\nkomutator[\\[Sigma][3], \\[Sigma][1]] == 2 I \\[Sigma][2]", 
    "Reset" -> False, "InLabel" -> "In[38]:=", 
    "Cells" -> {{"Output", "True", "Out[38]="}, {"Output", "True", 
       "Out[39]="}, {"Output", "True", "Out[40]="}}|>, 
   <|"Code" -> "antikomutator[\\[Sigma][1], \\[Sigma][3]]\nnc[Exp[I m \
\\[Sigma][3]/2], \\[Sigma][1], Exp[-I m \\[Sigma][3]/2]]\nnc[Exp[-I m \
\\[Sigma][3]/2], \\[Sigma][1], Exp[+I m \\[Sigma][3]/2]]\nnc[Exp[m \
\\[Sigma][3]/2], \\[Sigma][1], Exp[-m \\[Sigma][3]/2]]", "Reset" -> False, 
    "InLabel" -> "In[41]:=", "Cells" -> {{"Output", "0", "Out[41]="}, 
      {"Output", RowBox[{RowBox[{RowBox[{"Cosh", "[", 
             SqrtBox[RowBox[{"-", SuperscriptBox["m", "2"]}]], "]"}], " ", 
           RowBox[{"\[Sigma]", "[", "1", "]"}]}], "+", 
         FractionBox[RowBox[{SqrtBox[RowBox[{"-", SuperscriptBox["m", 
                "2"]}]], " ", RowBox[{"Sinh", "[", SqrtBox[RowBox[
                {"-", SuperscriptBox["m", "2"]}]], "]"}], " ", 
            RowBox[{"\[Sigma]", "[", "2", "]"}]}], "m"]}], "Out[42]="}, 
      {"Output", RowBox[{RowBox[{RowBox[{"Cosh", "[", 
             SqrtBox[RowBox[{"-", SuperscriptBox["m", "2"]}]], "]"}], " ", 
           RowBox[{"\[Sigma]", "[", "1", "]"}]}], "+", 
         FractionBox[RowBox[{"m", " ", RowBox[{"Sinh", "[", SqrtBox[RowBox[
                {"-", SuperscriptBox["m", "2"]}]], "]"}], " ", 
            RowBox[{"\[Sigma]", "[", "2", "]"}]}], 
          SqrtBox[RowBox[{"-", SuperscriptBox["m", "2"]}]]]}], "Out[43]="}, 
      {"Output", RowBox[{RowBox[{RowBox[{"Cosh", "[", 
             SqrtBox[SuperscriptBox["m", "2"]], "]"}], " ", 
           RowBox[{"\[Sigma]", "[", "1", "]"}]}], "+", 
         FractionBox[RowBox[{"\[ImaginaryI]", " ", "m", " ", 
            RowBox[{"Sinh", "[", SqrtBox[SuperscriptBox["m", "2"]], "]"}], 
            " ", RowBox[{"\[Sigma]", "[", "2", "]"}]}], 
          SqrtBox[SuperscriptBox["m", "2"]]]}], "Out[44]="}}|>, 
   <|"Code" -> "Exp[m \\[Sigma][3]]\nsnegSeries[%]", "Reset" -> False, 
    "InLabel" -> "In[45]:=", "Cells" -> 
     {{"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{"m", " ", RowBox[{"\[Sigma]", "[", "3", "]"}]}]], 
       "Out[45]="}, {"Output", RowBox[{"1", "+", FractionBox[
          SuperscriptBox["m", "2"], "2"], "+", FractionBox[
          SuperscriptBox["m", "4"], "24"], "+", 
         RowBox[{"m", " ", RowBox[{"\[Sigma]", "[", "3", "]"}]}], "+", 
         RowBox[{FractionBox["1", "6"], " ", SuperscriptBox["m", "3"], " ", 
           RowBox[{"\[Sigma]", "[", "3", "]"}]}], "+", 
         RowBox[{FractionBox["1", "120"], " ", SuperscriptBox["m", "5"], " ", 
           RowBox[{"\[Sigma]", "[", "3", "]"}]}]}], "Out[46]="}}|>, 
   <|"Code" -> "nc[Exp[m \\[Sigma][3]], 1]", "Reset" -> False, 
    "InLabel" -> "In[47]:=", "Cells" -> 
     {{"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{"m", " ", RowBox[{"\[Sigma]", "[", "3", "]"}]}]], 
       "Out[47]="}}|>, <|"Code" -> "{Sx, Sy, Sz} = \
spinxyz[c[]]\nantikomutator[Sx, Sz] // Expand\nnc[Exp[m Sz], Sx, Exp[-m Sz]]"\
, "Reset" -> False, "InLabel" -> "In[48]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{FractionBox["1", "2"], " ", 
             RowBox[{"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                      {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                        {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}], ",", RowBox[{FractionBox["1", "2"], " ", 
             RowBox[{"(", RowBox[{RowBox[{"\[ImaginaryI]", " ", RowBox[
                    {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                      FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                       TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                         SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                       ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                 "-", RowBox[{"\[ImaginaryI]", " ", RowBox[{TagBox[StyleBox[
                       TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                      FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                       TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                         SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                       ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
               ")"}]}], ",", RowBox[{FractionBox["1", "2"], " ", 
             RowBox[{"(", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[
                      {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[
                          StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                          0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 
                          0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                          SyntaxForm -> SubsuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                          SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                     ")"}]}], "+", RowBox[{TagBox[StyleBox[TemplateBox[
                      {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               ")"}]}]}], "}"}], "Out[48]="}, {"Output", "0", "Out[49]="}, 
      {"Output", RowBox[{FractionBox["1", "2"], " ", 
         RowBox[{"(", RowBox[{RowBox[{SuperscriptBox["\[ExponentialE]", 
                RowBox[{"-", "m"}]], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
             RowBox[{SuperscriptBox["\[ExponentialE]", "m"], " ", RowBox[
                {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
           ")"}]}], "Out[50]="}}|>, <|"Code" -> "Sp = Sx + I Sy // \
Expand\nantikomutator[Sp, Sz]\n% // Expand\nx = nc[Exp[Sz], Sp, \
Exp[-Sz]]\nExpand[%]", "Reset" -> False, "InLabel" -> "In[51]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                 "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[51]="}, {"Output", "0", "Out[52]="}, 
      {"Output", "0", "Out[53]="}, {"Output", 
       RowBox[{"\[ExponentialE]", " ", RowBox[
          {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                  StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[54]="}, {"Output", 
       RowBox[{"\[ExponentialE]", " ", RowBox[
          {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                   "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                  StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[55]="}}|>}|>
