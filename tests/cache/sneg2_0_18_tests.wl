<|"Source" -> "sneg2_0_18_tests.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegfermionoperators[c];\nsnegfreeindexes[i, \
j];\nsnegrealfunctions[f, g];\nsnegrealconstants[n];", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "sum[nc[c[CR, i, UP], c[AN, j, UP]], {i, j}]", 
    "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {"i", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                      RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                       RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {"j", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                      RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                       RGBColor[1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j"}], "}"}]}], "]"}], 
       "Out[5]="}}|>, <|"Code" -> "sum[0, {i}] == 0", "Reset" -> False, 
    "InLabel" -> "In[6]:=", "Cells" -> {{"Output", "True", "Out[6]="}}|>, 
   <|"Code" -> "sum[1, {_}] = n;", "Reset" -> False, "InLabel" -> "In[7]:=", 
    "Cells" -> {}|>, <|"Code" -> "sum[KroneckerDelta[i, j] nc[c[CR, i, UP], \
c[AN, j, UP]], {i, j}]\nsumSimplifyKD[%]", "Reset" -> False, 
    "InLabel" -> "In[8]:=", "Cells" -> 
     {{"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{TemplateBox[{RowBox[{"i", ",", "j"}]}, 
              "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"i", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j"}], "}"}]}], "]"}], "Out[8]="}, 
      {"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}], ",", RowBox[{"{", "j", "}"}]}], "]"}], 
       "Out[9]="}}|>, <|"Code" -> "sum[KroneckerDelta[i, j] nc[c[CR, i, UP], \
c[AN, j, UP]] + \n  nc[c[CR, j, DO], c[AN, j, DO]], {i, \
j}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, "InLabel" -> "In[10]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{RowBox[{TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"i", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", 
                     TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}]}], ",", RowBox[{"{", RowBox[{"i", ",", "j"}], 
             "}"}]}], "]"}], "Out[10]="}, {"Output", 
       RowBox[{RowBox[{"n", " ", RowBox[{"sum", "[", 
             RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"j", TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
               RowBox[{"{", "j", "}"}]}], "]"}]}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
             RowBox[{"{", "j", "}"}]}], "]"}]}], "Out[11]="}, 
      {"Output", "0", "Out[12]="}}|>, <|"Code" -> "sum[KroneckerDelta[j, i] \
nc[c[CR, i, UP], c[AN, j, UP]] + \n  nc[c[CR, j, DO], c[AN, j, DO]], {i, \
j}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, "InLabel" -> "In[13]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{RowBox[{TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"i", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", 
                     TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}]}], ",", RowBox[{"{", RowBox[{"i", ",", "j"}], 
             "}"}]}], "]"}], "Out[13]="}, {"Output", 
       RowBox[{RowBox[{"n", " ", RowBox[{"sum", "[", 
             RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"j", TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
               RowBox[{"{", "j", "}"}]}], "]"}]}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
             RowBox[{"{", "j", "}"}]}], "]"}]}], "Out[14]="}, 
      {"Output", "0", "Out[15]="}}|>, <|"Code" -> "sum[KroneckerDelta[j, i] \
nc[c[CR, i, UP], c[AN, j, UP]] + \n  KroneckerDelta[i, j] nc[c[CR, j, DO], \
c[AN, j, DO]], {i, j}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, 
    "InLabel" -> "In[16]:=", "Cells" -> 
     {{"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{RowBox[{TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"i", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
             RowBox[{TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j"}], "}"}]}], "]"}], "Out[16]="}, 
      {"Output", RowBox[{RowBox[{"sum", "[", RowBox[
            {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", 
                     TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}], ",", RowBox[{"{", "j", "}"}]}], "]"}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
             RowBox[{"{", "j", "}"}]}], "]"}]}], "Out[17]="}, 
      {"Output", "0", "Out[18]="}}|>, 
   <|"Code" -> "sum[f[i, j] KroneckerDelta[j, i] nc[c[CR, i, UP], c[AN, j, \
UP]] + \n  f[i, j] KroneckerDelta[i, j] nc[c[CR, j, DO], c[AN, j, DO]], {i, \
\n  j}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, 
    "InLabel" -> "In[19]:=", "Cells" -> 
     {{"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{RowBox[{RowBox[{"f", "[", RowBox[{"i", ",", "j"}], "]"}], 
               " ", TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"i", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
             RowBox[{RowBox[{"f", "[", RowBox[{"i", ",", "j"}], "]"}], " ", 
               TemplateBox[{RowBox[{"i", ",", "j"}]}, "KroneckerDeltaSeq"], 
               " ", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"j", TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j"}], "}"}]}], "]"}], "Out[19]="}, 
      {"Output", RowBox[{RowBox[{"sum", "[", RowBox[
            {RowBox[{RowBox[{"f", "[", RowBox[{"j", ",", "j"}], "]"}], " ", 
               RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", 
                       TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], ",", 
             RowBox[{"{", "j", "}"}]}], "]"}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{"f", "[", RowBox[
                  {"j", ",", "j"}], "]"}], " ", RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], ",", 
             RowBox[{"{", "j", "}"}]}], "]"}]}], "Out[20]="}, 
      {"Output", "0", "Out[21]="}}|>, 
   <|"Code" -> "sum[scalar[f[i, j] KroneckerDelta[j, i]] nc[c[CR, i, UP], \n  \
 c[AN, j, UP]], {i, j}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, 
    "InLabel" -> "In[22]:=", "Cells" -> 
     {{"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                    {"i", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                        RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}], " ", RowBox[{"scalar", "[", RowBox[
                {RowBox[{"f", "[", RowBox[{"i", ",", "j"}], "]"}], " ", 
                 TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                  "KroneckerDeltaSeq"]}], "]"}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j"}], "}"}]}], "]"}], "Out[22]="}, 
      {"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                    {"j", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                        RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"j", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}], " ", RowBox[{"scalar", "[", RowBox[
                {"f", "[", RowBox[{"j", ",", "j"}], "]"}], "]"}]}], ",", 
           RowBox[{"{", "j", "}"}]}], "]"}], "Out[23]="}, 
      {"Output", "0", "Out[24]="}}|>, 
   <|"Code" -> "sum[scalar[f[i, j] KroneckerDelta[j, i]] nc[c[CR, i, UP], \n  \
  c[AN, j, UP]] + \n  scalar[f[i, j] KroneckerDelta[i, j]] nc[c[CR, j, DO], \
\n    c[AN, j, DO]], {i, j}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, 
    "InLabel" -> "In[25]:=", "Cells" -> 
     {{"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"i", TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{RowBox[{"f", "[", RowBox[
                      {"i", ",", "j"}], "]"}], " ", TemplateBox[
                    {RowBox[{"i", ",", "j"}]}, "KroneckerDeltaSeq"]}], 
                 "]"}]}], "+", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{"j", TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{RowBox[{"f", "[", RowBox[
                      {"i", ",", "j"}], "]"}], " ", TemplateBox[
                    {RowBox[{"i", ",", "j"}]}, "KroneckerDeltaSeq"]}], 
                 "]"}]}]}], ",", RowBox[{"{", RowBox[{"i", ",", "j"}], 
             "}"}]}], "]"}], "Out[25]="}, {"Output", 
       RowBox[{RowBox[{"sum", "[", RowBox[
            {RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"j", TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"j", ",", 
                     "j"}], "]"}], "]"}]}], ",", RowBox[{"{", "j", "}"}]}], 
           "]"}], "+", RowBox[{"sum", "[", RowBox[
            {RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"j", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"j", ",", 
                     "j"}], "]"}], "]"}]}], ",", RowBox[{"{", "j", "}"}]}], 
           "]"}]}], "Out[26]="}, {"Output", "0", "Out[27]="}}|>, 
   <|"Code" -> "sum[scalar[f[i, j, k] KroneckerDelta[j, i]] nc[c[CR, i, UP], \
\n    c[AN, j, UP]] + \n  scalar[f[i, j, k] KroneckerDelta[i, k]] nc[c[CR, j, \
DO], \n    c[AN, j, DO]], {i, j, k}]\nsumSimplifyKD[%]\nvev[%]", 
    "Reset" -> False, "InLabel" -> "In[28]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{"i", TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{RowBox[{"f", "[", RowBox[
                      {"i", ",", "j", ",", "k"}], "]"}], " ", TemplateBox[
                    {RowBox[{"i", ",", "j"}]}, "KroneckerDeltaSeq"]}], 
                 "]"}]}], "+", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{"j", TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{RowBox[{"f", "[", RowBox[
                      {"i", ",", "j", ",", "k"}], "]"}], " ", TemplateBox[
                    {RowBox[{"i", ",", "k"}]}, "KroneckerDeltaSeq"]}], 
                 "]"}]}]}], ",", RowBox[{"{", RowBox[{"i", ",", "j", ",", 
               "k"}], "}"}]}], "]"}], "Out[28]="}, 
      {"Output", RowBox[{RowBox[{"sum", "[", RowBox[
            {RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"j", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"j", ",", 
                     "j", ",", "k"}], "]"}], "]"}]}], ",", 
             RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], "]"}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"k", ",", 
                     "j", ",", "k"}], "]"}], "]"}]}], ",", 
             RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], "]"}]}], 
       "Out[29]="}, {"Output", "0", "Out[30]="}}|>, 
   <|"Code" -> "sum[scalar[f[i, j, k] KroneckerDelta[j, i]] nc[c[CR, i, UP], \
\n    c[AN, j, UP]] + c[CR, k, UP], {i, j, k}]\nsumSimplifyKD[%]\nvev[%]", 
    "Reset" -> False, "InLabel" -> "In[31]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {"k", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                      RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                       RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], "+", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{"i", TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{RowBox[{"f", "[", RowBox[
                      {"i", ",", "j", ",", "k"}], "]"}], " ", TemplateBox[
                    {RowBox[{"i", ",", "j"}]}, "KroneckerDeltaSeq"]}], 
                 "]"}]}]}], ",", RowBox[{"{", RowBox[{"i", ",", "j", ",", 
               "k"}], "}"}]}], "]"}], "Out[31]="}, 
      {"Output", RowBox[{RowBox[{SuperscriptBox["n", "2"], " ", 
           RowBox[{"sum", "[", RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"k", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", RowBox[
                {"{", "k", "}"}]}], "]"}]}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"j", ",", 
                     "j", ",", "k"}], "]"}], "]"}]}], ",", 
             RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], "]"}]}], 
       "Out[32]="}, {"Output", "0", "Out[33]="}}|>, 
   <|"Code" -> "sum[scalar[\n   f[i, j, k] KroneckerDelta[j, i] + \n    f[i, \
j, k] KroneckerDelta[i, k]] nc[c[CR, i, UP], \n   c[AN, j, UP]], {i, j, \
k}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, "InLabel" -> "In[34]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                   RowBox[{"i", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
             RowBox[{"scalar", "[", RowBox[{RowBox[{RowBox[{"f", "[", 
                     RowBox[{"i", ",", "j", ",", "k"}], "]"}], " ", 
                   TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                    "KroneckerDeltaSeq"]}], "+", RowBox[{RowBox[{"f", "[", 
                     RowBox[{"i", ",", "j", ",", "k"}], "]"}], " ", 
                   TemplateBox[{RowBox[{"i", ",", "k"}]}, 
                    "KroneckerDeltaSeq"]}]}], "]"}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j", ",", "k"}], "}"}]}], "]"}], 
       "Out[34]="}, {"Output", RowBox[
        {RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"j", ",", 
                     "j", ",", "k"}], "]"}], "]"}]}], ",", 
             RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], "]"}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"k", ",", 
                     "j", ",", "k"}], "]"}], "]"}]}], ",", 
             RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], "]"}]}], 
       "Out[35]="}, {"Output", "0", "Out[36]="}}|>, 
   <|"Code" -> "sum[scalar[f[i, j, k]/g[i, j, k] KroneckerDelta[j, i]] nc[\n  \
 c[CR, i, UP], c[AN, j, UP]], {i, j, k}]\nsumSimplifyKD[%]\nvev[%]", 
    "Reset" -> False, "InLabel" -> "In[37]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                   RowBox[{"i", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
             RowBox[{"scalar", "[", FractionBox[RowBox[{RowBox[{"f", "[", 
                    RowBox[{"i", ",", "j", ",", "k"}], "]"}], " ", 
                  TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                   "KroneckerDeltaSeq"]}], RowBox[{"g", "[", RowBox[
                   {"i", ",", "j", ",", "k"}], "]"}]], "]"}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j", ",", "k"}], "}"}]}], "]"}], 
       "Out[37]="}, {"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                   RowBox[{"j", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
             RowBox[{"scalar", "[", FractionBox[RowBox[{"f", "[", 
                  RowBox[{"j", ",", "j", ",", "k"}], "]"}], RowBox[
                 {"g", "[", RowBox[{"j", ",", "j", ",", "k"}], "]"}]], 
               "]"}]}], ",", RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], 
         "]"}], "Out[38]="}, {"Output", "0", "Out[39]="}}|>, 
   <|"Code" -> "sum[scalar[(f[i, j, k] KroneckerDelta[j, i] + \n      f[i, j, \
k] KroneckerDelta[i, k])/g[i, j, k]] nc[c[CR, i, UP], \n   c[AN, j, UP]], {i, \
j, k}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, "InLabel" -> "In[40]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                   RowBox[{"i", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
             RowBox[{"scalar", "[", FractionBox[RowBox[{RowBox[
                   {RowBox[{"f", "[", RowBox[{"i", ",", "j", ",", "k"}], 
                      "]"}], " ", TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                     "KroneckerDeltaSeq"]}], "+", RowBox[{RowBox[{"f", "[", 
                      RowBox[{"i", ",", "j", ",", "k"}], "]"}], " ", 
                    TemplateBox[{RowBox[{"i", ",", "k"}]}, 
                     "KroneckerDeltaSeq"]}]}], RowBox[{"g", "[", 
                  RowBox[{"i", ",", "j", ",", "k"}], "]"}]], "]"}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j", ",", "k"}], "}"}]}], "]"}], 
       "Out[40]="}, {"Output", RowBox[
        {RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", FractionBox[RowBox[{"f", "[", 
                    RowBox[{"j", ",", "j", ",", "k"}], "]"}], RowBox[
                   {"g", "[", RowBox[{"j", ",", "j", ",", "k"}], "]"}]], 
                 "]"}]}], ",", RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], 
           "]"}], "+", RowBox[{"sum", "[", RowBox[
            {RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"k", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", FractionBox[RowBox[{"f", "[", 
                    RowBox[{"k", ",", "j", ",", "k"}], "]"}], RowBox[
                   {"g", "[", RowBox[{"k", ",", "j", ",", "k"}], "]"}]], 
                 "]"}]}], ",", RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], 
           "]"}]}], "Out[41]="}, {"Output", "0", "Out[42]="}}|>, 
   <|"Code" -> "sum[scalar[\n    f[i, j, k] KroneckerDelta[j, i] + \n     \
f[i, j, k] KroneckerDelta[i, k]] nc[c[CR, i, UP], c[AN, j, UP]] +\n   c[CR, \
k, UP], {i, j, k}]\nsumSimplifyKD[%]\nvev[%]", "Reset" -> False, 
    "InLabel" -> "In[43]:=", "Cells" -> 
     {{"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
             RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                      {"i", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{RowBox[{RowBox[{"f", "[", 
                       RowBox[{"i", ",", "j", ",", "k"}], "]"}], " ", 
                     TemplateBox[{RowBox[{"i", ",", "j"}]}, 
                      "KroneckerDeltaSeq"]}], "+", RowBox[{RowBox[{"f", "[", 
                       RowBox[{"i", ",", "j", ",", "k"}], "]"}], " ", 
                     TemplateBox[{RowBox[{"i", ",", "k"}]}, 
                      "KroneckerDeltaSeq"]}]}], "]"}]}]}], ",", 
           RowBox[{"{", RowBox[{"i", ",", "j", ",", "k"}], "}"}]}], "]"}], 
       "Out[43]="}, {"Output", RowBox[{RowBox[{SuperscriptBox["n", "2"], " ", 
           RowBox[{"sum", "[", RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"k", TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", RowBox[
                {"{", "k", "}"}]}], "]"}]}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"j", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"j", ",", 
                     "j", ",", "k"}], "]"}], "]"}]}], ",", 
             RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], "]"}], "+", 
         RowBox[{"sum", "[", RowBox[{RowBox[{RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"j", TagBox[
                        StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
               RowBox[{"scalar", "[", RowBox[{"f", "[", RowBox[{"k", ",", 
                     "j", ",", "k"}], "]"}], "]"}]}], ",", 
             RowBox[{"{", RowBox[{"j", ",", "k"}], "}"}]}], "]"}]}], 
       "Out[44]="}, {"Output", "0", "Out[45]="}}|>}|>
