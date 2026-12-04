<|"Source" -> "wick.md", "SnegVersion" -> "2.2.1", 
 "Results" -> 
  {<|"Code" -> "snegfermionoperators[a, c, d];\nsnegrealconstants[x]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "snegfreeindexes[k, k1, k2, k3, k4, kp, \\[Sigma], \\[Tau], \
\\[Delta]p]\nsnegfreeindexes[\\[Alpha], \\[Alpha]1, \\[Alpha]2, \\[Alpha]3, \
\\[Alpha]4, \\\n\\[Alpha]p]\nsnegfreeindexes[\\[Beta]]", "Reset" -> False, 
    "InLabel" -> "In[3]:=", "Cells" -> {}|>, 
   <|"Code" -> 
     "ordering[c] = SEA;\nordering[c] === SEA\nordering[d] === EMPTY", 
    "Reset" -> False, "InLabel" -> "In[6]:=", 
    "Cells" -> {{"Output", "True", "Out[7]="}, {"Output", "True", 
       "Out[8]="}}|>, <|"Code" -> "nc[c[AN, k, 1, UP], d[CR, k, 1, UP]]", 
    "Reset" -> False, "InLabel" -> "In[9]:=", 
    "Cells" -> {{"Output", RowBox[
        {"-", RowBox[{"(", RowBox[{TagBox[StyleBox[TemplateBox[
                {"d", RowBox[{"k", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                    StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                       0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
       "Out[9]="}}|>, <|"Code" -> "nc[a[AN, 1], a[CR, 1]]", "Reset" -> False, 
    "InLabel" -> "In[10]:=", "Cells" -> 
     {{"Output", RowBox[{"1", "-", RowBox[
          {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[10]="}}|>, 
   <|"Code" -> "nc[c[AN, k, 1, UP], c[CR, k, 1, DO]]", "Reset" -> False, 
    "InLabel" -> "In[11]:=", "Cells" -> 
     {{"Output", RowBox[{"-", RowBox[{"(", RowBox[
            {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                    StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                       1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                    StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                       0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
       "Out[11]="}}|>, <|"Code" -> "nc[c[AN, k, 1, UP], c[CR, k, 1, DO], \
c[AN, k1, 1, UP], \n c[CR, k1, 1, UP]]", "Reset" -> False, 
    "InLabel" -> "In[12]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[
              {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                      StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                         0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                  SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                  1, ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
         "+", RowBox[{TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                  StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                    RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                      1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
       "Out[12]="}}|>, <|"Code" -> "nc[d[AN, k, 1, sp1], d[CR, k, 1, sp2]]", 
    "Reset" -> False, "InLabel" -> "In[13]:=", 
    "Cells" -> {{"Output", RowBox[{TemplateBox[{RowBox[{"sp1", ",", "sp2"}]}, 
          "KroneckerDeltaSeq"], "-", RowBox[
          {TagBox[StyleBox[TemplateBox[{"d", RowBox[{"k", "1", "sp2"}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"d", RowBox[{"k", "1", "sp1"}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[13]="}}|>, 
   <|"Code" -> "vev[a[CR, UP]~nc~a[AN, UP]]\nvev[a[AN, 1]~nc~a[CR, 1]]", 
    "Reset" -> False, "InLabel" -> "In[14]:=", 
    "Cells" -> {{"Output", "0", "Out[14]="}, {"Output", "1", "Out[15]="}}|>, 
   <|"Code" -> "number[c[k, \\[Alpha]]]\nvev[%]", "Reset" -> False, 
    "InLabel" -> "In[16]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k", "\[Alpha]", TagBox[StyleBox["\"\[DownArrow]\"", 
                   FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                    FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k", "\[Alpha]", TagBox[StyleBox["\"\[DownArrow]\"", 
                   FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                    FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "+", RowBox[
          {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "\[Alpha]", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "\[Alpha]", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "Out[16]="}, 
      {"Output", RowBox[{"2", " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k"}], "]"}]}], "Out[17]="}}|>, 
   <|"Code" -> "vev[c[CR, k, \\[Alpha], \\[Sigma]]~nc~c[AN, k, \\[Alpha], \
\\[Sigma]]]\nvev[c[AN, k, \\[Alpha], \\[Sigma]]~nc~c[CR, k, \\[Alpha], \
\\[Sigma]]]", "Reset" -> False, "InLabel" -> "In[18]:=", 
    "Cells" -> {{"Output", RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], 
         "]"}], "Out[18]="}, {"Output", 
       RowBox[{"1", "-", RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], 
           "]"}]}], "Out[19]="}}|>, <|"Code" -> "vev[c[CR, k1, \\[Alpha], \
\\[Sigma]]~nc~c[AN, k2, \\[Alpha], \\[Sigma]]]", "Reset" -> False, 
    "InLabel" -> "In[20]:=", "Cells" -> 
     {{"Output", RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k1"}], "]"}]}], "Out[20]="}}|>, 
   <|"Code" -> "nc[c[AN, k, 1, UP], c[CR, k, 1, DO], c[AN, k1, 1, UP], \n \
c[CR, k1, 1, UP]]\nvev[%]", "Reset" -> False, "InLabel" -> "In[21]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{"-", RowBox[{"(", RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"k", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
         "+", RowBox[{TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                  StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                    RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                      1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "Out[21]="}, 
      {"Output", "0", "Out[22]="}}|>, <|"Code" -> "nc[c[AN, k, 1, UP], c[CR, \
k, 1, UP], c[AN, k1, 1, UP], \n c[CR, k1, 1, UP]]\nvevwick[%]\nSimplifyKD[%]"\
, "Reset" -> False, "InLabel" -> "In[23]:=", 
    "Cells" -> {{"Output", RowBox[{"1", "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                  StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "+", RowBox[{TemplateBox[
            {RowBox[{"k", ",", "k1"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                  StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                    RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                      1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "Out[23]="}, 
      {"Output", RowBox[{"1", "-", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k"}], "]"}], "+", 
         RowBox[{SuperscriptBox[TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k"}], "]"}]}], "-", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k1"}], "]"}], "+", 
         RowBox[{RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{SuperscriptBox[TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k"}], "]"}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}]}]}], "Out[24]="}, 
      {"Output", RowBox[{RowBox[{"UnitStep", "[", "k", "]"}], " ", 
         RowBox[{"UnitStep", "[", "k1", "]"}]}], "Out[25]="}}|>, 
   <|"Code" -> "nc[c[CR, k1, 1, UP], c[CR, k2, 1, UP], c[AN, k1, 1, UP], \n \
c[AN, k2, 1, UP]]\nvevwick[%]\nSimplifyKD[%]", "Reset" -> False, 
    "InLabel" -> "In[26]:=", "Cells" -> 
     {{"Output", RowBox[{TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                 FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{"k2", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                 FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                 FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", TagBox[
                StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[26]="}, {"Output", 
       RowBox[{RowBox[{RowBox[{"-", RowBox[{"UnitStep", "[", RowBox[
                {"-", "k1"}], "]"}]}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k2"}], "]"}]}], "+", 
         RowBox[{SuperscriptBox[TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k2"}], "]"}]}]}], "Out[27]="}, 
      {"Output", TagBox[GridBox[{{"\[Piecewise]", 
           GridBox[{{RowBox[{"-", "1"}], RowBox[{RowBox[{"k1", "\[NotEqual]", 
                  "k2"}], "&&", RowBox[{"k1", "\[LessEqual]", "0"}], "&&", 
                RowBox[{"k2", "\[LessEqual]", "0"}]}]}, 
             {"0", TagBox["True", "PiecewiseDefault", AutoDelete -> True]}}, 
            ColumnAlignments -> {Left}, ColumnSpacings -> 1.2, 
            ColumnWidths -> Automatic, AllowedDimensions -> {2, Automatic}, 
            Selectable -> True, Editable -> True]}}, ColumnAlignments -> 
          {Left}, ColumnSpacings -> 0.5, ColumnWidths -> Automatic], 
        "Piecewise", SyntaxForm -> Equal, SelectWithContents -> True, 
        StripWrapperBoxes -> True, Selectable -> False, Editable -> False, 
        DeleteWithContents -> True], "Out[28]="}}|>, 
   <|"Code" -> "vevwick[nc[c[CR, k1, \\[Alpha], \\[Sigma]], \n  c[AN, k2, \
\\[Alpha], \\[Sigma]], c[CR, k3, \\[Alpha], \\[Sigma]], \n  c[AN, k4, \
\\[Alpha], \\[Sigma]]]]\nSimplifyKD[%]", "Reset" -> False, 
    "InLabel" -> "In[29]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}]}], 
       "Out[29]="}, {"Output", RowBox[
        {RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
         RowBox[{"(", RowBox[{RowBox[{TemplateBox[{RowBox[{"k1", ",", 
                   "k2"}]}, "KroneckerDeltaSeq"], " ", TemplateBox[
                {RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
               RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
             RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
                "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"k2", ",", 
                   "k3"}]}, "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", 
                 "[", "k3", "]"}]}]}], ")"}]}], "Out[30]="}}|>, 
   <|"Code" -> "normalorder[\n nc[c[AN, k, 1, UP], c[CR, k, 1, UP], c[AN, k1, \
1, UP], \n  c[CR, k1, 1, UP]]]\nvev[%]", "Reset" -> False, 
    "InLabel" -> "In[31]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[
              {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                      StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                  SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                  1, ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
         "+", RowBox[{TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                  StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                    RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                      1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}], "-", 
         RowBox[{SuperscriptBox[TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k"}], "]"}]}], "+", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k1"}], "]"}], "+", RowBox[{"vev", "[", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                    StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                       0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "]"}]}], 
       "Out[31]="}, {"Output", "0", "Out[32]="}}|>, 
   <|"Code" -> "nc[c[CR, k1, \\[Alpha], \\[Sigma]], c[AN, k2, \\[Alpha], \
\\[Sigma]]]\nnormalorder[\n nc[c[CR, k1, \\[Alpha], \\[Sigma]], c[AN, k2, \
\\[Alpha], \\[Sigma]]]]", "Reset" -> False, "InLabel" -> "In[33]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", 
               "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
               "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[33]="}, 
      {"Output", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k1", "\[Alpha]", "\[Sigma]"}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k2", "\[Alpha]", "\[Sigma]"}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}]}]}], "Out[34]="}}|>, 
   <|"Code" -> "psi[\\[Alpha]_, \\[Sigma]_] = \n sum[Exp[I k x] c[AN, k, \
\\[Alpha], \\[Sigma]], {k}]", "Reset" -> False, "InLabel" -> "In[35]:=", 
    "Cells" -> {{"Output", RowBox[{"sum", "[", 
         RowBox[{RowBox[{SuperscriptBox["\[ExponentialE]", 
              RowBox[{"\[ImaginaryI]", " ", "k", " ", "x"}]], " ", 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "\[Alpha]", 
                   "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
           RowBox[{"{", "k", "}"}]}], "]"}], "Out[35]="}}|>, 
   <|"Code" -> "NumericQ[x]\nNumericQ[k]\nNumericQ[Exp[I k x]]\nConjugate[k] \
^= k\nconj[Exp[I k x]]", "Reset" -> False, "InLabel" -> "In[36]:=", 
    "Cells" -> {{"Output", "False", "Out[36]="}, {"Output", "False", 
       "Out[37]="}, {"Output", "False", "Out[38]="}, 
      {"Output", "k", "Out[39]="}, {"Output", SuperscriptBox[
        "\[ExponentialE]", RowBox[{RowBox[{"-", "\[ImaginaryI]"}], " ", "k", 
          " ", "x"}]], "Out[40]="}}|>, 
   <|"Code" -> "conj[psi[\\[Alpha], \\[Sigma]]]", "Reset" -> False, 
    "InLabel" -> "In[41]:=", "Cells" -> 
     {{"Output", RowBox[{"sum", "[", RowBox[
          {RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                 {"-", "\[ImaginaryI]"}], " ", "k", " ", "x"}]], " ", 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "\[Alpha]", 
                   "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ",", 
           RowBox[{"{", "k", "}"}]}], "]"}], "Out[41]="}}|>, 
   <|"Code" -> "x1 = nc[c[CR, k1, \\[Alpha], \\[Sigma]], c[CR, k2, \\[Alpha], \
\\[Sigma]], \n  c[AN, k3, \\[Alpha], \\[Sigma]], c[AN, k4, \\[Alpha], \
\\[Sigma]]]", "Reset" -> False, "InLabel" -> "In[42]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", 
               "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
               "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", 
               "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
               "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[42]="}}|>, 
   <|"Code" -> "contraction[c[CR, k, \\[Alpha], \\[Sigma]], \n c[AN, kp, \
\\[Alpha]p, \\[Sigma]p]]\ncontraction[c[AN, k, \\[Alpha], \\[Sigma]], \n  \
c[CR, kp, \\[Alpha]p, \\[Sigma]p]] // Simplify", "Reset" -> False, 
    "InLabel" -> "In[43]:=", "Cells" -> 
     {{"Output", RowBox[{TemplateBox[{RowBox[{"k", ",", "kp"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[
          {RowBox[{"\[Alpha]", ",", "\[Alpha]p"}]}, "KroneckerDeltaSeq"], 
         " ", TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Sigma]p"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k"}], "]"}]}], "Out[43]="}, 
      {"Output", TagBox[GridBox[{{"\[Piecewise]", 
           GridBox[{{"1", RowBox[{RowBox[{"k", "\[Equal]", "kp"}], "&&", 
                RowBox[{"\[Alpha]", "\[Equal]", "\[Alpha]p"}], "&&", 
                RowBox[{"\[Sigma]", "\[Equal]", "\[Sigma]p"}], "&&", 
                RowBox[{"kp", ">", "0"}]}]}, {"0", TagBox["True", 
               "PiecewiseDefault", AutoDelete -> True]}}, ColumnAlignments -> 
             {Left}, ColumnSpacings -> 1.2, ColumnWidths -> Automatic, 
            AllowedDimensions -> {2, Automatic}, Selectable -> True, 
            Editable -> True]}}, ColumnAlignments -> {Left}, 
         ColumnSpacings -> 0.5, ColumnWidths -> Automatic], "Piecewise", 
        SyntaxForm -> Equal, SelectWithContents -> True, 
        StripWrapperBoxes -> True, Selectable -> False, Editable -> False, 
        DeleteWithContents -> True], "Out[44]="}}|>, 
   <|"Code" -> "contract[{a[AN, \\[Sigma]], a[CR, \\[Sigma]]}, {{1, \
2}}]\ncontract[{c[CR, k, \\[Alpha], \\[Sigma]], \n  c[AN, k, \\[Alpha], \
\\[Sigma]]}, {{1, 2}}]\ncontract[{c[CR, k1, \\[Alpha], \\[Sigma]], \n  c[AN, \
k2, \\[Alpha], \\[Sigma]], c[CR, k3, \\[Alpha], \\[Sigma]], \n  c[AN, k4, \
\\[Alpha], \\[Sigma]]}, {{1, 2}}]\ncontract[{c[CR, k1, \\[Alpha], \\[Sigma]], \
\n  c[AN, k2, \\[Alpha], \\[Sigma]], c[CR, k3, \\[Alpha], \\[Sigma]], \n  \
c[AN, k4, \\[Alpha], \\[Sigma]]}, {{1, 2}, {3, 4}}]\ncontract[{c[CR, k1, \
\\[Alpha], \\[Sigma]], \n  c[AN, k2, \\[Alpha], \\[Sigma]], c[CR, k3, \
\\[Alpha], \\[Sigma]], \n  c[AN, k4, \\[Alpha], \\[Sigma]]}, {{1, 4}, {3, \
2}}]\ncontract[{c[CR, k1, \\[Alpha], \\[Sigma]], \n  c[CR, k2, \\[Alpha], \
\\[Sigma]], c[AN, k3, \\[Alpha], \\[Sigma]], \n  c[AN, k4, \\[Alpha], \
\\[Sigma]]}, {{1, 3}, {2, 4}}]\ncontract[{c[CR, k1, \\[Alpha], \\[Sigma]], \n \
 c[CR, k2, \\[Alpha], \\[Sigma]], c[AN, k3, \\[Alpha], \\[Sigma]], \n  c[AN, \
k4, \\[Alpha], \\[Sigma]]}, {{1, 4}, {2, 3}}]", "Reset" -> False, 
    "InLabel" -> "In[45]:=", "Cells" -> {{"Output", "1", "Out[45]="}, 
      {"Output", RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}], 
       "Out[46]="}, {"Output", RowBox[
        {RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[TemplateBox[
                   {"c", RowBox[{"k3", "\[Alpha]", "\[Sigma]"}], 
                    "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                    SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                  ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                      "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                    SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                  ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
              TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 
                  0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
            DisplayForm], ")"}], " ", TemplateBox[
          {RowBox[{"k1", ",", "k2"}]}, "KroneckerDeltaSeq"], " ", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "Out[47]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k3"}], "]"}]}], "Out[48]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k1"}], "]"}], " ", 
         RowBox[{"(", RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
              "KroneckerDeltaSeq"], "-", RowBox[{TemplateBox[
                {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
               RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}]}], 
           ")"}]}], "Out[49]="}, {"Output", 
       RowBox[{RowBox[{"-", TemplateBox[{RowBox[{"k1", ",", "k3"}]}, 
            "KroneckerDeltaSeq"]}], " ", TemplateBox[
          {RowBox[{"k2", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k2"}], "]"}]}], "Out[50]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k2"}], "]"}]}], "Out[51]="}}|>, 
   <|"Code" -> 
     "x1\nwickorder[0, x1]\nwickorder[1, x1]\nwickorder[2, x1] // Simplify", 
    "Reset" -> False, "InLabel" -> "In[52]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", 
               "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
               "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", 
               "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
               "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[52]="}, 
      {"Output", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", 
                  "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                  "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", 
                  "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                  "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
          TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], DisplayForm], 
       "Out[53]="}, {"Output", RowBox[
        {RowBox[{RowBox[{"-", RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox[
                    "\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
                  RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", 
                          "\[Alpha]", "\[Sigma]"}], "\"\[Dagger]\""}, 
                       "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                      TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                          "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                       SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm]}], TagBox[StyleBox[
                    "\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
                DisplayForm], ")"}]}], " ", TemplateBox[
            {RowBox[{"k1", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k1", ",", "k4"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k2"}], "]"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k2", ",", "k4"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k2"}], "]"}]}]}], 
       "Out[54]="}, {"Output", RowBox[
        {RowBox[{"(", RowBox[{RowBox[{TemplateBox[{RowBox[{"k1", ",", 
                   "k4"}]}, "KroneckerDeltaSeq"], " ", TemplateBox[
                {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"]}], "-", 
             RowBox[{TemplateBox[{RowBox[{"k1", ",", "k3"}]}, 
                "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"k2", ",", 
                   "k4"}]}, "KroneckerDeltaSeq"]}]}], ")"}], " ", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k2"}], "]"}]}], 
       "Out[55]="}}|>, <|"Code" -> "nc[c[CR, k1, 1, UP], c[CR, k2, 1, UP], \
c[AN, k1, 1, UP], \n c[AN, k2, 1, UP]]\nwickorder[2, %] // Simplify", 
    "Reset" -> False, "InLabel" -> "In[56]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", TagBox[
                StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", TagBox[
                StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", TagBox[
                StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
            {"c", RowBox[{"k2", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                 FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[56]="}, 
      {"Output", TagBox[GridBox[{{"\[Piecewise]", 
           GridBox[{{RowBox[{"-", "1"}], RowBox[{RowBox[{"k1", "\[NotEqual]", 
                  "k2"}], "&&", RowBox[{"k1", "\[LessEqual]", "0"}], "&&", 
                RowBox[{"k2", "\[LessEqual]", "0"}]}]}, 
             {"0", TagBox["True", "PiecewiseDefault", AutoDelete -> True]}}, 
            ColumnAlignments -> {Left}, ColumnSpacings -> 1.2, 
            ColumnWidths -> Automatic, AllowedDimensions -> {2, Automatic}, 
            Selectable -> True, Editable -> True]}}, ColumnAlignments -> 
          {Left}, ColumnSpacings -> 0.5, ColumnWidths -> Automatic], 
        "Piecewise", SyntaxForm -> Equal, SelectWithContents -> True, 
        StripWrapperBoxes -> True, Selectable -> False, Editable -> False, 
        DeleteWithContents -> True], "Out[57]="}}|>, 
   <|"Code" -> "wick[nc[c[AN, k, 1, UP], c[CR, k, 1, UP], c[AN, k1, 1, UP], \
\n  c[CR, k1, 1, UP]]]\nSimplifyKD[%]", "Reset" -> False, 
    "InLabel" -> "In[58]:=", "Cells" -> 
     {{"Output", RowBox[{"1", "-", TagBox[RowBox[
           {TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
             StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
            RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                    TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[
                        1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                 SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                 1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                     StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
            TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
             StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
          DisplayForm], "-", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
              FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[TemplateBox[
                 {"c", RowBox[{"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                      FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0, 0]] & ]}], 
                  "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                    TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[
                        1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
            TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
             StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
          DisplayForm], "-", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
              FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[TemplateBox[
                 {"c", RowBox[{"k", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                      FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0, 0]] & ]}], 
                  "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                    TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[
                        1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                 SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                 1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", TagBox[
                     StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], 
              StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
              TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                    TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[
                        1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                  SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
            TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
             StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
          DisplayForm], "-", RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], 
           "]"}], "+", RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[
                 StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
                 StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
                RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                   FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 
                    0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
              DisplayForm], ")"}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k"}], "]"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k", ",", "k1"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                    FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[0, 1, 0]] & ], RowBox[
                   {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                          TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                       "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                      TemplateBox[{"c", RowBox[{"k1", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                        SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                  TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 
                      0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                       0]] & ]}], DisplayForm], "+", RowBox[
                {TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
                  "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
                   RowBox[{"-", "k"}], "]"}]}]}], ")"}]}], "-", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k", ",", "k1"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{SuperscriptBox[TemplateBox[{RowBox[{"k", ",", "k1"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k"}], "]"}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}]}]}], "Out[58]="}, 
      {"Output", RowBox[{InterpretationBox[RowBox[{"\"-\"", 
            TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", FontColor -> 
                  RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                    1, 0]] & ], RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{"k", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                       TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                       TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                 FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[0, 1, 0]] & ]}], DisplayForm]}], 
          -Sneg`dd[Sneg`nc[c[0, k, 1, 1], c[0, k1, 1, 1], c[1, k, 1, 1], 
             c[1, k1, 1, 1]]]], "-", RowBox[
          {RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k", ",", "k1"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}]}], "+", 
         RowBox[{"UnitStep", "[", "k", "]"}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           RowBox[{"UnitStep", "[", "k", "]"}]}], "-", 
         RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], "+", 
         RowBox[{RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           RowBox[{"UnitStep", "[", "k1", "]"}]}], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k", "1", TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                         StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                        TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                     "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k", ",", "k1"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", "k1", "]"}]}]}], "Out[59]="}}|>, 
   <|"Code" -> "wick[nc[c[CR, k1, \\[Alpha], \\[Sigma]], c[AN, k2, \\[Alpha], \
\\[Sigma]], \n  c[CR, k3, \\[Alpha], \\[Sigma]], c[AN, k4, \\[Alpha], \
\\[Sigma]]]]", "Reset" -> False, "InLabel" -> "In[60]:=", 
    "Cells" -> {{"Output", RowBox[{InterpretationBox[
          RowBox[{"\"-\"", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                 FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", 
                       "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
                    SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", "\[Sigma]"}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                       "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], TagBox[
                StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
                StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
             DisplayForm]}], -Sneg`dd[Sneg`nc[c[0, k1, \[Alpha], \[Sigma]], 
             c[0, k3, \[Alpha], \[Sigma]], c[1, k2, \[Alpha], \[Sigma]], 
             c[1, k4, \[Alpha], \[Sigma]]]]], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k1", ",", "k2"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k1", ",", "k4"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                    FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[0, 1, 0]] & ], RowBox[
                   {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", 
                          "\[Alpha]", "\[Sigma]"}], "\"\[Dagger]\""}, 
                       "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                      TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                          "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                       SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm]}], TagBox[StyleBox[
                    "\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
                DisplayForm], "+", RowBox[{TemplateBox[{RowBox[{"k1", ",", 
                     "k4"}]}, "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", 
                   "[", RowBox[{"-", "k1"}], "]"}]}]}], ")"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}]}], 
       "Out[60]="}}|>, <|"Code" -> "wick[nc[c[CR, k1, \\[Alpha], \\[Sigma]], \
c[AN, k2, \\[Alpha], \\[Sigma]], \n   c[CR, k3, \\[Alpha], \\[Tau]], \n   \
c[AN, k4, \\[Alpha], \\[Tau]]]] // Expand", "Reset" -> False, 
    "InLabel" -> "In[61]:=", "Cells" -> 
     {{"Output", RowBox[{InterpretationBox[RowBox[{"\"-\"", 
            TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", FontColor -> 
                  RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                    1, 0]] & ], RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", 
                       "\[Tau]"}], "\"\[Dagger]\""}, "Subsuperscript", 
                    SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", "\[Sigma]"}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                       "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], TagBox[
                StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 0]], 
                StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
             DisplayForm]}], -Sneg`dd[Sneg`nc[c[0, k1, \[Alpha], \[Sigma]], 
             c[0, k3, \[Alpha], \[Tau]], c[1, k2, \[Alpha], \[Sigma]], 
             c[1, k4, \[Alpha], \[Tau]]]]], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                        "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 
                    0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
              DisplayForm], ")"}], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
            "KroneckerDeltaSeq"]}], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", "\[Tau]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                        "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 
                    0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
              DisplayForm], ")"}], " ", TemplateBox[
            {RowBox[{"k1", ",", "k2"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k3", "\[Alpha]", "\[Tau]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k1", ",", "k4"}]}, "KroneckerDeltaSeq"], 
           " ", TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           SuperscriptBox[TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                        "\[Sigma]"}], "\"\""}, "Subsuperscript", 
                     SyntaxForm -> SubsuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}], TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ]}], DisplayForm], ")"}], " ", 
           TemplateBox[{RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{RowBox[{"(", TagBox[RowBox[{TagBox[StyleBox["\"\[Colon]\"", 
                  FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[0, 1, 0]] & ], RowBox[{TagBox[StyleBox[
                    TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                      "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                  StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                  TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Alpha]", 
                        "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                      SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                TagBox[StyleBox["\"\[Colon]\"", FontColor -> RGBColor[0, 1, 
                    0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
              DisplayForm], ")"}], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           SuperscriptBox[TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k3"}], "]"}]}]}], "Out[61]="}}|>, 
   <|"Code" -> "y1 = normalorder[\n  nc[c[CR, k1, \\[Alpha], \\[Sigma]], \
c[AN, k2, \\[Alpha], \\[Sigma]]]]\ny2 = normalorder[\n  nc[c[CR, k3, \
\\[Beta], \\[Tau]], c[AN, k4, \\[Beta], \\[Tau]]]]", "Reset" -> False, 
    "InLabel" -> "In[62]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k1", "\[Alpha]", "\[Sigma]"}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k2", "\[Alpha]", "\[Sigma]"}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}]}]}], "Out[62]="}, 
      {"Output", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k3", "\[Beta]", "\[Tau]"}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k4", "\[Beta]", "\[Tau]"}], "\"\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k3"}], "]"}]}]}], "Out[63]="}}|>, 
   <|"Code" -> "y3 = nc[y1, y2]\ny4 = vevwick[y3]\nSimplifyKD[%]", 
    "Reset" -> False, "InLabel" -> "In[64]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"\[Alpha]", ",", "\[Beta]"}]}, "KroneckerDeltaSeq"], 
           " ", TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Beta]", 
                   "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "\[Alpha]", 
                 "\[Sigma]"}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Beta]", 
                 "\[Tau]"}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                 "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Beta]", 
                 "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                   "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}], " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"k3", "\[Beta]", "\[Tau]"}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k4", "\[Beta]", "\[Tau]"}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
               RowBox[{TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
                  "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
                   RowBox[{"-", "k3"}], "]"}]}]}], ")"}]}]}], "Out[64]="}, 
      {"Output", RowBox[{RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           SuperscriptBox[TemplateBox[{RowBox[{"\[Alpha]", ",", "\[Beta]"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", SuperscriptBox[
            TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k2", ",", "k3"}]}, "KroneckerDeltaSeq"], " ", 
           SuperscriptBox[TemplateBox[{RowBox[{"\[Alpha]", ",", "\[Beta]"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", SuperscriptBox[
            TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k3"}], "]"}]}]}], "Out[65]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[
          {RowBox[{"\[Alpha]", ",", "\[Beta]"}]}, "KroneckerDeltaSeq"], " ", 
         TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"UnitStep", "[", "k3", 
           "]"}]}], "Out[66]="}}|>, <|"Code" -> "y5 = Simplify[y3 - y4]", 
    "Reset" -> False, "InLabel" -> "In[67]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{"-", RowBox[{"(", RowBox[{TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k3", "\[Beta]", 
                     "\[Tau]"}], "\"\[Dagger]\""}, "Subsuperscript", 
                  SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                  1, ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                     "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Beta]", 
                     "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
         "-", RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "\[Beta]", "\[Tau]"}], "\"\[Dagger]\""}, 
                "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {"k4", "\[Beta]", "\[Tau]"}], "\"\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"\[Alpha]", ",", "\[Beta]"}]}, "KroneckerDeltaSeq"], 
           " ", TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "\[Beta]", 
                       "\[Tau]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
               RowBox[{TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
                  "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"\[Alpha]", 
                     ",", "\[Beta]"}]}, "KroneckerDeltaSeq"], " ", 
                 TemplateBox[{RowBox[{"\[Sigma]", ",", "\[Tau]"}]}, 
                  "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
                   RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"(", RowBox[
                    {RowBox[{"-", "1"}], "+", RowBox[{"UnitStep", "[", 
                       RowBox[{"-", "k3"}], "]"}]}], ")"}]}]}], ")"}]}], "-", 
         RowBox[{TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "\[Alpha]", "\[Sigma]"}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "\[Alpha]", 
                   "\[Sigma]"}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}]}], 
       "Out[67]="}}|>, <|"Code" -> "Sum[y5, {\\[Alpha], 1, 2}, {\\[Beta], 1, \
2}, {\\[Sigma], 0, 1}, {\\[Tau], \n  0, 1}]", "Reset" -> False, 
    "InLabel" -> "In[68]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[
              {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                     TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"k3", "1", TagBox[StyleBox[
                       "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                      StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", TagBox[
                      StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                         0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", TagBox[
                      StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                         0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
         "-", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "2", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "2", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"k1", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                       TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm]}], "+", RowBox[{TemplateBox[
                  {RowBox[{"k1", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
                 RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1"}], "+", RowBox[
                      {"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], 
                   ")"}]}]}], ")"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                       TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm]}], "+", RowBox[{TemplateBox[
                  {RowBox[{"k1", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
                 RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1"}], "+", RowBox[
                      {"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], 
                   ")"}]}]}], ")"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"k1", "2", TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                       TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm]}], "+", RowBox[{TemplateBox[
                  {RowBox[{"k1", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
                 RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1"}], "+", RowBox[
                      {"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], 
                   ")"}]}]}], ")"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"k1", "2", TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                       TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm]}], "+", RowBox[{TemplateBox[
                  {RowBox[{"k1", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
                 RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
                 RowBox[{"(", RowBox[{RowBox[{"-", "1"}], "+", RowBox[
                      {"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], 
                   ")"}]}]}], ")"}]}], "-", RowBox[{"4", " ", 
           TemplateBox[{RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], 
           " ", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "2", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "2", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{"16", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}]}], 
       "Out[68]="}}|>, <|"Code" -> "Simplify[%]", "Reset" -> False, 
    "InLabel" -> "In[69]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[
              {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                     TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"c", RowBox[{"k3", "1", TagBox[StyleBox[
                       "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                      StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", TagBox[
                      StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                         0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", TagBox[
                      StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                         0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
         "-", RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k3", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "2", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k3", "2", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "2", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "1", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "1", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "2", TagBox[StyleBox["\"\[DownArrow]\"", 
                     FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                      FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                   TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "-", 
         RowBox[{"4", " ", TemplateBox[{RowBox[{"k3", ",", "k4"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                {"c", RowBox[{"k1", "2", TagBox[StyleBox["\"\[UpArrow]\"", 
                     FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                      FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k2", "2", 
                   TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{"16", " ", TemplateBox[{RowBox[{"k1", ",", "k2"}]}, 
            "KroneckerDeltaSeq"], " ", TemplateBox[
            {RowBox[{"k3", ",", "k4"}]}, "KroneckerDeltaSeq"], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k1"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "k3"}], "]"}]}], "+", 
         RowBox[{TemplateBox[{RowBox[{"k2", ",", "k3"}]}, 
            "KroneckerDeltaSeq"], " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{"k1", "1", TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k4", "1", 
                       TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm]}], "+", RowBox[
                {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "1", 
                       TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k4", "1", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
               RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                       TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k4", "2", TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
               RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k1", "2", 
                       TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{"k4", "2", TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
               RowBox[{"4", " ", TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
                  "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
                   RowBox[{"-", "k1"}], "]"}]}], "+", RowBox[{"4", " ", 
                 TemplateBox[{RowBox[{"k1", ",", "k4"}]}, 
                  "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", 
                   RowBox[{"-", "k1"}], "]"}], " ", RowBox[{"UnitStep", "[", 
                   RowBox[{"-", "k3"}], "]"}]}]}], ")"}]}]}], 
       "Out[69]="}}|>}|>
