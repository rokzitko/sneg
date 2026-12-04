<|"Source" -> "snegtoascii_asciitosneg.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegfermionoperators[c];\nsnegbosonoperators[a];\
\nsnegrealconstants[eps, U];", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {}|>, 
   <|"Code" -> 
     "x = c[]\ny = snegtoascii[x]\nz = asciitosneg[y]\nFullForm[z == x]", 
    "Reset" -> False, "InLabel" -> "In[4]:=", 
    "Cells" -> {{"Output", RowBox[{"c", "[", "]"}], "Out[4]="}, 
      {"Output", "\"c()\"", "Out[5]="}, {"Output", 
       TagBox[StyleBox[TemplateBox[{"c", "\"\""}, "Superscript", 
          SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
         ScriptBaselineShifts -> {1, 1}], DisplayForm], "Out[6]="}, 
      {"Output", TagBox[StyleBox[RowBox[{"Equal", "[", 
           RowBox[{RowBox[{"c", "[", "1", "]"}], ",", 
             RowBox[{"c", "[", "]"}]}], "]"}], ShowSpecialCharacters -> 
          False, ShowStringCharacters -> True, NumberMarks -> True], 
        FullForm], "Out[7]//FullForm="}}|>, 
   <|"Code" -> "x = c[AN]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[8]:=", 
    "Cells" -> {{"Output", TagBox[StyleBox[TemplateBox[{"c", "\"\""}, 
          "Superscript", SyntaxForm -> SuperscriptBox], 
         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
        DisplayForm], "Out[8]="}, {"Output", "\"c()\"", "Out[9]="}, 
      {"Output", TagBox[StyleBox[TemplateBox[{"c", "\"\""}, "Superscript", 
          SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
         ScriptBaselineShifts -> {1, 1}], DisplayForm], "Out[10]="}, 
      {"Output", "True", "Out[11]="}}|>, 
   <|"Code" -> "x = c[CR]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[12]:=", 
    "Cells" -> {{"Output", TagBox[StyleBox[TemplateBox[
          {"c", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
           SuperscriptBox], ScriptSizeMultipliers -> 1, 
         ScriptBaselineShifts -> {1, 1}], DisplayForm], "Out[12]="}, 
      {"Output", "\"c+()\"", "Out[13]="}, {"Output", 
       TagBox[StyleBox[TemplateBox[{"c", "\"\[Dagger]\""}, "Superscript", 
          SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
         ScriptBaselineShifts -> {1, 1}], DisplayForm], "Out[14]="}, 
      {"Output", "True", "Out[15]="}}|>, 
   <|"Code" -> 
     "x = number[a[]]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[16]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
            SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
            SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[16]="}, 
      {"Output", "\"a+()a()\"", "Out[17]="}, 
      {"Output", RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
            "Superscript", SyntaxForm -> SuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
            "Superscript", SyntaxForm -> SuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm]}], "Out[18]="}, {"Output", "True", "Out[19]="}}|>, 
   <|"Code" -> 
     "x = number[c[]]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[20]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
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
            DisplayForm]}], "+", RowBox[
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
            DisplayForm]}]}], "Out[20]="}, {"Output", 
       RowBox[{"\"c+(0)c(0)\"", "+", "\"c+(1)c(1)\""}], "Out[21]="}, 
      {"Output", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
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
            DisplayForm]}], "+", RowBox[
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
            DisplayForm]}]}], "Out[22]="}, {"Output", "True", "Out[23]="}}|>, 
   <|"Code" -> 
     "x = number[c[k]]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[24]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                   "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                  StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "+", RowBox[
          {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[24]="}, {"Output", 
       RowBox[{"\"c+(k,0)c(k,0)\"", "+", "\"c+(k,1)c(k,1)\""}], "Out[25]="}, 
      {"Output", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {"k", TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                    RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[
                      0, 0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                   "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                  StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}], "+", RowBox[
          {TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[26]="}, {"Output", "True", "Out[27]="}}|>, 
   <|"Code" -> 
     "x = number[c[k, l]]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[28]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", TagBox[
                  StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                     1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", TagBox[
                  StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[28]="}, {"Output", 
       RowBox[{"\"c+(k,l,0)c(k,l,0)\"", "+", "\"c+(k,l,1)c(k,l,1)\""}], 
       "Out[29]="}, {"Output", RowBox[
        {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", 
                 TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", TagBox[
                  StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                     1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
         RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", 
                 TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"c", RowBox[{"k", "l", TagBox[
                  StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm]}]}], "Out[30]="}, {"Output", "True", "Out[31]="}}|>, 
   <|"Code" -> "x = eps number[c[]] + U hubbard[c[]]\ny = \
snegtoascii[x]\nFullForm[y]\nz = asciitosneg[y]\nz == x", "Reset" -> False, 
    "InLabel" -> "In[32]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"eps", " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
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
             ")"}]}], "-", RowBox[{"U", " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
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
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
       "Out[32]="}, {"Output", RowBox[
        {RowBox[{RowBox[{"(", RowBox[{"\"c+(0)c(0)\"", "+", 
               "\"c+(1)c(1)\""}], ")"}], " ", "eps"}], "-", 
         RowBox[{"\"c+(0)c+(1)c(0)c(1)\"", " ", "U"}]}], "Out[33]="}, 
      {"Output", TagBox[StyleBox[RowBox[{"Plus", "[", 
           RowBox[{RowBox[{"Times", "[", RowBox[{RowBox[{"Plus", "[", 
                   RowBox[{"\"c+(0)c(0)\"", ",", "\"c+(1)c(1)\""}], "]"}], 
                 ",", "eps"}], "]"}], ",", RowBox[{"Times", "[", RowBox[
                {RowBox[{"-", "1"}], ",", "\"c+(0)c+(1)c(0)c(1)\"", ",", 
                 "U"}], "]"}]}], "]"}], ShowSpecialCharacters -> False, 
         ShowStringCharacters -> True, NumberMarks -> True], FullForm], 
       "Out[34]//FullForm="}, {"Output", 
       RowBox[{RowBox[{"eps", " ", RowBox[{"(", RowBox[{RowBox[
                {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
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
             ")"}]}], "-", RowBox[{"U", " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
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
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
       "Out[35]="}, {"Output", "True", "Out[36]="}}|>, 
   <|"Code" -> "x = ket[]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[37]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ], TagBox[StyleBox[
            "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[37]="}, {"Output", "\"|>\"", "Out[38]="}, 
      {"Output", TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[39]="}, 
      {"Output", "True", "Out[40]="}}|>, 
   <|"Code" -> "x = ket[m]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[41]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ], RowBox[{"m"}], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[41]="}, 
      {"Output", "\"|m>\"", "Out[42]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"m"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[43]="}, {"Output", "True", "Out[44]="}}|>, 
   <|"Code" -> 
     "x = ket[m, n]\ny = snegtoascii[x]\nz = asciitosneg[y]\nz == x", 
    "Reset" -> False, "InLabel" -> "In[45]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ], RowBox[{"m", "n"}], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[45]="}, 
      {"Output", "\"|m,n>\"", "Out[46]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"m", "n"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[47]="}, {"Output", "True", "Out[48]="}}|>, 
   <|"Code" -> "x = number[c[]]~nc~ket[m]\ny = snegtoascii[x]\nz = \
asciitosneg[y]\nz == x", "Reset" -> False, "InLabel" -> "In[49]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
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
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{"m"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], "+", 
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
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{"m"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "Out[49]="}, 
      {"Output", RowBox[{"\"c+(0)c(0)|m>\"", "+", "\"c+(1)c(1)|m>\""}], 
       "Out[50]="}, {"Output", RowBox[
        {RowBox[{TagBox[StyleBox[TemplateBox[{"c", RowBox[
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
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{"m"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], "+", 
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
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{"m"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "Out[51]="}, 
      {"Output", "True", "Out[52]="}}|>, 
   <|"Code" -> "x = nc[(eps number[c[]] + U hubbard[c[]]), ket[m, n]]\ny = \
snegtoascii[x]\nz = asciitosneg[y]\nz == x", "Reset" -> False, 
    "InLabel" -> "In[53]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"eps", " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {"m", "n"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}], "+", RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {"m", "n"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}]}], ")"}]}], "-", 
         RowBox[{"U", " ", RowBox[{TagBox[StyleBox[TemplateBox[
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
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[{"m", "n"}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}]}], 
       "Out[53]="}, {"Output", RowBox[
        {RowBox[{RowBox[{"(", RowBox[{"\"c+(0)c(0)|m,n>\"", "+", 
               "\"c+(1)c(1)|m,n>\""}], ")"}], " ", "eps"}], "-", 
         RowBox[{"\"c+(0)c+(1)c(0)c(1)|m,n>\"", " ", "U"}]}], "Out[54]="}, 
      {"Output", RowBox[{RowBox[{"eps", " ", RowBox[
            {"(", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[{"c", 
                     RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {"m", "n"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}], "+", RowBox[{TagBox[StyleBox[TemplateBox[
                    {"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"c", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {"m", "n"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}]}], ")"}]}], "-", 
         RowBox[{"U", " ", RowBox[{TagBox[StyleBox[TemplateBox[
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
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                  {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[{"m", "n"}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}]}], 
       "Out[55]="}, {"Output", "True", "Out[56]="}}|>, 
   <|"Code" -> "x = nc[bra[1], op, number[c[]], ket[m]]\ny = \
snegtoascii[x]\nz = asciitosneg[y]\nz == x", "Reset" -> False, 
    "InLabel" -> "In[57]:=", "Cells" -> 
     {{"Output", RowBox[
        {RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], TagBox[StyleBox[
                "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], "op", StyleBox["\[CenterDot]", 
            FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
             TemplateBox[{"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                   FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                    FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"m"}], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm]}], "+", RowBox[
          {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], TagBox[StyleBox[
                "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], "op", StyleBox["\[CenterDot]", 
            FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
             TemplateBox[{"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                   FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                    FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"m"}], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm]}]}], "Out[57]="}, {"Output", 
       RowBox[{RowBox[{"\"<1|\"", StyleBox["\[CenterDot]", 
            FontColor -> RGBColor[0, 1, 0]], "op", StyleBox["\[CenterDot]", 
            FontColor -> RGBColor[0, 1, 0]], "\"c+(0)c(0)|m>\""}], "+", 
         RowBox[{"\"<1|\"", StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], "op", StyleBox["\[CenterDot]", 
            FontColor -> RGBColor[0, 1, 0]], "\"c+(1)c(1)|m>\""}]}], 
       "Out[58]="}, {"Output", RowBox[
        {RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], TagBox[StyleBox[
                "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], "op", StyleBox["\[CenterDot]", 
            FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
             TemplateBox[{"c", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                   FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                    FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"m"}], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm]}], "+", RowBox[
          {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], TagBox[StyleBox[
                "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], "op", StyleBox["\[CenterDot]", 
            FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
             TemplateBox[{"c", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                   FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                    FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
              "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[{"c", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"m"}], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm]}]}], "Out[59]="}, {"Output", "True", 
       "Out[60]="}}|>}|>
