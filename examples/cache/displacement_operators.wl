<|"Source" -> "displacement_operators.md", "SnegVersion" -> "2.2.1", 
 "Results" -> 
  {<|"Code" -> "snegbosonoperators[a];\nsnegcomplexconstants[z, z1, z2];", 
    "Reset" -> True, "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "o[z1_, z2_] := z1 Conjugate[z2] - Conjugate[z1] z2;", 
    "Reset" -> False, "InLabel" -> "In[3]:=", "Cells" -> {}|>, 
   <|"Code" -> "d[z_] := Exp[z a[CR] - Conjugate[z] a[AN]]", 
    "Reset" -> False, "InLabel" -> "In[4]:=", "Cells" -> {}|>, 
   <|"Code" -> "d1[z_] := \n  nc[Exp[-1/2 Abs[z]^2], Exp[z a[CR]], \
Exp[-Conjugate[z] a[AN]]];\nd2[z_] := \n  nc[Exp[1/2 Abs[z]^2], \
Exp[-Conjugate[z] a[AN]], Exp[z a[CR]]];", "Reset" -> False, 
    "InLabel" -> "In[5]:=", "Cells" -> {}|>, 
   <|"Code" -> "d[-z] == conj[d[z]]\nd[-z] == 1/d[z]", "Reset" -> False, 
    "InLabel" -> "In[7]:=", "Cells" -> {{"Output", "True", "Out[7]="}, 
      {"Output", "True", "Out[8]="}}|>, 
   <|"Code" -> "d1[z]\nFullSimplify[%]\n% == d[z]", "Reset" -> False, 
    "InLabel" -> "In[9]:=", "Cells" -> 
     {{"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
          FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], "2"], 
           "2"], "-", RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm], " ", RowBox[{"Conjugate", "[", "z", "]"}]}], "+", 
          RowBox[{FractionBox["1", "2"], " ", RowBox[
             {"(", RowBox[{RowBox[{RowBox[{"-", "z"}], " ", RowBox[
                   {"Conjugate", "[", "z", "]"}], " ", RowBox[
                   {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                       "Superscript", SyntaxForm -> SuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                      TemplateBox[{"a", "\"\""}, "Superscript", SyntaxForm -> 
                        SuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
                RowBox[{"z", " ", RowBox[{"Conjugate", "[", "z", "]"}], " ", 
                  RowBox[{"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                         FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
       "Out[9]="}, {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
          RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
               SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
            RowBox[{"Conjugate", "[", "z", "]"}]}]}]], "Out[10]="}, 
      {"Output", "True", "Out[11]="}}|>, 
   <|"Code" -> "d2[z]\nFullSimplify[%]\n% == d[z]", "Reset" -> False, 
    "InLabel" -> "In[12]:=", "Cells" -> 
     {{"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
          FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], "2"], 
           "2"], "-", RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm], " ", RowBox[{"Conjugate", "[", "z", "]"}]}], "+", 
          RowBox[{FractionBox["1", "2"], " ", RowBox[
             {"(", RowBox[{RowBox[{"z", " ", RowBox[{"Conjugate", "[", "z", 
                    "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                       {"a", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                        SuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                    StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                    TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                       SyntaxForm -> SuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm]}]}], "-", RowBox[{"z", " ", 
                  RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                   {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                         FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
       "Out[12]="}, {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
          RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
               SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
            RowBox[{"Conjugate", "[", "z", "]"}]}]}]], "Out[13]="}, 
      {"Output", "True", "Out[14]="}}|>, 
   <|"Code" -> "commutator[a[AN], d1[z]]\nFullSimplify[%]\n% == z d[z]", 
    "Reset" -> False, "InLabel" -> "In[15]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{RowBox[{"-", "z"}], " ", 
           RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                 {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                      "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                      SuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
                FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                  "2"], "2"], "-", RowBox[{TagBox[StyleBox[TemplateBox[
                     {"a", "\"\""}, "Superscript", SyntaxForm -> 
                      SuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
                  RowBox[{"Conjugate", "[", "z", "]"}]}], "+", 
                RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", RowBox[
                     {RowBox[{RowBox[{"-", "z"}], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}], " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                        RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                         {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                "Superscript", SyntaxForm -> SuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                "Superscript", SyntaxForm -> SuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}], "+", RowBox[{"z", " ", 
           RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                       {"a", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                        SuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
                  FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                    "2"], "2"], "-", RowBox[{TagBox[StyleBox[TemplateBox[
                       {"a", "\"\""}, "Superscript", SyntaxForm -> 
                        SuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
                    RowBox[{"Conjugate", "[", "z", "]"}]}], "+", 
                  RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", RowBox[
                       {RowBox[{RowBox[{"-", "z"}], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}], " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
               "+", RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[
                   {RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                        ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
                    FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", 
                        "]"}], "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                        TemplateBox[{"a", "\"\""}, "Superscript", 
                         SyntaxForm -> SuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                        "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                       "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", 
                          "z"}], " ", RowBox[{"Conjugate", "[", "z", "]"}], 
                          " ", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                    "Superscript", SyntaxForm -> SuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"a", "\"\""}, "Superscript", SyntaxForm -> 
                     SuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
             ")"}]}], "+", RowBox[{FractionBox["1", "2"], " ", 
           RowBox[{"(", RowBox[{RowBox[{"z", " ", RowBox[{"Conjugate", "[", 
                   "z", "]"}], " ", RowBox[{SuperscriptBox["\[ExponentialE]", 
                    RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                       SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], "2"], 
                       "2"], "-", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
                        RowBox[{"Conjugate", "[", "z", "]"}]}], "+", 
                      RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", 
                          RowBox[{RowBox[{RowBox[{"-", "z"}], " ", RowBox[
                          {"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                      "Superscript", SyntaxForm -> SuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"a", "\"\""}, "Superscript", SyntaxForm -> 
                       SuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                      SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                      1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               "-", RowBox[{"z", " ", RowBox[{"Conjugate", "[", "z", "]"}], 
                 " ", RowBox[{"(", RowBox[{RowBox[{SuperscriptBox[
                        "\[ExponentialE]", RowBox[{RowBox[{"z", " ", TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                          SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                          "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[
                      {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                          {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                          "-", FractionBox[SuperscriptBox[RowBox[{"Abs", "[", 
                          "z", "]"}], "2"], "2"], "-", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {"(", RowBox[{RowBox[{RowBox[{"-", "z"}], " ", RowBox[
                  {"Conjugate", "[", "z", "]"}], " ", RowBox[{"(", 
                   RowBox[{RowBox[{SuperscriptBox["\[ExponentialE]", 
                        RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                          SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                          "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[
                      {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                          {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                          "-", FractionBox[SuperscriptBox[RowBox[{"Abs", "[", 
                          "z", "]"}], "2"], "2"], "-", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                {"z", " ", RowBox[{"Conjugate", "[", "z", "]"}], " ", 
                 RowBox[{"(", RowBox[{RowBox[{"2", " ", RowBox[
                        {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                          {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                          "-", FractionBox[SuperscriptBox[RowBox[{"Abs", "[", 
                          "z", "]"}], "2"], "2"], "-", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[
                      {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                          {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                          "-", FractionBox[SuperscriptBox[RowBox[{"Abs", "[", 
                          "z", "]"}], "2"], "2"], "-", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                        FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                         TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}], 
       "Out[15]="}, {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                 {"a", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                  SuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
            RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                 SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
              RowBox[{"Conjugate", "[", "z", "]"}]}]}]], " ", "z"}], 
       "Out[16]="}, {"Output", "True", "Out[17]="}}|>, 
   <|"Code" -> 
     "commutator[a[CR], d1[z]]\nFullSimplify[%]\n% == Conjugate[z] d[z]", 
    "Reset" -> False, "InLabel" -> "In[18]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{RowBox[{"-", RowBox[{"Conjugate", "[", "z", "]"}]}], " ", 
           RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                 {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                      "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                      SuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
                FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                  "2"], "2"], "-", RowBox[{TagBox[StyleBox[TemplateBox[
                     {"a", "\"\""}, "Superscript", SyntaxForm -> 
                      SuperscriptBox], ScriptSizeMultipliers -> 1, 
                    ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
                  RowBox[{"Conjugate", "[", "z", "]"}]}], "+", 
                RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", RowBox[
                     {RowBox[{RowBox[{"-", "z"}], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}], " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                        RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                         {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                "Superscript", SyntaxForm -> SuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                "Superscript", SyntaxForm -> SuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm]}]}], "+", RowBox[
          {RowBox[{"Conjugate", "[", "z", "]"}], " ", 
           RowBox[{"(", RowBox[{SuperscriptBox["\[ExponentialE]", 
                RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                       {"a", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                        SuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
                  FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                    "2"], "2"], "-", RowBox[{TagBox[StyleBox[TemplateBox[
                       {"a", "\"\""}, "Superscript", SyntaxForm -> 
                        SuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
                    RowBox[{"Conjugate", "[", "z", "]"}]}], "+", 
                  RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", RowBox[
                       {RowBox[{RowBox[{"-", "z"}], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}], " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
               "+", RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[
                   {RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                        ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
                    FractionBox[SuperscriptBox[RowBox[{"Abs", "[", "z", 
                        "]"}], "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                        TemplateBox[{"a", "\"\""}, "Superscript", 
                         SyntaxForm -> SuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                        "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                       "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", 
                          "z"}], " ", RowBox[{"Conjugate", "[", "z", "]"}], 
                          " ", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                    "Superscript", SyntaxForm -> SuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"a", "\"\""}, "Superscript", SyntaxForm -> 
                     SuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
             ")"}]}], "+", RowBox[{FractionBox["1", "2"], " ", 
           RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z"}], " ", 
                 RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                  {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                       {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                      "-", FractionBox[SuperscriptBox[RowBox[{"Abs", "[", 
                          "z", "]"}], "2"], "2"], "-", RowBox[{TagBox[
                         StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                         "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                      "Superscript", SyntaxForm -> SuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                      SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                      1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                      SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                      1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
               "+", RowBox[{"z", " ", RowBox[{"Conjugate", "[", "z", "]"}], 
                 " ", RowBox[{"(", RowBox[{RowBox[{SuperscriptBox[
                        "\[ExponentialE]", RowBox[{RowBox[{"z", " ", TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                          SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                          "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                     "+", RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[
                         {RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                          SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                          "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}], "+", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {"(", RowBox[{RowBox[{"z", " ", RowBox[{"Conjugate", "[", "z", 
                   "]"}], " ", RowBox[{"(", RowBox[{RowBox[{SuperscriptBox[
                        "\[ExponentialE]", RowBox[{RowBox[{"z", " ", TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                          SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                          "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                     "+", RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[
                         {RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                          SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                          "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                {"z", " ", RowBox[{"Conjugate", "[", "z", "]"}], " ", 
                 RowBox[{"(", RowBox[{RowBox[{"2", " ", RowBox[
                        {SuperscriptBox["\[ExponentialE]", RowBox[{RowBox[
                          {"z", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                          "-", FractionBox[SuperscriptBox[RowBox[{"Abs", "[", 
                          "z", "]"}], "2"], "2"], "-", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                     "+", RowBox[{SuperscriptBox["\[ExponentialE]", RowBox[
                         {RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "-", FractionBox[
                          SuperscriptBox[RowBox[{"Abs", "[", "z", "]"}], 
                          "2"], "2"], "-", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z", "]"}]}], "+", RowBox[{FractionBox["1", 
                          "2"], " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z"}], " ", RowBox[{"Conjugate", "[", "z", 
                          "]"}], " ", RowBox[{TagBox[StyleBox[TemplateBox[
                          {"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{"z", " ", 
                          RowBox[{"Conjugate", "[", "z", "]"}], " ", RowBox[
                          {"(", RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}]], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                         ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                       StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 
                          0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                         ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}]}], 
       "Out[18]="}, {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{RowBox[{"z", " ", TagBox[StyleBox[TemplateBox[
                 {"a", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                  SuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
            RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                 SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
                ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
              RowBox[{"Conjugate", "[", "z", "]"}]}]}]], " ", 
         RowBox[{"Conjugate", "[", "z", "]"}]}], "Out[19]="}, 
      {"Output", "True", "Out[20]="}}|>, 
   <|"Code" -> "nc[d[z1], d[z2]]\nexpr1 = FullSimplify[%]\nExp[1/2 o[z1, z2]] \
d[z1 + z2]\nexpr2 = FullSimplify[%]\nFullSimplify[expr1 == expr2]", 
    "Reset" -> False, "InLabel" -> "In[21]:=", 
    "Cells" -> {{"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"z1", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
          RowBox[{"z2", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
          RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
               SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
            RowBox[{"Conjugate", "[", "z1", "]"}]}], "-", 
          RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
               SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
            RowBox[{"Conjugate", "[", "z2", "]"}]}], "+", 
          RowBox[{FractionBox["1", "2"], " ", RowBox[
             {"(", RowBox[{RowBox[{RowBox[{"-", "z2"}], " ", RowBox[
                   {"(", RowBox[{RowBox[{"z1", " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", 
                RowBox[{"z1", " ", RowBox[{"(", RowBox[{RowBox[{"z2", " ", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                      "-", RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], 
                        " ", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", 
                RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], " ", 
                  RowBox[{"(", RowBox[{RowBox[{"z1", " ", RowBox[{"(", 
                          RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", 
                RowBox[{RowBox[{"Conjugate", "[", "z1", "]"}], " ", 
                  RowBox[{"(", RowBox[{RowBox[{"z2", " ", RowBox[{"(", 
                          RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z2", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}]}]], 
       "Out[21]="}, {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{RowBox[{"(", RowBox[{"z1", "+", "z2"}], ")"}], " ", 
            TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm]}], "-", RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{"z2", "+", RowBox[{"2", " ", TagBox[
                   StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                     SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 
                     1, ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
              ")"}], " ", RowBox[{"Conjugate", "[", "z1", "]"}]}], "+", 
          RowBox[{FractionBox["1", "2"], " ", RowBox[{"(", RowBox[{"z1", "-", 
                RowBox[{"2", " ", TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                     "Superscript", SyntaxForm -> SuperscriptBox], 
                    ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                     {1, 1}], DisplayForm]}]}], ")"}], " ", 
            RowBox[{"Conjugate", "[", "z2", "]"}]}]}]], "Out[22]="}, 
      {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{RowBox[{"(", RowBox[{"z1", "+", "z2"}], ")"}], " ", 
            TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm]}], "+", RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z2"}], " ", 
                  RowBox[{"Conjugate", "[", "z1", "]"}]}], "+", 
                RowBox[{"z1", " ", RowBox[{"Conjugate", "[", "z2", "]"}]}]}], 
              ")"}]}], "-", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                "\"\""}, "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm], " ", RowBox[{"Conjugate", "[", RowBox[{"z1", "+", 
                "z2"}], "]"}]}]}]], "Out[23]="}, 
      {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{RowBox[{"(", RowBox[{"z1", "+", "z2"}], ")"}], " ", 
            TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
               "Superscript", SyntaxForm -> SuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm]}], "-", RowBox[{FractionBox["1", "2"], " ", "z2", 
            " ", RowBox[{"Conjugate", "[", "z1", "]"}]}], "+", 
          RowBox[{FractionBox["1", "2"], " ", "z1", " ", 
            RowBox[{"Conjugate", "[", "z2", "]"}]}], "-", 
          RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
               SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
            RowBox[{"Conjugate", "[", RowBox[{"z1", "+", "z2"}], "]"}]}]}]], 
       "Out[24]="}, {"Output", "True", "Out[25]="}}|>, 
   <|"Code" -> "expr1 = nc[d[z1], d[z2], conj@d[z1]]\nexpr2 = Exp[o[z1, z2]] \
d[z2]\nFullSimplify[expr1 == expr2]", "Reset" -> False, 
    "InLabel" -> "In[26]:=", "Cells" -> 
     {{"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"z2", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
          RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
               SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
            RowBox[{"Conjugate", "[", "z2", "]"}]}], "+", 
          RowBox[{FractionBox["1", "2"], " ", RowBox[
             {"(", RowBox[{RowBox[{RowBox[{"-", "z2"}], " ", RowBox[
                   {"(", RowBox[{RowBox[{"z1", " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", 
                RowBox[{"z1", " ", RowBox[{"(", RowBox[{RowBox[{"z2", " ", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                      "-", RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], 
                        " ", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", 
                RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], " ", 
                  RowBox[{"(", RowBox[{RowBox[{"z1", " ", RowBox[{"(", 
                          RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", 
                RowBox[{RowBox[{"Conjugate", "[", "z1", "]"}], " ", 
                  RowBox[{"(", RowBox[{RowBox[{"z2", " ", RowBox[{"(", 
                          RowBox[{"1", "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z2", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}], 
          "+", RowBox[{FractionBox["1", "2"], " ", 
            RowBox[{"(", RowBox[{RowBox[{"z1", " ", RowBox[{"(", RowBox[
                     {RowBox[{RowBox[{"-", "z1"}], " ", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", 
                RowBox[{"z2", " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                         {"-", "z1"}], " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", 
                RowBox[{RowBox[{"Conjugate", "[", "z1", "]"}], " ", 
                  RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], " ", 
                        RowBox[{"(", RowBox[{"1", "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", 
                RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], " ", 
                  RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], " ", 
                        RowBox[{"(", RowBox[{"1", "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", 
                RowBox[{"z1", " ", RowBox[{"(", RowBox[{RowBox[{"z1", " ", 
                        RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                      "+", RowBox[{"z2", " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z2", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{FractionBox[
                         "1", "2"], " ", RowBox[{"(", RowBox[{RowBox[
                          {RowBox[{"-", "z2"}], " ", RowBox[{"(", RowBox[
                          {RowBox[{"z1", " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "-", RowBox[{RowBox[
                          {"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", RowBox[
                          {"z1", " ", RowBox[{"(", RowBox[{RowBox[{"z2", " ", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                          "-", RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], 
                          " ", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "+", RowBox[
                          {RowBox[{"Conjugate", "[", "z2", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{"z1", " ", RowBox[
                          {"(", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{"z2", " ", RowBox[
                          {"(", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z2", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}]}], 
                    ")"}]}], "+", RowBox[{FractionBox["1", "2"], " ", 
                  RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z2"}], " ", 
                        RowBox[{"(", RowBox[{RowBox[{"z1", " ", RowBox[{"(", 
                          RowBox[{RowBox[{RowBox[{"-", "z1"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
                          "+", RowBox[{RowBox[{"Conjugate", "[", "z1", "]"}], 
                          " ", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], 
                          " ", RowBox[{"(", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}], 
                      "+", RowBox[{"z1", " ", RowBox[{"(", RowBox[{RowBox[
                          {"z2", " ", RowBox[{"(", RowBox[{RowBox[{RowBox[
                          {"-", "z1"}], " ", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{RowBox[
                          {"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z2", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], 
                          " ", RowBox[{"(", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], "+", RowBox[{TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}], 
                      "+", RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], 
                        " ", RowBox[{"(", RowBox[{RowBox[{"z1", " ", RowBox[
                          {"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], " ", 
                          TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z1", "]"}]}], "-", RowBox[{"z1", " ", RowBox[
                          {"(", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], 
                          " ", RowBox[{"(", RowBox[{RowBox[{"2", " ", TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}], 
                      "-", RowBox[{RowBox[{"Conjugate", "[", "z1", "]"}], 
                        " ", RowBox[{"(", RowBox[{RowBox[{"z2", " ", RowBox[
                          {"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], " ", 
                          TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], " ", RowBox[{"Conjugate", 
                          "[", "z1", "]"}]}], "-", RowBox[{"z1", " ", RowBox[
                          {"(", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z2", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{RowBox[{"-", "z1"}], 
                          " ", RowBox[{"(", RowBox[{RowBox[{"2", " ", TagBox[
                          StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}]}], 
                    ")"}]}], "-", RowBox[{RowBox[{"Conjugate", "[", "z1", 
                    "]"}], " ", RowBox[{"(", RowBox[{RowBox[{"z1", " ", 
                        RowBox[{"(", RowBox[{"1", "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "+", RowBox[
                       {"z2", " ", RowBox[{"(", RowBox[{"1", "+", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "-", RowBox[
                       {RowBox[{"Conjugate", "[", "z2", "]"}], " ", RowBox[
                         {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], "+", RowBox[{FractionBox[
                         "1", "2"], " ", RowBox[{"(", RowBox[{RowBox[
                          {RowBox[{"-", "z2"}], " ", RowBox[{"(", RowBox[
                          {RowBox[{"z1", " ", RowBox[{"(", RowBox[{RowBox[
                          {"2", " ", TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm]}], 
                          "+", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {"(", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}], "+", 
                          RowBox[{"z1", " ", RowBox[{"(", RowBox[{RowBox[
                          {"z2", " ", RowBox[{"(", RowBox[{RowBox[{"2", " ", 
                          TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\[Dagger]\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z2", "]"}], " ", RowBox[
                          {"(", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], "+", 
                          RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                          "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                          SuperscriptBox], ScriptSizeMultipliers -> 1, 
                          ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                          StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                          1, 0]], TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}]}], ")"}]}], "+", 
                          RowBox[{RowBox[{"Conjugate", "[", "z2", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{"z1", " ", RowBox[
                          {"(", RowBox[{RowBox[{"2", " ", TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z1", "]"}], " ", 
                          RowBox[{"(", RowBox[{RowBox[{"z2", " ", RowBox[
                          {"(", RowBox[{RowBox[{"2", " ", TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}], "+", RowBox[{TagBox[
                          StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}], ")"}]}], "-", RowBox[
                          {RowBox[{"Conjugate", "[", "z2", "]"}], " ", RowBox[
                          {TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
                          "Superscript", SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                          FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                          TemplateBox[{"a", "\"\""}, "Superscript", 
                          SyntaxForm -> SuperscriptBox], 
                          ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                          {1, 1}], DisplayForm]}]}]}], ")"}]}]}], ")"}]}]}], 
                    ")"}]}]}], ")"}]}]}]], "Out[26]="}, 
      {"Output", SuperscriptBox["\[ExponentialE]", 
        RowBox[{RowBox[{"z2", " ", TagBox[StyleBox[TemplateBox[{"a", 
                "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
                SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "-", 
          RowBox[{"z2", " ", RowBox[{"Conjugate", "[", "z1", "]"}]}], "+", 
          RowBox[{"z1", " ", RowBox[{"Conjugate", "[", "z2", "]"}]}], "-", 
          RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
               SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], " ", 
            RowBox[{"Conjugate", "[", "z2", "]"}]}]}]], "Out[27]="}, 
      {"Output", "True", "Out[28]="}}|>, 
   <|"Code" -> "nc[d[z], a[AN], conj@d[z]] // Simplify\nnc[d[z], a[CR], \
conj@d[z]] // Simplify", "Reset" -> False, "InLabel" -> "In[29]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"-", "z"}], "+", 
         TagBox[StyleBox[TemplateBox[{"a", "\"\""}, "Superscript", 
            SyntaxForm -> SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[29]="}, 
      {"Output", RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
            "Superscript", SyntaxForm -> SuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], "-", RowBox[{"Conjugate", "[", "z", "]"}]}], 
       "Out[30]="}}|>}|>
