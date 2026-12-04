<|"Source" -> "braket.md", "SnegVersion" -> "2.2.1", 
 "Results" -> 
  {<|"Code" -> "snegfermionoperators[a, b]\nsnegrealconstants[J]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "bra[]\nket[]", "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ], TagBox[StyleBox[
            "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[3]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[4]="}}|>, 
   <|"Code" -> "bra[1]\n2 bra[1]\nbra[1] + bra[2]\nket[1]\n2 ket[1]\nket[1] + \
ket[2]\nnc[ket[1], bra[1]]", "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
          TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[5]="}, 
      {"Output", InterpretationBox[RowBox[
         {"2", TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
             TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm]}], 2*Sneg`bra[1]], "Out[6]="}, 
      {"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm], "+", 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"2"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm]}], "Out[7]="}, 
      {"Output", TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"1"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[8]="}, {"Output", InterpretationBox[
        RowBox[{"2", TagBox[RowBox[{TagBox[StyleBox[
               "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 0]], 
              StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
             RowBox[{"1"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], 2*Sneg`ket[1]], 
       "Out[9]="}, {"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm], "+", 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"2"}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm]}], "Out[10]="}, 
      {"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm]}], "Out[11]="}}|>, 
   <|"Code" -> "nc[bra[1], ket[1]]\nnc[bra[1], ket[2]]\nnc[bra[x], \
ket[y]]\nnc[bra[x], ket[y], bra[w], ket[z]]", "Reset" -> False, 
    "InLabel" -> "In[12]:=", "Cells" -> {{"Output", "1", "Out[12]="}, 
      {"Output", "0", "Out[13]="}, {"Output", TemplateBox[
        {RowBox[{"x", ",", "y"}]}, "KroneckerDeltaSeq"], "Out[14]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"w", ",", "z"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"x", ",", "y"}]}, 
          "KroneckerDeltaSeq"]}], "Out[15]="}}|>, 
   <|"Code" -> 
     "bra[1, 2]\nbra[1, Null]\nbra[Null, 2]\nbra[1, 2, 3]\nbra[1, Null, 3]", 
    "Reset" -> False, "InLabel" -> "In[16]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ], RowBox[{"1", "2"}], 
          TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[16]="}, 
      {"Output", TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"1", "\[SmallCircle]"}], TagBox[StyleBox[
            "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[17]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"\[SmallCircle]", "2"}], TagBox[StyleBox[
            "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[18]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"1", "2", "3"}], TagBox[StyleBox[
            "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[19]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"1", "\[SmallCircle]", "3"}], 
          TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[20]="}}|>, 
   <|"Code" -> "nc[bra[Null], ket[Null]]\nnc[bra[Null, Null], ket[Null, \
Null]]\nnc[bra[Null, Null, x, Null], ket[Null, Null, y, Null]]\nnc[bra[Null, \
Null, x, Null], ket[Null, Null, y, 1]]\nnc[bra[1, Null], ket[Null, 2]]", 
    "Reset" -> False, "InLabel" -> "In[21]:=", 
    "Cells" -> {{"Output", "1", "Out[21]="}, {"Output", "1", "Out[22]="}, 
      {"Output", TemplateBox[{RowBox[{"x", ",", "y"}]}, "KroneckerDeltaSeq"], 
       "Out[23]="}, {"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"\[SmallCircle]", 
              "\[SmallCircle]", "x", "\[SmallCircle]"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"\[SmallCircle]", 
              "\[SmallCircle]", "y", "1"}], TagBox[StyleBox[
              "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
             StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
          DisplayForm]}], "Out[24]="}, {"Output", 
       RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"1", "\[SmallCircle]"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"\[SmallCircle]", "2"}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm]}], "Out[25]="}}|>, 
   <|"Code" -> "nc[bra[x, Null], ket[y, 1]]\nnc[bra[Null, x1], %]", 
    "Reset" -> False, "InLabel" -> "In[26]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"x", "\[SmallCircle]"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"y", "1"}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm]}], "Out[26]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"1", ",", "x1"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"x", ",", "y"}]}, 
          "KroneckerDeltaSeq"]}], "Out[27]="}}|>, 
   <|"Code" -> "operatorQ[a]\nnc[ket[], bra[], a[]]\nnc[bra[], a[]]\nnc[a[], \
bra[], b[]]\nnc[bra[1], a[], ket[1]]", "Reset" -> False, 
    "InLabel" -> "In[28]:=", "Cells" -> {{"Output", "True", "Out[28]="}, 
      {"Output", RowBox[{RowBox[{"a", "[", "]"}], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], TagBox[StyleBox[
              "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
             StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[RowBox[
           {TagBox[StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], "Out[29]="}, 
      {"Output", RowBox[{RowBox[{"a", "[", "]"}], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], TagBox[StyleBox[
              "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 0]], 
             StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
          DisplayForm]}], "Out[30]="}, {"Output", 
       RowBox[{RowBox[{"a", "[", "]"}], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], RowBox[{"b", "[", "]"}], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], TagBox[StyleBox[
              "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 0]], 
             StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
          DisplayForm]}], "Out[31]="}, {"Output", RowBox[{"a", "[", "]"}], 
       "Out[32]="}}|>, 
   <|"Code" -> "a1 = nc[ket[x1], ket[y1]]\na2 = nc[bra[y2], bra[x2]]", 
    "Reset" -> False, "InLabel" -> "In[33]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"x1"}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"y1"}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm]}], "Out[33]="}, 
      {"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"y2"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{"x2"}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm]}], "Out[34]="}}|>, 
   <|"Code" -> "nc[ket[Null, y1], ket[x1, Null]]\nnc[ket[x1, Null], ket[Null, \
y1]]\nnc[bra[Null, y2], bra[x2, Null]]\nnc[bra[x2, Null], bra[Null, y2]]", 
    "Reset" -> False, "InLabel" -> "In[35]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ], RowBox[{"x1", "y1"}], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
              RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "Out[35]="}, 
      {"Output", TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"x1", "y1"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[36]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"x2", "y2"}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[37]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"x2", "y2"}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[38]="}}|>, 
   <|"Code" -> "k1 = ket[Null, y1]~nc~ket[x1, Null]\nb1 = bra[x2, \
Null]~nc~bra[Null, y2]\nnc[b1, k1]", "Reset" -> False, 
    "InLabel" -> "In[39]:=", "Cells" -> 
     {{"Output", TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"x1", "y1"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[39]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"x2", "y2"}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[40]="}, {"Output", 
       RowBox[{TemplateBox[{RowBox[{"x1", ",", "x2"}]}, "KroneckerDeltaSeq"], 
         " ", TemplateBox[{RowBox[{"y1", ",", "y2"}]}, 
          "KroneckerDeltaSeq"]}], "Out[41]="}}|>, 
   <|"Code" -> "spinket[1/2]\nspinbra[1/2]", "Reset" -> False, 
    "InLabel" -> "In[42]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
              TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                 RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                   0.5, 0]] & ]}], DisplayForm], ",", 
           TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox[
                   "1", "2"]}]}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], "}"}], 
       "Out[42]="}, {"Output", RowBox[
        {"{", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
               StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], ",", TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
               StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
              TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                 RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                   0.5, 0]] & ]}], DisplayForm]}], "}"}], "Out[43]="}}|>, 
   <|"Code" -> "sz = spinketbraZ[1/2]\nsp = spinketbraP[1/2]\nsm = \
spinketbraM[1/2]\nsx = spinketbraX[1/2]\nsy = spinketbraY[1/2]", 
    "Reset" -> False, "InLabel" -> "In[44]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{RowBox[{"-", FractionBox["1", "2"]}], " ", 
           RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                 StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                 StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{FractionBox["1", "2"]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}]}], 
       "Out[44]="}, {"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox[
                 "1", "2"]}]}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], "Out[45]="}, 
      {"Output", RowBox[
        {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox[
                 "1", "2"]}]}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm]}], "Out[46]="}, 
      {"Output", RowBox[{RowBox[{FractionBox["1", "2"], " ", 
           RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                 StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}]}], 
       "Out[47]="}, {"Output", RowBox[{RowBox[{FractionBox["1", "2"], " ", 
           "\[ImaginaryI]", " ", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "2"], " ", "\[ImaginaryI]", " ", 
           RowBox[{TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}]}], 
       "Out[48]="}}|>, <|"Code" -> "nc[sz, ket[1/2]]\nnc[sz, ket[-1/2]]", 
    "Reset" -> False, "InLabel" -> "In[49]:=", 
    "Cells" -> {{"Output", InterpretationBox[RowBox[{FractionBox["1", "2"], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
             TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm]}], Sneg`ket[1/2]/2], 
       "Out[49]="}, {"Output", InterpretationBox[
        RowBox[{RowBox[{"-", FractionBox["1", "2"]}], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox[
                  "1", "2"]}]}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], 
        -1/2*Sneg`ket[-1/2]], "Out[50]="}}|>, 
   <|"Code" -> "ops = {a[], b[]};\nmakebasis[ops]\nv = \
vacuum[]\nMatrixForm[bz = qsbasis[ops]]\nMatrixForm[bvc = Map[{#[[1]], \
ap[#[[2]], v]} &, bz]]", "Reset" -> False, "InLabel" -> "In[51]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{TagBox[StyleBox[TemplateBox[{"a", RowBox[
                {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                     0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                      0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
           TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                   "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                  StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
           TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
           TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                   "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                  StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}], 
       "Out[52]="}, {"Output", TagBox[
        RowBox[{TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
               0]] & ]}], DisplayForm], "Out[53]="}, 
      {"Output", TagBox[RowBox[{"(", "\[NoBreak]", 
          GridBox[{{RowBox[{"{", RowBox[{RowBox[{"-", "2"}], ",", "0"}], 
               "}"}], RowBox[{"{", "1", "}"}]}, 
            {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                  "2"]}], "}"}], RowBox[{"{", RowBox[{TagBox[StyleBox[
                   TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], ",", 
                 TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}]}, 
            {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
             RowBox[{"{", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                      {"b", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                          FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}], ",", FractionBox[RowBox[
                   {RowBox[{TagBox[StyleBox[TemplateBox[{"a", RowBox[
                          {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                         "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                       FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                        TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                         SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm]}], "-", RowBox[
                     {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[
                          StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                         SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                       FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                        TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                         SyntaxForm -> SubsuperscriptBox], 
                        ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                         {1, 1}], DisplayForm]}]}], SqrtBox["2"]], ",", 
                 RowBox[{TagBox[StyleBox[TemplateBox[{"a", RowBox[
                        {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                      "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}]}], "}"}]}, 
            {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
             RowBox[{"{", RowBox[{"-", RowBox[{"(", RowBox[{TagBox[StyleBox[
                       TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                      FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                       TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                        SyntaxForm -> SubsuperscriptBox], 
                       ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                        {1, 1}], DisplayForm]}], ")"}]}], "}"}]}, 
            {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
             RowBox[{"{", RowBox[{RowBox[{TagBox[StyleBox[TemplateBox[
                      {"a", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                       "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                       SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                     ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                   StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                   TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}], ",", RowBox[
                  {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                    FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                     TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                          StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                      SyntaxForm -> SubsuperscriptBox], 
                     ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                      {1, 1}], DisplayForm]}]}], "}"}]}, 
            {RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
             RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[{"a", 
                     RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "}"}]}}, 
           RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[54]//MatrixForm="}, {"Output", 
       TagBox[RowBox[{"(", "\[NoBreak]", GridBox[
           {{RowBox[{"{", RowBox[{RowBox[{"-", "2"}], ",", "0"}], "}"}], 
             RowBox[{"{", TagBox[RowBox[{TagBox[StyleBox[
                    "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[
                      0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                       0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                    FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                    "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 1]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
                  TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                     RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                       1, 0, 0]] & ], TagBox[StyleBox[
                    "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 1]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
                  TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                     RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[
                       0, 1, 0]] & ]}], DisplayForm], "}"}]}, 
            {RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                  "2"]}], "}"}], RowBox[{"{", RowBox[{TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                      FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                      "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 
                        0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                         0]] & ]}], DisplayForm], ",", TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                      FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                      "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                        0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                         0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                      FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                       FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 
                        0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                         0]] & ]}], DisplayForm]}], "}"}]}, 
            {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
             RowBox[{"{", RowBox[{InterpretationBox[RowBox[{"\"-\"", 
                    TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], -Sneg`vc[0, 0, 1, 1]], 
                 ",", FractionBox[RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                          0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], "-", TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], SqrtBox["2"]], ",", 
                 InterpretationBox[RowBox[{"\"-\"", TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], -Sneg`vc[1, 1, 0, 0]]}], 
               "}"}]}, {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
             RowBox[{"{", InterpretationBox[RowBox[{"\"-\"", TagBox[
                   RowBox[{TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], -Sneg`vc[1, 0, 1, 0]], 
               "}"}]}, {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", 
                  "2"]}], "}"}], RowBox[{"{", RowBox[{InterpretationBox[
                  RowBox[{"\"-\"", TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                          RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 
                          0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], -Sneg`vc[1, 0, 1, 1]], 
                 ",", InterpretationBox[RowBox[{"\"-\"", TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                         FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 1, 0]] & ], TagBox[
                        StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                         "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                          0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                        StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                          1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], -Sneg`vc[1, 1, 1, 0]]}], 
               "}"}]}, {RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
             RowBox[{"{", TagBox[RowBox[{TagBox[StyleBox[
                    "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[
                      0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                       0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                    FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                    "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                      1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
                  TagBox[StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                     RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                       1, 0, 0]] & ], TagBox[StyleBox[
                    "\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 0, 
                      1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
                  TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                     RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[
                       0, 1, 0]] & ]}], DisplayForm], "}"}]}}, 
           RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[55]//MatrixForm="}}|>, 
   <|"Code" -> "baza = QSpseudospin[bvc, a[]];\nbaza // MatrixForm", 
    "Reset" -> False, "InLabel" -> "In[56]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[{"(", "\[NoBreak]", 
          GridBox[{{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                 FractionBox["1", "2"]}], "}"}], RowBox[{"{", TagBox[
                RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                    FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                   {FractionBox["1", "2"]}], TagBox[StyleBox[
                    "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                      0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                       0]] & ]}], DisplayForm], "}"}]}, 
            {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
             RowBox[{"{", RowBox[{FractionBox[RowBox[{TagBox[StyleBox[
                      TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                       SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                         FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                        {FractionBox["1", "2"]}], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm]}], SqrtBox["2"]], "-", 
                 FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                        RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                        "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                        SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                    StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                    TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox["1", 
                          "2"]}]}], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm]}], SqrtBox["2"]]}], 
               "}"}]}, {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
             RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                     RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", 
                       "2"]}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}], "}"}]}, {RowBox[{"{", RowBox[{"1", ",", 
                 FractionBox["1", "2"]}], "}"}], RowBox[{"{", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {FractionBox["1", "2"]}], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm]}], "}"}]}}, 
           RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[57]//MatrixForm="}}|>, 
   <|"Code" -> 
     "oz = nc[sz, 1/2 (number[b[], UP] - number[b[], DO])] // Expand", 
    "Reset" -> False, "InLabel" -> "In[58]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{FractionBox["1", "4"], " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                 StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{FractionBox["1", "2"]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                 StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{FractionBox["1", "2"]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}]}], 
       "Out[58]="}}|>, <|"Code" -> "op = nc[sp, b[CR, DO]~nc~b[AN, UP]]\nom = \
nc[sm, b[CR, UP]~nc~b[AN, DO]]", "Reset" -> False, "InLabel" -> "In[59]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                 "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                 "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[RowBox[
           {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ], RowBox[{FractionBox["1", "2"]}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox[
                 "1", "2"]}]}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], "Out[59]="}, 
      {"Output", RowBox[{TagBox[StyleBox[TemplateBox[
            {"b", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                 "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
            "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[RowBox[
           {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ], RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
          FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm]}], "Out[60]="}}|>, 
   <|"Code" -> "spinspin[a[], b[]] // Expand", "Reset" -> False, 
    "InLabel" -> "In[61]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{RowBox[{"-", FractionBox["1", "4"]}], " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"a", RowBox[
                  {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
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
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"a", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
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
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> RGBColor[1, 
                       0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                        0]] & ]}], "\"\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}]}], 
       "Out[61]="}}|>, <|"Code" -> "ss = oz + 1/2 (op + om) // Expand", 
    "Reset" -> False, "InLabel" -> "In[62]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{FractionBox["1", "4"], " ", 
           RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                  {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[
                       0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                        1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 
                1, ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                 StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{FractionBox["1", "2"]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "2"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                    StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm]}]}], "-", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{RowBox[{"-", FractionBox["1", "2"]}]}], 
                TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                  FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                   FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                 {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                 StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "+", 
         RowBox[{FractionBox["1", "4"], " ", RowBox[
            {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                 SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
               ScriptBaselineShifts -> {1, 1}], DisplayForm], 
             StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                     "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                    StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                 "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
               ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
              DisplayForm], StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 
                1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                  "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
                RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                  "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                    0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[
                 StyleBox["\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 
                    0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                     0]] & ], RowBox[{FractionBox["1", "2"]}], 
                TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                   RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                    RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}]}], 
       "Out[62]="}}|>, <|"Code" -> "spinbasis[1/2]", "Reset" -> False, 
    "InLabel" -> "In[63]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {RowBox[{"{", RowBox[{RowBox[{"{", FractionBox["1", "2"], "}"}], 
               ",", RowBox[{"{", TagBox[RowBox[{TagBox[StyleBox[
                      "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ], RowBox[{FractionBox["1", "2"]}], 
                    TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ]}], DisplayForm], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {"-", FractionBox["1", "2"]}], "}"}], ",", RowBox[
                {"{", TagBox[RowBox[{TagBox[StyleBox[
                      "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ], RowBox[{RowBox[{"-", FractionBox["1", 
                         "2"]}]}], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm], "}"}]}], "}"}]}], "}"}], 
       "Out[63]="}}|>, <|"Code" -> "ket[x1]\nconj[%]", "Reset" -> False, 
    "InLabel" -> "In[64]:=", "Cells" -> 
     {{"Output", TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"x1"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[64]="}, {"Output", 
       TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
          RowBox[{"x1"}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
            FontColor -> RGBColor[1, 0.5, 0]], 
           StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
        DisplayForm], "Out[65]="}}|>, 
   <|"Code" -> "{ket[x1], ket[x2]}\nconj[%]", "Reset" -> False, 
    "InLabel" -> "In[66]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"x1"}], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], ",", TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{"x2"}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], "}"}], 
       "Out[66]="}, {"Output", RowBox[
        {"{", RowBox[{TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
               StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
              RowBox[{"x1"}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ]}], DisplayForm], ",", 
           TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"x2"}], TagBox[StyleBox[
                "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm]}], "}"}], "Out[67]="}}|>, 
   <|"Code" -> "ap[Null, vc[]]", "Reset" -> False, "InLabel" -> "In[68]:=", 
    "Cells" -> {{"Output", RowBox[{"ap", "[", RowBox[{"Null", ",", 
           RowBox[{"vc", "[", "]"}]}], "]"}], "Out[68]="}}|>, 
   <|"Code" -> "ap[ket[1], vc[]]", "Reset" -> False, "InLabel" -> "In[69]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
             TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
               0]] & ]}], DisplayForm], "Out[69]="}}|>, 
   <|"Code" -> "ap[ket[1], vc[0, 0]]", "Reset" -> False, 
    "InLabel" -> "In[70]:=", "Cells" -> 
     {{"Output", TagBox[RowBox[{TagBox[StyleBox[
            "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
              0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
             TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
               0]] & ]}], DisplayForm], "Out[70]="}}|>, 
   <|"Code" -> "ap[bra[x], %]", "Reset" -> False, "InLabel" -> "In[71]:=", 
    "Cells" -> {{"Output", RowBox[{TemplateBox[{RowBox[{"1", ",", "x"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[
          {"(", TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
                  0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
              TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                 RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                   0, 0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                  RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 0]], 
               StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
            DisplayForm], ")"}]}], "Out[71]="}}|>, 
   <|"Code" -> "ap[ket[1, Null, Null], vc[0, 0]]\nap[ket[Null, 2, Null], \
%]\nxx = ap[ket[Null, Null, 3], %]", "Reset" -> False, 
    "InLabel" -> "In[72]:=", "Cells" -> 
     {{"Output", TagBox[RowBox[{TagBox[StyleBox[
            "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
              0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1", "\[SmallCircle]", 
               "\[SmallCircle]"}], TagBox[StyleBox[
               "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
              StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
           DisplayForm], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], DisplayForm], 
       "Out[72]="}, {"Output", TagBox[
        RowBox[{TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1", "2", 
               "\[SmallCircle]"}], TagBox[StyleBox[
               "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 0]], 
              StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
           DisplayForm], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], DisplayForm], 
       "Out[73]="}, {"Output", TagBox[
        RowBox[{TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1", "2", "3"}], 
             TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
               0]] & ]}], DisplayForm], "Out[74]="}}|>, 
   <|"Code" -> "ap[ket[1], vc[0, 0]]\nap[ket[2], %]", "Reset" -> False, 
    "InLabel" -> "In[75]:=", "Cells" -> 
     {{"Output", TagBox[RowBox[{TagBox[StyleBox[
            "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
              0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], 
             TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
               0]] & ]}], DisplayForm], "Out[75]="}, 
      {"Output", RowBox[{"ap", "[", RowBox[
          {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"2"}], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], ",", TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
                  0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
              TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                 RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                   0, 0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                  RGBColor[0, 0, 1]] & ], TagBox[RowBox[
                {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
                    RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                     RGBColor[1, 0.5, 0]] & ], RowBox[{"1"}], TagBox[
                  StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                    RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                     RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
              TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                 RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                   1, 0]] & ]}], DisplayForm]}], "]"}], "Out[76]="}}|>, 
   <|"Code" -> "xx\nap[bra[x1, x2, x3], xx]\nap[bra[x1, Null, Null], xx]", 
    "Reset" -> False, "InLabel" -> "In[77]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[
         {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
            FontColor -> RGBColor[0, 1, 0]], 
           StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{"1", "2", "3"}], 
             TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
               0]] & ]}], DisplayForm], "Out[77]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"1", ",", "x1"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"2", ",", "x2"}]}, 
          "KroneckerDeltaSeq"], " ", TemplateBox[{RowBox[{"3", ",", "x3"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[
          {"(", TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
                  0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
              TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                 RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                   0, 0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                  RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 0]], 
               StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
            DisplayForm], ")"}]}], "Out[78]="}, 
      {"Output", RowBox[{"ap", "[", RowBox[
          {TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{"x1", "\[SmallCircle]", 
                "\[SmallCircle]"}], TagBox[StyleBox[
                "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                  0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
            DisplayForm], ",", TagBox[RowBox[{TagBox[StyleBox[
                "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
                  0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
              TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                 RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                   0, 0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                  RGBColor[0, 0, 1]] & ], TagBox[RowBox[
                {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
                    RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                     RGBColor[1, 0.5, 0]] & ], RowBox[{"1", "2", "3"}], 
                 TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                    RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                     RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
              TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                 RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                   1, 0]] & ]}], DisplayForm]}], "]"}], "Out[79]="}}|>, 
   <|"Code" -> "baza // MatrixForm", "Reset" -> False, 
    "InLabel" -> "In[80]:=", "Cells" -> 
     {{"Output", TagBox[RowBox[{"(", "\[NoBreak]", 
          GridBox[{{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                 FractionBox["1", "2"]}], "}"}], RowBox[{"{", TagBox[
                RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                    FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                   {FractionBox["1", "2"]}], TagBox[StyleBox[
                    "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                      0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                       0]] & ]}], DisplayForm], "}"}]}, 
            {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
             RowBox[{"{", RowBox[{FractionBox[RowBox[{TagBox[StyleBox[
                      TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                       SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                         FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                        {FractionBox["1", "2"]}], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm]}], SqrtBox["2"]], "-", 
                 FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                        RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                        "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                        SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                    StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                    TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox["1", 
                          "2"]}]}], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm]}], SqrtBox["2"]]}], 
               "}"}]}, {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
             RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                     RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", 
                       "2"]}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}], "}"}]}, {RowBox[{"{", RowBox[{"1", ",", 
                 FractionBox["1", "2"]}], "}"}], RowBox[{"{", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {FractionBox["1", "2"]}], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm]}], "}"}]}}, 
           RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[80]//MatrixForm="}}|>, 
   <|"Code" -> "b1 = baza[[2, 2, 1]]\nc1 = conj[b1]\nc1~nc~b1\nvev[%]", 
    "Reset" -> False, "InLabel" -> "In[81]:=", 
    "Cells" -> {{"Output", RowBox[
        {FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                     RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[
                       0, 0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                 FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                  FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                {FractionBox["1", "2"]}], TagBox[StyleBox[
                 "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                   0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                    0]] & ]}], DisplayForm]}], SqrtBox["2"]], "-", 
         FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                     RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                       1, 0, 0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                 FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                  FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                   0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                    0]] & ]}], DisplayForm]}], SqrtBox["2"]]}], "Out[81]="}, 
      {"Output", RowBox[{FractionBox[RowBox[
           {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                    "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
              RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                 "\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                   0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
               RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                 "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                   0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                    0]] & ]}], DisplayForm]}], SqrtBox["2"]], "-", 
         FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                     RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                       1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                 FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                  FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                  RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], 
          SqrtBox["2"]]}], "Out[82]="}, {"Output", 
       RowBox[{RowBox[{FractionBox["1", "2"], " ", 
           RowBox[{"(", RowBox[{"1", "-", RowBox[{TagBox[StyleBox[TemplateBox[
                    {"b", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                         FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                          FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
             ")"}]}], "+", RowBox[{FractionBox["1", "2"], " ", 
           RowBox[{"(", RowBox[{"1", "-", RowBox[{TagBox[StyleBox[TemplateBox[
                    {"b", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                         FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
             ")"}]}]}], "Out[83]="}, {"Output", "1", "Out[84]="}}|>, 
   <|"Code" -> "H = J ss", "Reset" -> False, "InLabel" -> "In[85]:=", 
    "Cells" -> {{"Output", RowBox[{"J", " ", 
         RowBox[{"(", RowBox[{RowBox[{FractionBox["1", "4"], " ", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                     StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                     StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "-", 
             RowBox[{FractionBox["1", "4"], " ", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {FractionBox["1", "2"]}], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftAngleBracket]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", 
                       "2"]}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}]}], "+", RowBox[{FractionBox["1", "2"], " ", 
               RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                      {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                          RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                          RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[StyleBox[
                   TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {FractionBox["1", "2"]}], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftAngleBracket]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ], RowBox[{RowBox[{"-", 
                        FractionBox["1", "2"]}]}], TagBox[StyleBox[
                      "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm]}]}], "+", 
             RowBox[{FractionBox["1", "2"], " ", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                     StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {FractionBox["1", "2"]}], TagBox[StyleBox[
                      "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm]}]}], "-", 
             RowBox[{FractionBox["1", "4"], " ", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                     StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                     StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}]}], "+", 
             RowBox[{FractionBox["1", "4"], " ", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {FractionBox["1", "2"]}], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftAngleBracket]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", 
                       "2"]}], TagBox[StyleBox["\"\[RightBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}]}]}], ")"}]}], "Out[85]="}}|>, 
   <|"Code" -> 
     "b1 = baza[[2, 2, 1]]\nc1 = conj[b1]\nnc[c1, H, b1] // Simplify\nvev[%]"\
, "Reset" -> False, "InLabel" -> "In[86]:=", 
    "Cells" -> {{"Output", RowBox[
        {FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                     RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[
                       0, 0, 1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                 FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                  FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                {FractionBox["1", "2"]}], TagBox[StyleBox[
                 "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                   0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                    0]] & ]}], DisplayForm]}], SqrtBox["2"]], "-", 
         FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                     RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                       1, 0, 0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                 FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                  FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                   0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                    0]] & ]}], DisplayForm]}], SqrtBox["2"]]}], "Out[86]="}, 
      {"Output", RowBox[{FractionBox[RowBox[
           {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                    "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                "\"\""}, "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
              ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
             DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
              RGBColor[0, 1, 0]], TagBox[RowBox[{TagBox[StyleBox[
                 "\"\[LeftAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                   0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 0]] & ], 
               RowBox[{FractionBox["1", "2"]}], TagBox[StyleBox[
                 "\"\[RightBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                   0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                    0]] & ]}], DisplayForm]}], SqrtBox["2"]], "-", 
         FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                     RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                       1, 0, 0]] & ]}], "\"\""}, "Subsuperscript", 
               SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
              ScriptBaselineShifts -> {1, 1}], DisplayForm], 
            StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
            TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
                 FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                  FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
                  RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[1, 0.5, 0]] & ]}], DisplayForm]}], 
          SqrtBox["2"]]}], "Out[87]="}, {"Output", 
       RowBox[{FractionBox["3", "4"], " ", "J", " ", 
         RowBox[{"(", RowBox[{RowBox[{"-", "1"}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                    {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"b", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}], "+", RowBox[{TagBox[StyleBox[TemplateBox[
                  {"b", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                    {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"b", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                       "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                      StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], ")"}]}], 
       "Out[88]="}, {"Output", RowBox[{"-", FractionBox[
          RowBox[{"3", " ", "J"}], "4"]}], "Out[89]="}}|>, 
   <|"Code" -> 
     "b1 = baza[[3, 2, 1]]\nc1 = conj[b1]\nnc[c1, H, b1] // Simplify\nvev[%]"\
, "Reset" -> False, "InLabel" -> "In[90]:=", 
    "Cells" -> {{"Output", RowBox[
        {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                 "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
             "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
             SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm]}], "Out[90]="}, 
      {"Output", RowBox[{TagBox[StyleBox[TemplateBox[
            {"b", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ]}], "\"\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftAngleBracket]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
            TagBox[StyleBox["\"\[RightBracketingBar]\"", FontColor -> 
               RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                 0.5, 0]] & ]}], DisplayForm]}], "Out[91]="}, 
      {"Output", RowBox[{RowBox[{"-", FractionBox["1", "4"]}], " ", "J", " ", 
         RowBox[{"(", RowBox[{RowBox[{"-", "1"}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                    {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"b", RowBox[{TagBox[StyleBox["\"\[DownArrow]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ]}], "\"\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm]}], "+", RowBox[{TagBox[StyleBox[TemplateBox[
                  {"b", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "+", 
             RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                    {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> 
                        RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 0, 1]] & ]}], "\"\[Dagger]\""}, 
                  "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"b", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                       FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                       "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                      StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm], StyleBox[
                "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], TagBox[
                StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                       "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                      StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                   "\"\""}, "Subsuperscript", SyntaxForm -> 
                   SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], ")"}]}], 
       "Out[92]="}, {"Output", FractionBox["J", "4"], "Out[93]="}}|>, 
   <|"Code" -> "sb = baza[[4, 2]]\nmatrixrepresentationop[H, sb, sb]", 
    "Reset" -> False, "InLabel" -> "In[94]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{TagBox[StyleBox[TemplateBox[{"b", RowBox[
                {TagBox[StyleBox["\"\[DownArrow]\"", FontColor -> RGBColor[0, 
                     0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                      1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
              SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                   "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                  StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
               "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
               SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                  RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
              TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                 RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                   0.5, 0]] & ]}], DisplayForm]}], "}"}], "Out[94]="}, 
      {"Output", RowBox[{"{", RowBox[{"{", "0", "}"}], "}"}], "Out[95]="}}|>, 
   <|"Code" -> "x = nc[a[CR, UP], ket[1/2]]\nap[x, v]", "Reset" -> False, 
    "InLabel" -> "In[96]:=", "Cells" -> 
     {{"Output", RowBox[{TagBox[StyleBox[TemplateBox[
            {"a", RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
            SyntaxForm -> SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
              FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
            TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                 0]] & ]}], DisplayForm]}], "Out[96]="}, 
      {"Output", TagBox[RowBox[{TagBox[StyleBox[
            "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 1, 
              0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
          TagBox[StyleBox["\"\[FilledRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
             RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
               0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
            FontColor -> RGBColor[0, 0, 1]], 
           StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
          TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
               FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                 RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
             TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                  0.5, 0]] & ]}], DisplayForm], 
          TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
             RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
               0]] & ]}], DisplayForm], "Out[97]="}}|>, 
   <|"Code" -> "MatrixForm[baza]\nMatrixForm[bazavc = Map[{#[[1]], ap[#[[2]], \
v]} &, baza]]", "Reset" -> False, "InLabel" -> "In[98]:=", 
    "Cells" -> {{"Output", TagBox[RowBox[{"(", "\[NoBreak]", 
          GridBox[{{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                 FractionBox["1", "2"]}], "}"}], RowBox[{"{", TagBox[
                RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                    FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                   {FractionBox["1", "2"]}], TagBox[StyleBox[
                    "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                      0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                       0]] & ]}], DisplayForm], "}"}]}, 
            {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
             RowBox[{"{", RowBox[{FractionBox[RowBox[{TagBox[StyleBox[
                      TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                          "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 
                          1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 
                          1]] & ]}], "\"\[Dagger]\""}, "Subsuperscript", 
                       SyntaxForm -> SubsuperscriptBox], 
                      ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                       {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                     FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                      {TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                         FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                        {FractionBox["1", "2"]}], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm]}], SqrtBox["2"]], "-", 
                 FractionBox[RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                        RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", 
                          FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0, 0]] & ]}], 
                        "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                        SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                      ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                    StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                    TagBox[RowBox[{TagBox[StyleBox[
                         "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ], RowBox[{RowBox[{"-", FractionBox["1", 
                          "2"]}]}], TagBox[StyleBox[
                         "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                          0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm]}], SqrtBox["2"]]}], 
               "}"}]}, {RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
             RowBox[{"{", RowBox[{TagBox[StyleBox[TemplateBox[{"b", 
                     RowBox[{TagBox[StyleBox["\"\[UpArrow]\"", FontColor -> 
                          RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0, 0]] & ]}], "\"\[Dagger]\""}, 
                    "Subsuperscript", SyntaxForm -> SubsuperscriptBox], 
                   ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> 
                    {1, 1}], DisplayForm], StyleBox["\[CenterDot]", 
                  FontColor -> RGBColor[0, 1, 0]], TagBox[RowBox[
                   {TagBox[StyleBox["\"\[LeftBracketingBar]\"", FontColor -> 
                       RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                        RGBColor[1, 0.5, 0]] & ], RowBox[{FractionBox["1", 
                       "2"]}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ]}], 
                  DisplayForm]}], "}"}]}, {RowBox[{"{", RowBox[{"1", ",", 
                 FractionBox["1", "2"]}], "}"}], RowBox[{"{", RowBox[
                {TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[DownArrow]\"", FontColor -> RGBColor[0, 0, 1]], 
                        StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[StyleBox[TemplateBox[{"b", RowBox[{TagBox[StyleBox[
                         "\"\[UpArrow]\"", FontColor -> RGBColor[1, 0, 0]], 
                        StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ]}], 
                     "\"\[Dagger]\""}, "Subsuperscript", SyntaxForm -> 
                     SubsuperscriptBox], ScriptSizeMultipliers -> 1, 
                   ScriptBaselineShifts -> {1, 1}], DisplayForm], 
                 StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
                 TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                      FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                       FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                     {FractionBox["1", "2"]}], TagBox[StyleBox[
                      "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                        0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                         0]] & ]}], DisplayForm]}], "}"}]}}, 
           RowSpacings -> 1, ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[98]//MatrixForm="}, {"Output", 
       TagBox[RowBox[{"(", "\[NoBreak]", GridBox[
           {{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox["1", 
                  "2"]}], "}"}], RowBox[{"{", TagBox[RowBox[
                 {TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                    FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                    "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 0]], 
                   StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ], 
                  TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                     RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[
                       0, 0, 1]] & ], TagBox[StyleBox[
                    "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 0]], 
                   StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ], 
                  TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                     RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> RGBColor[
                       0, 0, 1]] & ], TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 
                         0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ], RowBox[{FractionBox["1", "2"]}], 
                     TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                        RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
                  TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                     RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[
                       0, 1, 0]] & ]}], DisplayForm], "}"}]}, 
            {RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
             RowBox[{"{", RowBox[{FractionBox[TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                      RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                          FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                         {FractionBox["1", "2"]}], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm], SqrtBox["2"]], "-", 
                 FractionBox[TagBox[RowBox[{TagBox[StyleBox[
                       "\"\[LeftDoubleBracketingBar]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                      RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                          FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                         {RowBox[{"-", FractionBox["1", "2"]}]}], TagBox[
                         StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                          RGBColor[1, 0.5, 0]], StyleForm[#1, FontColor -> 
                          RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
                     TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                        RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                         RGBColor[0, 1, 0]] & ]}], DisplayForm], SqrtBox[
                   "2"]]}], "}"}]}, {RowBox[{"{", RowBox[{"0", ",", "1"}], 
               "}"}], RowBox[{"{", TagBox[RowBox[{TagBox[StyleBox[
                    "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[
                      0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                       0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                    FontColor -> RGBColor[1, 0, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0, 0]] & ], TagBox[StyleBox[
                    "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 1]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
                  TagBox[StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                     RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[
                       1, 0, 0]] & ], TagBox[StyleBox[
                    "\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 1]], 
                   StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
                  TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                       FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                      {FractionBox["1", "2"]}], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 
                         0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm], TagBox[StyleBox[
                    "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 
                      0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                       0]] & ]}], DisplayForm], "}"}]}, 
            {RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], "}"}], 
             RowBox[{"{", InterpretationBox[RowBox[{"\"-\"", TagBox[
                   RowBox[{TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                       FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                       "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                       "\"\[FilledRectangle]\"", FontColor -> RGBColor[1, 0, 
                         0]], StyleForm[#1, FontColor -> RGBColor[1, 0, 
                          0]] & ], TagBox[StyleBox["\"\[FilledRectangle]\"", 
                       FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, 
                        FontColor -> RGBColor[0, 0, 1]] & ], TagBox[
                      RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                          FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                          FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                         {FractionBox["1", "2"]}], TagBox[StyleBox[
                          "\"\[RightAngleBracket]\"", FontColor -> RGBColor[
                          1, 0.5, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                          0.5, 0]] & ]}], DisplayForm], TagBox[StyleBox[
                       "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 
                         1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 
                          0]] & ]}], DisplayForm]}], -Sneg`vc[0, 0, 1, 1, 
                  Sneg`ket[1/2]]], "}"}]}}, RowSpacings -> 1, 
           ColumnSpacings -> 1, RowAlignments -> Baseline, 
           ColumnAlignments -> Center], "\[NoBreak]", ")"}], 
        Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[99]//MatrixForm="}}|>, 
   <|"Code" -> "sb = bazavc[[2, 2]]\nmatrixrepresentationvc[H, sb]", 
    "Reset" -> False, "InLabel" -> "In[100]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{FractionBox[TagBox[RowBox[{TagBox[StyleBox[
                 "\"\[LeftDoubleBracketingBar]\"", FontColor -> RGBColor[0, 
                   1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ], 
               TagBox[StyleBox["\"\[EmptyRectangle]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                 FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                   RGBColor[0, 0, 1]] & ], TagBox[StyleBox[
                 "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                StyleBox["\"\[FilledRectangle]\"", FontColor -> RGBColor[0, 
                   0, 1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
               TagBox[RowBox[{TagBox[StyleBox["\"\[LeftBracketingBar]\"", 
                    FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0.5, 0]] & ], RowBox[
                   {FractionBox["1", "2"]}], TagBox[StyleBox[
                    "\"\[RightAngleBracket]\"", FontColor -> RGBColor[1, 0.5, 
                      0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                       0]] & ]}], DisplayForm], TagBox[StyleBox[
                 "\"\[RightAngleBracket]\"", FontColor -> RGBColor[0, 1, 0]], 
                StyleForm[#1, FontColor -> RGBColor[0, 1, 0]] & ]}], 
             DisplayForm], SqrtBox["2"]], "-", FractionBox[
            TagBox[RowBox[{TagBox[StyleBox["\"\[LeftDoubleBracketingBar]\"", 
                 FontColor -> RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> 
                   RGBColor[0, 1, 0]] & ], TagBox[StyleBox[
                 "\"\[EmptyRectangle]\"", FontColor -> RGBColor[1, 0, 0]], 
                StyleForm[#1, FontColor -> RGBColor[1, 0, 0]] & ], TagBox[
                StyleBox["\"\[EmptyRectangle]\"", FontColor -> RGBColor[0, 0, 
                   1]], StyleForm[#1, FontColor -> RGBColor[0, 0, 1]] & ], 
               TagBox[StyleBox["\"\[FilledRectangle]\"", FontColor -> 
                  RGBColor[1, 0, 0]], StyleForm[#1, FontColor -> RGBColor[1, 
                    0, 0]] & ], TagBox[StyleBox["\"\[EmptyRectangle]\"", 
                 FontColor -> RGBColor[0, 0, 1]], StyleForm[#1, FontColor -> 
                   RGBColor[0, 0, 1]] & ], TagBox[RowBox[{TagBox[StyleBox[
                    "\"\[LeftBracketingBar]\"", FontColor -> RGBColor[1, 0.5, 
                      0]], StyleForm[#1, FontColor -> RGBColor[1, 0.5, 
                       0]] & ], RowBox[{RowBox[{"-", FractionBox["1", 
                       "2"]}]}], TagBox[StyleBox["\"\[RightAngleBracket]\"", 
                    FontColor -> RGBColor[1, 0.5, 0]], StyleForm[#1, 
                     FontColor -> RGBColor[1, 0.5, 0]] & ]}], DisplayForm], 
               TagBox[StyleBox["\"\[RightAngleBracket]\"", FontColor -> 
                  RGBColor[0, 1, 0]], StyleForm[#1, FontColor -> RGBColor[0, 
                    1, 0]] & ]}], DisplayForm], SqrtBox["2"]]}], "}"}], 
       "Out[100]="}, {"Output", RowBox[
        {"{", RowBox[{"{", RowBox[{"-", FractionBox[RowBox[{"3", " ", "J"}], 
              "4"]}], "}"}], "}"}], "Out[101]="}}|>}|>
