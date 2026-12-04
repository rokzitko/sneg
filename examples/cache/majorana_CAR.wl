<|"Source" -> "majorana_CAR.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegmajoranaoperators[w1, w2];\nnc[w1, \
w1]\nanticommutator[w1, w1]\nnc[w1, w2]\nnc[w2, w1]\nanticommutator[w1, w2]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", FractionBox["1", "2"], "Out[2]="}, 
      {"Output", "1", "Out[3]="}, {"Output", 
       RowBox[{"w1", StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], "w2"}], "Out[4]="}, 
      {"Output", RowBox[{"-", RowBox[{"(", RowBox[
            {"w1", StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             "w2"}], ")"}]}], "Out[5]="}, {"Output", "0", "Out[6]="}}|>, 
   <|"Code" -> "snegmajoranaoperators[w];\nsnegfreeindexes[j1, j2, q1, \
q2];\nnc[w[q1], w[q1]]\nanticommutator[w[q1], w[q1]]\nnc[w[q1], \
w[q2]]\nnc[w[q2], w[q1]]\nanticommutator[w[q1], w[q2]]", "Reset" -> False, 
    "InLabel" -> "In[7]:=", "Cells" -> {{"Output", FractionBox["1", "2"], 
       "Out[9]="}, {"Output", "1", "Out[10]="}, 
      {"Output", RowBox[{RowBox[{"w", "[", "q1", "]"}], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         RowBox[{"w", "[", "q2", "]"}]}], "Out[11]="}, 
      {"Output", RowBox[{TemplateBox[{RowBox[{"q1", ",", "q2"}]}, 
          "KroneckerDeltaSeq"], "-", RowBox[{RowBox[{"w", "[", "q1", "]"}], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           RowBox[{"w", "[", "q2", "]"}]}]}], "Out[12]="}, 
      {"Output", TemplateBox[{RowBox[{"q1", ",", "q2"}]}, 
        "KroneckerDeltaSeq"], "Out[13]="}}|>}|>
