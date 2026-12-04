<|"Source" -> "parafermions.md", "SnegVersion" -> "2.2.1", 
 "Results" -> 
  {<|"Code" -> "paraQ[op_ /; IntegerQ[paraN[op]]] := True;\nparaQ[_] = \
False;", "Reset" -> True, "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "snegOrderedQ[x1 : op_[___], x2 : op_[___]] /; paraQ[op] := \
OrderedQ[{x1, x2}];\nnc[a___, x1 : op_[k1__], x2 : op_[k2__], b___] /; \
(paraQ[op] && ! snegOrderedQ[x1, x2]) :=\n  Exp[-2 Pi I/paraN[op]] nc[a, x2, \
x1, b];\nnc[a___, x : Longest[(w : op_[c___]) ..], b___] /; paraQ[op] && \
Length[{x}] >= paraN[op] :=\n  nc[a, pow[w, Length[{x}] - paraN[op]], b];", 
    "Reset" -> False, "InLabel" -> "In[3]:=", "Cells" -> {}|>, 
   <|"Code" -> "paraN[a] = 3;\nnc[a[1], a[2]]\nnc[a[2], a[1]]", 
    "Reset" -> False, "InLabel" -> "In[6]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"a", "[", "1", "]"}], 
         StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
         RowBox[{"a", "[", "2", "]"}]}], "Out[7]="}, 
      {"Output", RowBox[{SuperscriptBox["\[ExponentialE]", 
          RowBox[{"-", FractionBox[RowBox[{"2", " ", "\[ImaginaryI]", " ", 
               "\[Pi]"}], "3"]}]], " ", RowBox[{RowBox[{"a", "[", "1", "]"}], 
           StyleBox["\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
           RowBox[{"a", "[", "2", "]"}]}]}], "Out[8]="}}|>, 
   <|"Code" -> "Table[pow[a[1], n], {n, 0, 6}]", "Reset" -> False, 
    "InLabel" -> "In[9]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[{"1", ",", RowBox[{"a", "[", "1", "]"}], 
           ",", RowBox[{RowBox[{"a", "[", "1", "]"}], StyleBox[
              "\[CenterDot]", FontColor -> RGBColor[0, 1, 0]], 
             RowBox[{"a", "[", "1", "]"}]}], ",", "1", ",", 
           RowBox[{"a", "[", "1", "]"}], ",", RowBox[
            {RowBox[{"a", "[", "1", "]"}], StyleBox["\[CenterDot]", 
              FontColor -> RGBColor[0, 1, 0]], RowBox[{"a", "[", "1", 
               "]"}]}], ",", "1"}], "}"}], "Out[9]="}}|>, 
   <|"Code" -> "{nc[a[1], a[1], a[1], a[2]], nc[a[2], a[1], a[1], a[1]]}", 
    "Reset" -> False, "InLabel" -> "In[10]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{RowBox[{"a", "[", "2", "]"}], 
           ",", RowBox[{"a", "[", "2", "]"}]}], "}"}], "Out[10]="}}|>, 
   <|"Code" -> 
     "paraN[m] = 2;\n{nc[m[2], m[1]] + nc[m[1], m[2]], nc[m[1], m[1]]}", 
    "Reset" -> False, "InLabel" -> "In[11]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
       "Out[12]="}}|>}|>
