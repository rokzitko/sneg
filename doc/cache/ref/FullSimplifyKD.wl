<|"Source" -> "FullSimplifyKD.md", "SnegVersion" -> "2.2.1", 
 "Results" -> 
  {<|"Code" -> 
     "FullSimplifyKD[KroneckerDelta[i, j]^4 + UnitStep[k] + UnitStep[-k]]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"1", "+", TemplateBox[
          {RowBox[{"i", ",", "j"}]}, "KroneckerDeltaSeq"]}], "Out[1]="}}|>, 
   <|"Code" -> "snegfermionoperators[cs];\nordering[cs] = \
SEA;\nsnegfreeindexes[k, l];\nv = vevwick[nc[cs[CR, k, UP], cs[AN, k, UP], \
cs[CR, l, UP], cs[AN, l, UP]]]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {RowBox[{SuperscriptBox[TemplateBox[{RowBox[{"k", ",", "l"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k"}], "]"}]}], "+", 
         RowBox[{RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}], " ", 
           RowBox[{"UnitStep", "[", RowBox[{"-", "l"}], "]"}]}], "-", 
         RowBox[{SuperscriptBox[TemplateBox[{RowBox[{"k", ",", "l"}]}, 
             "KroneckerDeltaSeq"], "2"], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "k"}], "]"}], " ", RowBox[{"UnitStep", "[", 
             RowBox[{"-", "l"}], "]"}]}]}], "Out[4]="}}|>, 
   <|"Code" -> "FullSimplifyKD[v]", "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", RowBox[{"UnitStep", "[", 
         RowBox[{RowBox[{"-", "k"}], ",", RowBox[{"-", "l"}]}], "]"}], 
       "Out[5]="}}|>, <|"Code" -> "SimplifyKD[v]", "Reset" -> False, 
    "InLabel" -> "In[6]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], "]"}], 
         " ", RowBox[{"(", RowBox[{RowBox[{"UnitStep", "[", RowBox[
                {"-", "l"}], "]"}], "+", RowBox[{TemplateBox[
                {RowBox[{"k", ",", "l"}]}, "KroneckerDeltaSeq"], " ", RowBox[
                {"UnitStep", "[", "l", "]"}]}]}], ")"}]}], "Out[6]="}}|>}|>
