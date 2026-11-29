<|"Source" -> "SimplifyKD.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "{SimplifyKD[UnitStep[k] + UnitStep[-k]], \
SimplifyKD[1 - UnitStep[-k]], SimplifyKD[KroneckerDelta[a, b]^2]}", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{"1", ",", 
           RowBox[{"UnitStep", "[", "k", "]"}], ",", TemplateBox[
            {RowBox[{"a", ",", "b"}]}, "KroneckerDeltaSeq"]}], "}"}], 
       "Out[1]="}}|>, 
   <|"Code" -> "SimplifyKD[KroneckerDelta[k, l] UnitStep[k] UnitStep[-l]]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", "0", "Out[1]="}}|>, 
   <|"Code" -> "Simplify[KroneckerDelta[k, l] UnitStep[k] UnitStep[-l]]", 
    "Reset" -> False, "InLabel" -> "In[2]:=", 
    "Cells" -> {{"Output", RowBox[{TemplateBox[{RowBox[{"k", ",", "l"}]}, 
          "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", "k", "]"}], 
         " ", RowBox[{"UnitStep", "[", RowBox[{"-", "l"}], "]"}]}], 
       "Out[2]="}}|>, <|"Code" -> "snegfermionoperators[cs];\nordering[cs] = \
SEA;\nsnegfreeindexes[k, l];\nvev[nc[cs[AN, k, UP], cs[CR, k, UP]]]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"1", "-", RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k"}], "]"}]}], "Out[4]="}}|>, 
   <|"Code" -> "SimplifyKD[%]", "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", RowBox[{"UnitStep", "[", "k", "]"}], 
       "Out[5]="}}|>, <|"Code" -> "snegfermionoperators[cs];\nordering[cs] = \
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
   <|"Code" -> "SimplifyKD[v]", "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"UnitStep", "[", 
           RowBox[{"-", "k"}], "]"}], " ", 
         RowBox[{"(", RowBox[{RowBox[{"UnitStep", "[", RowBox[{"-", "l"}], 
               "]"}], "+", RowBox[{TemplateBox[{RowBox[{"k", ",", "l"}]}, 
                "KroneckerDeltaSeq"], " ", RowBox[{"UnitStep", "[", "l", 
                 "]"}]}]}], ")"}]}], "Out[5]="}}|>, 
   <|"Code" -> "SimplifyKD[{KroneckerDelta[a, b]^-1, UnitStep[k]^-1}]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{FractionBox["1", TemplateBox[{RowBox[{"a", ",", "b"}]}, 
             "KroneckerDeltaSeq"]], ",", FractionBox["1", 
            RowBox[{"UnitStep", "[", "k", "]"}]]}], "}"}], "Out[1]="}}|>, 
   <|"Code" -> "snegfermionoperators[cs];\nordering[cs] = \
SEA;\nsnegfreeindexes[k, l];\nv = vevwick[nc[cs[CR, k, UP], cs[AN, k, UP], \
cs[CR, l, UP], cs[AN, l, UP]]];\n{SimplifyKD[v], FullSimplifyKD[v]}", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{RowBox[{"UnitStep", "[", RowBox[{"-", "k"}], 
               "]"}], " ", RowBox[{"(", RowBox[{RowBox[{"UnitStep", "[", 
                   RowBox[{"-", "l"}], "]"}], "+", RowBox[{TemplateBox[
                    {RowBox[{"k", ",", "l"}]}, "KroneckerDeltaSeq"], " ", 
                   RowBox[{"UnitStep", "[", "l", "]"}]}]}], ")"}]}], ",", 
           RowBox[{"UnitStep", "[", RowBox[{RowBox[{"-", "k"}], ",", RowBox[
                {"-", "l"}]}], "]"}]}], "}"}], "Out[5]="}}|>}|>
