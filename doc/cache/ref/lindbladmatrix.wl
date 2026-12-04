<|"Source" -> "lindbladmatrix.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegspinlessfermionoperators[f];\nsnegrealconstan\
ts[e, gin, gout];\nlv = lindbladmatrix[e number[f[]], {{gin, f[CR]}, {gout, \
f[AN]}}, {f[]}];\nlv // Normal // MatrixForm", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> 
     {{"Output", TagBox[RowBox[{"(", "\[NoBreak]", 
          GridBox[{{RowBox[{"-", "gin"}], "0", "0", "gout"}, 
            {"0", RowBox[{RowBox[{"\[ImaginaryI]", " ", "e"}], "-", 
               FractionBox["gin", "2"], "-", FractionBox["gout", "2"]}], "0", 
             "0"}, {"0", "0", RowBox[{RowBox[{RowBox[{"-", "\[ImaginaryI]"}], 
                 " ", "e"}], "-", FractionBox["gin", "2"], "-", FractionBox[
                "gout", "2"]}], "0"}, {"gin", "0", "0", 
             RowBox[{"-", "gout"}]}}, RowSpacings -> 1, ColumnSpacings -> 1, 
           RowAlignments -> Baseline, ColumnAlignments -> Center], 
          "\[NoBreak]", ")"}], Function[BoxForm`e$, MatrixForm[BoxForm`e$]]], 
       "Out[4]//MatrixForm="}}|>, 
   <|"Code" -> "rho = ArrayReshape[First[NullSpace[Normal[lv]]], {2, \
2}];\nSimplify[rho/Tr[rho]]", "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{FractionBox["gout", 
                RowBox[{"gin", "+", "gout"}]], ",", "0"}], "}"}], ",", 
           RowBox[{"{", RowBox[{"0", ",", FractionBox["gin", RowBox[
                 {"gin", "+", "gout"}]]}], "}"}]}], "}"}], "Out[6]="}}|>, 
   <|"Code" -> "h = PauliMatrix[1]/2;\nlv = lindbladmatrix[h, {{1, {{0, 0}, \
{1, 0}}}}];\nEigenvalues[N[Normal[lv]]] // Chop", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {RowBox[{RowBox[{"-", "0.7499999999999998`"}], "-", 
             RowBox[{"0.9682458365518543`", " ", "\[ImaginaryI]"}]}], ",", 
           RowBox[{RowBox[{"-", "0.7499999999999996`"}], "+", 
             RowBox[{"0.968245836551854`", " ", "\[ImaginaryI]"}]}], ",", 
           RowBox[{"-", "0.4999999999999999`"}], ",", "0"}], "}"}], 
       "Out[3]="}}|>, <|"Code" -> "snegspinlessfermionoperators[f];\nh = \
-hop[f[1], f[2]] + 2 nc[number[f[1]], number[f[2]]];\njumps = {{1/2, f[CR, \
1]}, {1/2, f[AN, 2]}};\nlv = lindbladmatrix[h, jumps, {f[1], f[2]}];\nrho = \
ArrayReshape[First[NullSpace[Normal[lv]]], {4, 4}];\np = \
Diagonal[rho/Tr[rho]]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{FractionBox["4", "17"], ",", 
           FractionBox["4", "17"], ",", FractionBox["5", "17"], ",", 
           FractionBox["4", "17"]}], "}"}], "Out[6]="}}|>, 
   <|"Code" -> "{1 - (p[[3]] + p[[4]]), p[[2]] + p[[4]]}/2", 
    "Reset" -> False, "InLabel" -> "In[7]:=", 
    "Cells" -> {{"Output", RowBox[{"{", RowBox[{FractionBox["4", "17"], ",", 
           FractionBox["4", "17"]}], "}"}], "Out[7]="}}|>, 
   <|"Code" -> "snegfermionoperators[c];\nlv = lindbladmatrix[hubbard[c[]], \
{{1, c[AN, UP]}, {2, c[AN, DO]}}, {c[]}];\nUnion[Flatten[IdentityMatrix[4]] . \
Normal[lv]]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{"{", "0", "}"}], "Out[3]="}}|>, 
   <|"Code" -> 
     "snegbosonoperators[a];\nlindbladmatrix[number[a[]], {{1, a[AN]}}, \
{a[]}]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Message", "lindbladmatrix::mode: Only fermion modes are \
supported in the operator form; a[] is not a fermion mode. Use \
lindbladmatrix[h, jumps] with matrices."}, {"Output", "$Failed", 
       "Out[2]="}}|>}|>
