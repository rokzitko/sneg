<|"Source" -> "makeallmatricesbzvc.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegfermionoperators[d];\nbz = \
qszbasisvc[{d[]}];\nmakeallmatricesbzvc[d[CR, UP], bz]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"0", ",", FractionBox["1", "2"]}], "}"}], ",", 
                   RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", "0"}], 
                     "}"}]}], "}"}], ",", RowBox[{"{", RowBox[{"{", "1", 
                   "}"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                      {"1", ",", "0"}], "}"}], ",", RowBox[{"{", RowBox[
                      {"0", ",", RowBox[{"-", FractionBox["1", "2"]}]}], 
                     "}"}]}], "}"}], ",", RowBox[{"{", RowBox[{"{", "1", 
                   "}"}], "}"}]}], "}"}]}], "}"}], "Out[3]="}}|>, 
   <|"Code" -> "snegfermionoperators[c];\nsnegrealconstants[t];\nbz = \
qszbasisvc[{c[1], c[2]}];\nMap[{First[First[#]], Last[#]} &, \
makeallmatricesbzvc[-t hop[c[1], c[2]], bz]] == \
DeleteCases[makematricesbzvc[-t hop[c[1], c[2]], bz], {_, {{0}}}]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", "True", "Out[4]="}}|>, 
   <|"Code" -> "First /@ makeallmatricesbzvc[spinplus[c[1]], bz]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"-", "1"}], ",", FractionBox["1", "2"]}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], 
                 "}"}], ",", RowBox[{"{", RowBox[{"0", ",", RowBox[
                    {"-", "1"}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "1"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                   FractionBox["1", "2"]}], "}"}], ",", RowBox[
                {"{", RowBox[{"1", ",", RowBox[{"-", FractionBox["1", 
                      "2"]}]}], "}"}]}], "}"}]}], "}"}], "Out[1]="}}|>, 
   <|"Code" -> "snegfermionoperators[c];\nbz = qszbasisvc[{c[1], c[2]}];\nH = \
-hop[c[1], c[2]] + 2 Total[isozsq[{c[1], c[2]}]];\neig = \
Association[Map[Function[block, With[{es = Eigensystem[Last[block]]},\n  \
First[block] -> {First[es], Normalize /@ Last[es]}]], makematricesbzvc[H, \
bz]]];\n{vals, vecs} = eig[{0, 0}];\nE0 = Min[vals]; gs = Extract[vecs, \
FirstPosition[vals, E0]];\nE0", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[{RowBox[{"-", "2"}], " ", 
         RowBox[{"(", RowBox[{RowBox[{"-", "1"}], "+", SqrtBox["2"]}], 
           ")"}]}], "Out[7]="}}|>, <|"Code" -> "cdag = Association[Rule @@@ \
makeallmatricesbzvc[c[CR, 1, UP], bz]];\ncann = Association[Rule @@@ \
makeallmatricesbzvc[c[AN, 1, UP], bz]];\nKeys[cdag]", "Reset" -> False, 
    "InLabel" -> "In[8]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[
          {RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                   FractionBox["1", "2"]}], "}"}], ",", RowBox[
                {"{", RowBox[{RowBox[{"-", "2"}], ",", "0"}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], 
                 "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                   RowBox[{"-", FractionBox["1", "2"]}]}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "1"}], 
                 "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", 
                   FractionBox["1", "2"]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", RowBox[
                    {"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{"0", ",", RowBox[{"-", "1"}]}], "}"}]}], "}"}], 
           ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                   FractionBox["1", "2"]}], "}"}], ",", RowBox[
                {"{", RowBox[{"0", ",", "0"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"1", ",", RowBox[{"-", FractionBox[
                      "1", "2"]}]}], "}"}]}], "}"}]}], "}"}], "Out[10]="}}|>, 
   <|"Code" -> "add = FullSimplify[Transpose[{eig[{1, 1/2}][[1]] - E0,\n  \
Abs[Conjugate[eig[{1, 1/2}][[2]]] . cdag[{{1, 1/2}, {0, 0}}] . gs]^2}]]", 
    "Reset" -> False, "InLabel" -> "In[11]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"1", "+", RowBox[
                  {"2", " ", SqrtBox["2"]}]}], ",", FractionBox["1", 
                RowBox[{"8", "+", RowBox[{"4", " ", SqrtBox["2"]}]}]]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{RowBox[{"-", "1"}], 
                 "+", RowBox[{"2", " ", SqrtBox["2"]}]}], ",", RowBox[
                {FractionBox["1", "8"], " ", RowBox[{"(", RowBox[{"2", "+", 
                     SqrtBox["2"]}], ")"}]}]}], "}"}]}], "}"}], 
       "Out[11]="}}|>, <|"Code" -> "rem = FullSimplify[Transpose[{E0 - \
eig[{-1, -1/2}][[1]],\n  Abs[Conjugate[eig[{-1, -1/2}][[2]]] . cann[{{-1, \
-1/2}, {0, 0}}] . gs]^2}]]", "Reset" -> False, "InLabel" -> "In[12]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{RowBox[{"-", "1"}], "-", 
                 RowBox[{"2", " ", SqrtBox["2"]}]}], ",", FractionBox["1", 
                RowBox[{"8", "+", RowBox[{"4", " ", SqrtBox["2"]}]}]]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"1", "-", 
                 RowBox[{"2", " ", SqrtBox["2"]}]}], ",", RowBox[
                {FractionBox["1", "8"], " ", RowBox[{"(", RowBox[{"2", "+", 
                     SqrtBox["2"]}], ")"}]}]}], "}"}]}], "}"}], 
       "Out[12]="}}|>, <|"Code" -> "poles = Sqrt[4 + 4] + {-1, \
1};\nFullSimplify[{Total[Join[add, rem][[All, 2]]] == 1,\n  SortBy[add, \
N[First[#]] &] == SortBy[{-#[[1]], #[[2]]} & /@ rem, N[First[#]] &],\n  \
Sort[add[[All, 1]], Less] == poles}]", "Reset" -> False, 
    "InLabel" -> "In[13]:=", "Cells" -> 
     {{"Output", RowBox[{"{", RowBox[{"True", ",", "True", ",", "True"}], 
         "}"}], "Out[14]="}}|>, <|"Code" -> "snegfermionoperators[c];\nbz = \
qszbasisvc[{c[1], c[2]}];\na = makeallmatricesbzvc[c[CR, 1, DO], bz];\nb = \
makeallmatricesbzvc[c[AN, 1, DO], bz];\nSort[{Reverse[First[#]], \
ConjugateTranspose[Last[#]]} & /@ a] == Sort[b]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {{"Output", "True", "Out[5]="}}|>, 
   <|"Code" -> "snegfermionoperators[c];\nFirst /@ makeallmatricesbzvc[c[CR, \
1, DO], qsbasisvc[{c[1], c[2]}]]", "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", 
                   "0"}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"-", "1"}], ",", FractionBox["1", "2"]}], "}"}]}], 
             "}"}], ",", RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", 
                   FractionBox["1", "2"]}], "}"}], ",", RowBox[
                {"{", RowBox[{"0", ",", "1"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], 
                 "}"}]}], "}"}]}], "}"}], "Out[2]="}}|>, 
   <|"Code" -> 
     "First /@ makeallmatricesbzvc[c[CR, 1, DO], qszbasisvc[{c[1], c[2]}]]", 
    "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", RowBox[
        {"{", RowBox[{RowBox[{"{", RowBox[{RowBox[{"{", RowBox[
                  {RowBox[{"-", "1"}], ",", RowBox[{"-", FractionBox["1", 
                      "2"]}]}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"-", "2"}], ",", "0"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", RowBox[
                    {"-", "1"}]}], "}"}], ",", RowBox[{"{", RowBox[
                  {RowBox[{"-", "1"}], ",", RowBox[{"-", FractionBox["1", 
                      "2"]}]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"0", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", FractionBox[
                    "1", "2"]}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", RowBox[
                    {"-", FractionBox["1", "2"]}]}], "}"}], ",", RowBox[
                {"{", RowBox[{"0", ",", "0"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"1", ",", FractionBox[
                    "1", "2"]}], "}"}], ",", RowBox[{"{", RowBox[{"0", ",", 
                   "1"}], "}"}]}], "}"}], ",", 
           RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{"2", ",", "0"}], "}"}], 
               ",", RowBox[{"{", RowBox[{"1", ",", FractionBox["1", "2"]}], 
                 "}"}]}], "}"}]}], "}"}], "Out[3]="}}|>}|>
