<|"Source" -> "sneg_two_phonon_modes.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "phononbasis[2] == {ket[0], ket[1], ket[2]}", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", "True", "Out[1]="}}|>, 
   <|"Code" -> "phononbasis[{2}] == {ket[0], ket[1], ket[2]}", 
    "Reset" -> False, "InLabel" -> "In[2]:=", 
    "Cells" -> {{"Output", "True", "Out[2]="}}|>, 
   <|"Code" -> "phononbasis[{2, 2}] == {ket[0, 0], ket[0, 1], ket[0, 2], \
ket[1, 0], \n  ket[1, 1], ket[1, 2], ket[2, 0], ket[2, 1], ket[2, 2]}", 
    "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", "True", "Out[3]="}}|>, 
   <|"Code" -> 
     "phononnumber[2] == nc[ket[1], bra[1]] + 2*nc[ket[2], bra[2]]", 
    "Reset" -> False, "InLabel" -> "In[4]:=", 
    "Cells" -> {{"Output", "True", "Out[4]="}}|>, 
   <|"Code" -> "Expand@ketbratensorproduct[phononnumber[3], phononnumber[4]] \
== \n nc[ket[1, 1], bra[1, 1]] + 2*nc[ket[1, 2], bra[1, 2]] + \n  3*nc[ket[1, \
3], bra[1, 3]] + 4*nc[ket[1, 4], bra[1, 4]] + \n  2*nc[ket[2, 1], bra[2, 1]] \
+ 4*nc[ket[2, 2], bra[2, 2]] + \n  6*nc[ket[2, 3], bra[2, 3]] + 8*nc[ket[2, \
4], bra[2, 4]] + \n  3*nc[ket[3, 1], bra[3, 1]] + 6*nc[ket[3, 2], bra[3, 2]] \
+ \n  9*nc[ket[3, 3], bra[3, 3]] + 12*nc[ket[3, 4], bra[3, 4]]", 
    "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", "True", "Out[5]="}}|>, 
   <|"Code" -> "phononid[3] == \n nc[ket[0], bra[0]] + nc[ket[1], bra[1]] + \
nc[ket[2], bra[2]] + \n  nc[ket[3], bra[3]]", "Reset" -> False, 
    "InLabel" -> "In[6]:=", "Cells" -> {{"Output", "True", "Out[6]="}}|>, 
   <|"Code" -> "Expand @ phononnumber[1, {2, 3}] == \n nc[ket[1, 0], bra[1, \
0]] + nc[ket[1, 1], bra[1, 1]] + \n  nc[ket[1, 2], bra[1, 2]] + nc[ket[1, 3], \
bra[1, 3]] + \n  2*nc[ket[2, 0], bra[2, 0]] + 2*nc[ket[2, 1], bra[2, 1]] + \n \
 2*nc[ket[2, 2], bra[2, 2]] + 2*nc[ket[2, 3], bra[2, 3]]", "Reset" -> False, 
    "InLabel" -> "In[7]:=", "Cells" -> {{"Output", "True", "Out[7]="}}|>, 
   <|"Code" -> "Expand @ phononnumber[2, {2, 3}] == \n nc[ket[0, 1], bra[0, \
1]] + 2*nc[ket[0, 2], bra[0, 2]] + \n  3*nc[ket[0, 3], bra[0, 3]] + nc[ket[1, \
1], bra[1, 1]] + \n  2*nc[ket[1, 2], bra[1, 2]] + 3*nc[ket[1, 3], bra[1, 3]] \
+ \n  nc[ket[2, 1], bra[2, 1]] + 2*nc[ket[2, 2], bra[2, 2]] + \n  3*nc[ket[2, \
3], bra[2, 3]]", "Reset" -> False, "InLabel" -> "In[8]:=", 
    "Cells" -> {{"Output", "True", "Out[8]="}}|>, 
   <|"Code" -> "phononplus[3] == \n nc[ket[1], bra[0]] + Sqrt[2]*nc[ket[2], \
bra[1]] + \n  Sqrt[3]*nc[ket[3], bra[2]]", "Reset" -> False, 
    "InLabel" -> "In[9]:=", "Cells" -> {{"Output", "True", "Out[9]="}}|>, 
   <|"Code" -> "phononplus[2, {2, 3}] == \n nc[ket[0, 1], bra[0, 0]] + \
Sqrt[2]*nc[ket[0, 2], bra[0, 1]] + \n  Sqrt[3]*nc[ket[0, 3], bra[0, 2]] + \
nc[ket[1, 1], bra[1, 0]] + \n  Sqrt[2]*nc[ket[1, 2], bra[1, 1]] + \n  \
Sqrt[3]*nc[ket[1, 3], bra[1, 2]] + nc[ket[2, 1], bra[2, 0]] + \n  \
Sqrt[2]*nc[ket[2, 2], bra[2, 1]] + Sqrt[3]*nc[ket[2, 3], bra[2, \
2]]\nInputForm[%]", "Reset" -> False, "InLabel" -> "In[10]:=", 
    "Cells" -> {{"Output", "True", "Out[10]="}, 
      {"Output", InterpretationBox[StyleBox["True", ShowStringCharacters -> 
          True, NumberMarks -> True], InputForm[True], Editable -> True, 
        AutoDelete -> True], "Out[11]//InputForm="}}|>, 
   <|"Code" -> "phononminus[3] == \n nc[ket[0], bra[1]] + Sqrt[2]*nc[ket[1], \
bra[2]] + \n  Sqrt[3]*nc[ket[2], bra[3]]", "Reset" -> False, 
    "InLabel" -> "In[12]:=", "Cells" -> {{"Output", "True", "Out[12]="}}|>, 
   <|"Code" -> "phononminus[2, {2, 3}] == \n nc[ket[0, 0], bra[0, 1]] + \
Sqrt[2]*nc[ket[0, 1], bra[0, 2]] + \n  Sqrt[3]*nc[ket[0, 2], bra[0, 3]] + \
nc[ket[1, 0], bra[1, 1]] + \n  Sqrt[2]*nc[ket[1, 1], bra[1, 2]] + \n  \
Sqrt[3]*nc[ket[1, 2], bra[1, 3]] + nc[ket[2, 0], bra[2, 1]] + \n  \
Sqrt[2]*nc[ket[2, 1], bra[2, 2]] + Sqrt[3]*nc[ket[2, 2], bra[2, 3]]", 
    "Reset" -> False, "InLabel" -> "In[13]:=", 
    "Cells" -> {{"Output", "True", "Out[13]="}}|>, 
   <|"Code" -> "phononx[3] == \n nc[ket[0], bra[1]] + nc[ket[1], bra[0]] + \n \
 Sqrt[2]*nc[ket[1], bra[2]] + Sqrt[2]*nc[ket[2], bra[1]] + \n  \
Sqrt[3]*nc[ket[2], bra[3]] + Sqrt[3]*nc[ket[3], bra[2]]", "Reset" -> False, 
    "InLabel" -> "In[14]:=", "Cells" -> {{"Output", "True", "Out[14]="}}|>, 
   <|"Code" -> "phononx[2, {2, 3}] == \n nc[ket[0, 0], bra[0, 1]] + nc[ket[0, \
1], bra[0, 0]] + \n  Sqrt[2]*nc[ket[0, 1], bra[0, 2]] + \n  Sqrt[2]*nc[ket[0, \
2], bra[0, 1]] + \n  Sqrt[3]*nc[ket[0, 2], bra[0, 3]] + \n  Sqrt[3]*nc[ket[0, \
3], bra[0, 2]] + nc[ket[1, 0], bra[1, 1]] + \n  nc[ket[1, 1], bra[1, 0]] + \
Sqrt[2]*nc[ket[1, 1], bra[1, 2]] + \n  Sqrt[2]*nc[ket[1, 2], bra[1, 1]] + \n  \
Sqrt[3]*nc[ket[1, 2], bra[1, 3]] + \n  Sqrt[3]*nc[ket[1, 3], bra[1, 2]] + \
nc[ket[2, 0], bra[2, 1]] + \n  nc[ket[2, 1], bra[2, 0]] + Sqrt[2]*nc[ket[2, \
1], bra[2, 2]] + \n  Sqrt[2]*nc[ket[2, 2], bra[2, 1]] + \n  Sqrt[3]*nc[ket[2, \
2], bra[2, 3]] + Sqrt[3]*nc[ket[2, 3], bra[2, 2]]", "Reset" -> False, 
    "InLabel" -> "In[15]:=", "Cells" -> {{"Output", "True", "Out[15]="}}|>, 
   <|"Code" -> "expr1 = phononx[1, {2, 3}];\nexpr2 = phononx[2, {2, \
3}];\nexpr1 =!= expr2", "Reset" -> False, "InLabel" -> "In[16]:=", 
    "Cells" -> {{"Output", "True", "Out[18]="}}|>}|>
