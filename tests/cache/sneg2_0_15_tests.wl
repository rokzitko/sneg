<|"Source" -> "sneg2_0_15_tests.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegfermionoperators[a, b, \
c]\nsnegrealconstants[x];\nsnegcomplexconstants[z];", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "sum[x, {q}] == x sum[1, {q}]", "Reset" -> False, 
    "InLabel" -> "In[4]:=", "Cells" -> {{"Output", "True", "Out[4]="}}|>, 
   <|"Code" -> "der[a[] + b[], d] == 0\nder[sum[a[], {q}], d] == a[] \
der[sum[1, {q}], d]\nder[sum[a[q], {q}], d] == der[sum[a[q], {q}], \
d]\nder[sum[x a[q], {q}], d] == der[sum[x a[q], {q}], d]", "Reset" -> False, 
    "InLabel" -> "In[5]:=", "Cells" -> {{"Output", "True", "Out[5]="}, 
      {"Output", "True", "Out[6]="}, {"Output", "True", "Out[7]="}, 
      {"Output", "True", "Out[8]="}}|>, 
   <|"Code" -> "nc[a[]/x, b[], c[]] == \
(a[]\\[CenterDot]b[]\\[CenterDot]c[])/x\nnc[a[], b[]/x, c[]] == \
(a[]\\[CenterDot]b[]\\[CenterDot]c[])/x\nnc[a[], b[], c[]/x] == \
(a[]\\[CenterDot]b[]\\[CenterDot]c[])/x", "Reset" -> False, 
    "InLabel" -> "In[9]:=", "Cells" -> {{"Output", "True", "Out[9]="}, 
      {"Output", "True", "Out[10]="}, {"Output", "True", "Out[11]="}}|>, 
   <|"Code" -> "vev[a[]] == vev[a[]]\nvev[a[]/x] == vev[a[]]/x\nconj[a[CR, \
UP]/x] == a[AN, UP]/x\nconj[a[CR, UP]/z] == a[AN, UP]/Conjugate[z]", 
    "Reset" -> False, "InLabel" -> "In[12]:=", 
    "Cells" -> {{"Output", "True", "Out[12]="}, {"Output", "True", 
       "Out[13]="}, {"Output", "True", "Out[14]="}, {"Output", "True", 
       "Out[15]="}}|>, <|"Code" -> "sum[a[CR, q]/(2 f[q] + 2 g[q]), {q}] == \
\n 1/2 sum[a[CR, q]/(f[q] + g[q]), {q}]\nsum[a[CR]/(2 f[q] + 2 g[q]), {q}] == \
\n 1/2 a[CR] sum[1/(f[q] + g[q]), {q}]", "Reset" -> False, 
    "InLabel" -> "In[16]:=", "Cells" -> {{"Output", "True", "Out[16]="}, 
      {"Output", "True", "Out[17]="}}|>, 
   <|"Code" -> "nc[a[] scalar[x + 1/x], b[], c[]] == \n \
a[]\\[CenterDot]b[]\\[CenterDot]c[] scalar[1/x + x]\nnc[a[], b[] scalar[x + \
1/x], c[]] == \n a[]\\[CenterDot]b[]\\[CenterDot]c[] scalar[1/x + x]\nnc[a[], \
b[], c[] scalar[x + 1/x]] == \n a[]\\[CenterDot]b[]\\[CenterDot]c[] \
scalar[1/x + x]", "Reset" -> False, "InLabel" -> "In[18]:=", 
    "Cells" -> {{"Output", "True", "Out[18]="}, {"Output", "True", 
       "Out[19]="}, {"Output", "True", "Out[20]="}}|>, 
   <|"Code" -> "conj[scalar[x + 1/x] a[CR, q]] == a[AN, q] scalar[1/x + x]", 
    "Reset" -> False, "InLabel" -> "In[21]:=", 
    "Cells" -> {{"Output", "True", "Out[21]="}}|>, 
   <|"Code" -> "vev[scalar[1/x + x] nc[d[CR, q], d[AN, q]]] == \n scalar[1/x \
+ x] vev[d[0, q]\\[CenterDot]d[1, q]]", "Reset" -> False, 
    "InLabel" -> "In[22]:=", "Cells" -> {{"Output", "True", "Out[22]="}}|>, 
   <|"Code" -> "sum[scalar[x + 1/x], {q}] == scalar[1/x + x] sum[1, \
{q}]\nexpr = sum[scalar[q + 1/x], {q}] /. rulestripscalar;\nexpr == sum[q + \
1/x, {q}]\nsumExpand[expr] == sum[1, {q}]/x + sum[q, {q}]", "Reset" -> False, 
    "InLabel" -> "In[23]:=", "Cells" -> {{"Output", "True", "Out[23]="}, 
      {"Output", "True", "Out[25]="}, {"Output", "True", "Out[26]="}}|>, 
   <|"Code" -> "expr = sum[scalar[1/q + x] scalar[q], {q}] /. \
rulestripscalar;\nexpr == sum[q (1/q + x), {q}]\nExpand[expr] == sum[q (1/q + \
x), {q}]\nsumExpand[expr] == sum[1, {q}] + x sum[q, {q}]\n(expr /. \
ruleExpandUnderSum) == sum[1 + q x, {q}]", "Reset" -> False, 
    "InLabel" -> "In[27]:=", "Cells" -> {{"Output", "True", "Out[28]="}, 
      {"Output", "True", "Out[29]="}, {"Output", "True", "Out[30]="}, 
      {"Output", "True", "Out[31]="}}|>, 
   <|"Code" -> "sumCollect[ sum[a[q], {q}] + sum[b[q], {q}] ] == sum[a[q] + \
b[q], {q}]\nsumCollect[ 2 sum[a[q], {q}] + sum[b[q], {q}] ] == sum[2 a[q] + \
b[q], {q}]\nsumCollect[ 2 sum[a[q], {q}] + 2 sum[b[q], {q}] ] == sum[2 a[q] + \
2 b[q], {q}]\nsumCollect[  sum[a[q], {q}] + 2 sum[b[q], {q}] ] == sum[a[q] + \
2 b[q], {q}]\nsumCollect[ x sum[a[q], {q}] + sum[b[q], {q}] ] == sum[x a[q] + \
b[q], {q}]\nsumCollect[ x sum[a[q], {q}] + x sum[b[q], {q}] ] == sum[x a[q] + \
x b[q], {q}]\nsumCollect[  sum[a[q], {q}] + x sum[b[q], {q}] ] == sum[a[q] + \
x b[q], {q}]", "Reset" -> False, "InLabel" -> "In[32]:=", 
    "Cells" -> {{"Output", "True", "Out[32]="}, {"Output", "True", 
       "Out[33]="}, {"Output", "True", "Out[34]="}, {"Output", "True", 
       "Out[35]="}, {"Output", "True", "Out[36]="}, {"Output", "True", 
       "Out[37]="}, {"Output", "True", "Out[38]="}}|>, 
   <|"Code" -> "Zeroonvac[a[] + b[]] == Zeroonvac[a[]] + \
Zeroonvac[b[]]\nZeroonvac[x b[]] == x Zeroonvac[b[]]\nZeroonvac[scalar[x] \
b[]] == scalar[x] Zeroonvac[b[]]\nZeroonvac[sum[a[q], {q}]] == sum[If[q == 1, \
0, a[q]], {q}]\nZeroonvac[nc[a[CR], b[CR]]] == nc[a[CR], \
b[CR]]\nZeroonvac[a[CR]] == a[CR]\nZeroonvac[nc[a[CR], b[AN]]] == \
0\nZeroonvac[a[AN]] == 0\nZeroonvac[x] == x", "Reset" -> False, 
    "InLabel" -> "In[39]:=", "Cells" -> {{"Output", "True", "Out[39]="}, 
      {"Output", "True", "Out[40]="}, {"Output", "True", "Out[41]="}, 
      {"Output", "True", "Out[42]="}, {"Output", "True", "Out[43]="}, 
      {"Output", "True", "Out[44]="}, {"Output", "True", "Out[45]="}, 
      {"Output", "True", "Out[46]="}, {"Output", "True", "Out[47]="}}|>}|>
