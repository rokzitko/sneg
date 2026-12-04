<|"Source" -> "sneg2_0_21_tests.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegfreeindexes[i, j, k, l];", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {}|>, 
   <|"Code" -> "s = sum[f[i, j] KroneckerDelta[i, j], {i, j}];\nexpr = \
sumSimplifyKD[s];\nexpr == sum[f[j, j], {j}]", "Reset" -> False, 
    "InLabel" -> "In[2]:=", "Cells" -> {{"Output", "True", "Out[4]="}}|>, 
   <|"Code" -> "s = sum[(f[i, j] KroneckerDelta[i, j] + \n     g[i, j] \
KroneckerDelta[i, j]), {i, j}];\nexpr = sumSimplifyKD[s];\nexpr == sum[f[j, \
j], {j}] + sum[g[j, j], {j}]", "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", "True", "Out[7]="}}|>, 
   <|"Code" -> "s = sum[(f[i, j] KroneckerDelta[i, j] + \n      g[i, j] \
KroneckerDelta[i, j]) h[i, j], {i, j}];\nexpr = sumSimplifyKD[s];\nexpr == \
sum[\n  h[i, j]  (f[i, j]  KroneckerDelta[i, j] + \n     g[i, j]  \
KroneckerDelta[i, j]), {i, j}]\nexpr = expr /. rulesumCollectKD;\nexpr == \
sum[(f[i, j] + g[i, j])  h[i, j]  KroneckerDelta[i, j], {i, j}]\nexpr = \
sumSimplifyKD[expr];\nexpr == sum[(f[j, j] + g[j, j]) h[j, j], \
{j}]\nsumCollectSimplifyKD[s] == sum[(f[j, j] + g[j, j]) h[j, j], {j}]", 
    "Reset" -> False, "InLabel" -> "In[8]:=", 
    "Cells" -> {{"Output", "True", "Out[10]="}, {"Output", "True", 
       "Out[12]="}, {"Output", "True", "Out[14]="}, {"Output", "True", 
       "Out[15]="}}|>}|>
