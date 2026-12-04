<|"Source" -> "sneg2_0_20_tests.md", "SnegVersion" -> "2.2.1", 
 "Results" -> {<|"Code" -> "snegfreeindexes[i, j, k, l]", "Reset" -> True, 
    "InLabel" -> "In[1]:=", "Cells" -> {}|>, <|"Code" -> "sum[1, {}] == 1", 
    "Reset" -> False, "InLabel" -> "In[2]:=", 
    "Cells" -> {{"Output", "True", "Out[2]="}}|>, 
   <|"Code" -> 
     "s = sum[1, {i}];\nexpr = s /. rulesumFactor;\nexpr == sum[1, {i}]", 
    "Reset" -> False, "InLabel" -> "In[3]:=", 
    "Cells" -> {{"Output", "True", "Out[5]="}}|>, 
   <|"Code" -> "s = sum[1, {i, j}];\nexpr = s /. rulesumFactor;\nexpr == \
sum[1, {i}] sum[1, {j}]", "Reset" -> False, "InLabel" -> "In[6]:=", 
    "Cells" -> {{"Output", "True", "Out[8]="}}|>, 
   <|"Code" -> "s = sum[1, {i, k}];\nexpr = s /. rulesumFactor;\nexpr == \
sum[1, {i}] sum[1, {k}]", "Reset" -> False, "InLabel" -> "In[9]:=", 
    "Cells" -> {{"Output", "True", "Out[11]="}}|>, 
   <|"Code" -> "s = sum[1, {i, j, l}];\nexpr = s /. rulesumFactor;\nexpr == \
sum[1, {i}] sum[1, {j}] sum[1, {l}]", "Reset" -> False, 
    "InLabel" -> "In[12]:=", "Cells" -> {{"Output", "True", "Out[14]="}}|>, 
   <|"Code" -> "s = sum[1, {i, j, k, l}];\nexpr = s /. rulesumFactor;\nexpr \
== sum[1, {i}] sum[1, {j}] sum[1, {k}] sum[1, {l}]", "Reset" -> False, 
    "InLabel" -> "In[15]:=", "Cells" -> {{"Output", "True", "Out[17]="}}|>, 
   <|"Code" -> 
     "s = sum[f[i], {i}];\nexpr = s /. rulesumFactor;\nexpr == sum[f[i], \
{i}]", "Reset" -> False, "InLabel" -> "In[18]:=", 
    "Cells" -> {{"Output", "True", "Out[20]="}}|>, 
   <|"Code" -> "s = sum[f[i, j], {i}];\nexpr = s /. rulesumFactor;\nexpr == \
sum[f[i, j], {i}]", "Reset" -> False, "InLabel" -> "In[21]:=", 
    "Cells" -> {{"Output", "True", "Out[23]="}}|>, 
   <|"Code" -> "s = sum[f[i], {i, j}];\nexpr = s /. rulesumFactor;\nexpr == \
sum[1, {j}] sum[f[i], {i}]", "Reset" -> False, "InLabel" -> "In[24]:=", 
    "Cells" -> {{"Output", "True", "Out[26]="}}|>, 
   <|"Code" -> "s = sum[f[i, j], {i, j}];\nexpr = s /. rulesumFactor;\nexpr \
== sum[f[i, j], {i, j}]", "Reset" -> False, "InLabel" -> "In[27]:=", 
    "Cells" -> {{"Output", "True", "Out[29]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[j], {i, j}];\nexpr = s /. rulesumFactor;\nexpr \
== sum[f[i], {i}] sum[g[j], {j}]", "Reset" -> False, "InLabel" -> "In[30]:=", 
    "Cells" -> {{"Output", "True", "Out[32]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[j] h[k], {i, j}];\nexpr = s /. \
rulesumFactor;\nexpr == h[k] sum[f[i], {i}] sum[g[j], {j}]", 
    "Reset" -> False, "InLabel" -> "In[33]:=", 
    "Cells" -> {{"Output", "True", "Out[35]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[j, k], {i, j}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[f[i], {i}] sum[g[j, k], {j}]", "Reset" -> False, 
    "InLabel" -> "In[36]:=", "Cells" -> {{"Output", "True", "Out[38]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[j, k] h[k, i], {i, j}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[g[j, k], {j}] sum[f[i] h[k, i], {i}]", 
    "Reset" -> False, "InLabel" -> "In[39]:=", 
    "Cells" -> {{"Output", "True", "Out[41]="}}|>, 
   <|"Code" -> "s = sum[f[i, k] g[j, l], {i, j}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[f[i, k], {i}] sum[g[j, l], {j}]", 
    "Reset" -> False, "InLabel" -> "In[42]:=", 
    "Cells" -> {{"Output", "True", "Out[44]="}}|>, 
   <|"Code" -> "s = sum[f[i, k] g[j, l] h[k, l], {i, j}];\nexpr = s /. \
rulesumFactor;\nexpr == h[k, l] sum[f[i, k], {i}] sum[g[j, l], {j}]", 
    "Reset" -> False, "InLabel" -> "In[45]:=", 
    "Cells" -> {{"Output", "True", "Out[47]="}}|>, 
   <|"Code" -> "s = sum[f[i, k] g[j, l] KroneckerDelta[k, l], {i, j}];\nexpr \
= s /. rulesumFactor;\nexpr == KroneckerDelta[k, l] sum[f[i, k], {i}] \
sum[g[j, l], {j}]", "Reset" -> False, "InLabel" -> "In[48]:=", 
    "Cells" -> {{"Output", "True", "Out[50]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[j] KroneckerDelta[i, j], {i, j}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[f[i]  g[j]  KroneckerDelta[i, j], {i, j}]", 
    "Reset" -> False, "InLabel" -> "In[51]:=", 
    "Cells" -> {{"Output", "True", "Out[53]="}}|>, 
   <|"Code" -> "s = sum[f[i], {i, j, k}];\nexpr = s /. rulesumFactor;\nexpr \
== sum[1, {j}] sum[1, {k}] sum[f[i], {i}]", "Reset" -> False, 
    "InLabel" -> "In[54]:=", "Cells" -> {{"Output", "True", "Out[56]="}}|>, 
   <|"Code" -> "s = sum[f[j], {i, j, k}];\nexpr = s /. rulesumFactor;\nexpr \
== sum[1, {i}] sum[1, {k}] sum[f[j], {j}]", "Reset" -> False, 
    "InLabel" -> "In[57]:=", "Cells" -> {{"Output", "True", "Out[59]="}}|>, 
   <|"Code" -> "s = sum[f[k], {i, j, k}];\nexpr = s /. rulesumFactor;\nexpr \
== sum[1, {i}] sum[1, {j}] sum[f[k], {k}]", "Reset" -> False, 
    "InLabel" -> "In[60]:=", "Cells" -> {{"Output", "True", "Out[62]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[j], {i, j, k}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[1, {k}] sum[f[i], {i}] sum[g[j], {j}]", 
    "Reset" -> False, "InLabel" -> "In[63]:=", 
    "Cells" -> {{"Output", "True", "Out[65]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[k], {i, j, k}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[1, {j}] sum[f[i], {i}] sum[g[k], {k}]", 
    "Reset" -> False, "InLabel" -> "In[66]:=", 
    "Cells" -> {{"Output", "True", "Out[68]="}}|>, 
   <|"Code" -> "s = sum[f[i] g[j] h[k], {i, j, k}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[f[i], {i}] sum[g[j], {j}] sum[h[k], {k}]", 
    "Reset" -> False, "InLabel" -> "In[69]:=", 
    "Cells" -> {{"Output", "True", "Out[71]="}}|>, 
   <|"Code" -> "s = sum[f[i, j] h[k], {i, j, k}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[f[i, j], {i, j}] sum[h[k], {k}]", 
    "Reset" -> False, "InLabel" -> "In[72]:=", 
    "Cells" -> {{"Output", "True", "Out[74]="}}|>, 
   <|"Code" -> "s = sum[f[i, k] h[j], {i, j, k}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[f[i, k], {i, k}] sum[h[j], {j}]", 
    "Reset" -> False, "InLabel" -> "In[75]:=", 
    "Cells" -> {{"Output", "True", "Out[77]="}}|>, 
   <|"Code" -> "s = sum[f[i, j, k], {i, j, k}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[f[i, j, k], {i, j, k}]", "Reset" -> False, 
    "InLabel" -> "In[78]:=", "Cells" -> {{"Output", "True", "Out[80]="}}|>, 
   <|"Code" -> "s = sum[(f[i, j, k] + h[i, j]) g[k], {i, j, k}];\nexpr = s /. \
rulesumFactor;\nexpr == sum[g[k] (f[i, j, k] + h[i, j]), {i, j, k}]\nexpr = \
sumExpand[s] /. rulesumFactor;\nexpr == sum[f[i, j, k] g[k], {i, j, k}] + \n  \
sum[g[k], {k}] sum[h[i, j], {i, j}]", "Reset" -> False, 
    "InLabel" -> "In[81]:=", "Cells" -> {{"Output", "True", "Out[83]="}, 
      {"Output", "True", "Out[85]="}}|>}|>
