# Exact diagonalization of a two-orbital model: thermal averages and spectral functions

An s orbital with the level energy $\epsilon_s$ and a d orbital with the electron-electron repulsion $U$ and the level shift $\delta_d$, coupled by the exchange interaction $J\,\mathbf{S}_s\cdot\mathbf{S}_d$. The model is diagonalized in the subspaces with well-defined charge and spin projection; thermodynamic traces, expectation values, and spectral functions are computed with the routines of the file `diagonalize.m` in the examples directory.

Original notebook: Rok Zitko, February and March 2007.

```wl
Get[FileNameJoin[{If[$Notebooks, NotebookDirectory[], "examples"], "diagonalize.m"}]];
```

```wl
snegfermionoperators[c, d]
snegrealconstants[\[Epsilon]s, \[Delta]d, J, U]
```

The Hamiltonian:

```wl
H = \[Epsilon]s (number[c[1]] - 1) + \[Delta]d (number[d[1]] - 1) + 
   U/2 pow[number[d[1]] - 1, 2] + J spinspin[c[1], d[1]] // 
  FullSimplify
```

```wl
basisops = {c[1], d[1]};
diagSetupBasisQSZ[];
```

```wl
diagSetupHam[];
```

A sample calculation:

```wl
diagonalize[{\[Epsilon]s -> 1, \[Delta]d -> 0, J -> 1/5, U -> 1}]
```

For the quantum numbers $(Q, S_z)$ the degeneracy of each subspace is 1.

```wl
deg[{q_, sz_}] := 1;
```

The number of subspaces (9), and the number of states (16) computed in two ways:

```wl
sum1[eig, 1 &]
sum1[eig, Length@First[#] &]
Z = sum1expr[eig2, 1]
```

The partition function and the thermal average of $n_d^2$:

```wl
Z = tdtr1expr[eig2, 1]
tdtr1expr[eig2, pow[number[d[1]], 2]]/Z
% /. beta -> 10.
```

Sums over pairs of subspaces: the number of subspaces squared, the number of states squared, and the number of states:

```wl
sum2[eig2, 1 &]
sum2[eig2, Length @ First[#1]  Length @ First[#2] &]
sum2expr[eig2, 1]
```

Results in the limit $T \to \infty$:

```wl
Z = sum2expr[eig2, 1]
sum2expr[eig2, number[d[1]]]/Z
sum2expr[eig2, pow[number[d[1]], 2]]/Z
```

The thermal average of $n_d^2$ from the sum over pairs of subspaces:

```wl
Z = tdtr2expr[eig2, 1]
tdtr2expr[eig2, pow[number[d[1]], 2]]/Z
% /. beta -> 0.
```

```wl
tdtr2exprALT[eig2, pow[number[d[1]], 2]]/Z
```

Spectral functions of the d and s orbitals as sums of delta peaks, at low temperature:

```wl
specd = spectral2expr[eig2, d[CR, 1, UP]]/Z
Chop @ Simplify[specd /. beta -> 100.]
```

```wl
specc = spectral2expr[eig2, c[CR, 1, UP]]/Z
Chop @ Simplify[specc /. beta -> 100.]
```

`calculate` computes a list of expectation values and a list of spectral functions:

```wl
evl = {number[d[1]], pow[number[d[1]], 2], number[c[1]], 
   pow[number[c[1]], 2], spinspin[c[1], d[1]]};
spl = {d[CR, 1, UP], c[CR, 1, UP]};
calculate[evl, spl]
```

```wl
Simplify[expvs /. beta -> 100.] // Chop
Simplify[specs /. beta -> 100.] // Chop
```

`doit` performs the calculation for a given $\epsilon_s$ at low temperature, $\beta = 100$:

```wl
ClearAll[expvresults, specresults];
doit[value_, CALCCODE_ : calculate] := Module[{},
   diagonalize[{\[Epsilon]s -> value, \[Delta]d -> 0, J -> 1/5, 
     U -> 1}];
   expvs = specs = Infinity;
   CALCCODE[evl, spl];
   expvs = Simplify[expvs /. beta -> 100.] // Chop;
   specs = Simplify[specs /. beta -> 100.] // Chop;
   AppendTo[values, value];
   expvresults[value] = expvs;
   specresults[value] = specs;
   ];
```

```wl
values = {};
Scan[(Print[#]; doit[#]) &, Table[x, {x, -1, 1, 0.2}]]
```

```wl
MatrixForm @ Map[{#, expvresults[#]} &, values]
```

The spectral peaks are shown as points at $(\epsilon_s, \omega)$ with the size and color given by the weight; the left panel is the d orbital and the right panel the s orbital:

```wl
rule[x_] := 
  weight_ Delta[omega + freq_.] :> weight  Point[{x, freq}];
cfn[x_] := RGBColor[x, 0, 1 - x];
pointswithsize[lst_] := 
  Flatten @ ( lst /. Plus -> List) /. 
   weight_ p_Point :> {cfn[weight], PointSize[scale weight], p};
```

```wl
scale = 0.1;
pts = Map[specresults[#] /. rule[#] &, values];
pts1 = pointswithsize @  pts[[All, 1]];
pts2 = pointswithsize @  pts[[All, 2]];
```

```wl
GraphicsRow[{Graphics[pts1, Frame -> True], Graphics[pts2, Frame -> True]}, ImageSize -> 12 72]
```

A faster approach with matrices of the operators prepared in advance:

```wl
Zmatrix = makematricesbzvc[1, bvc]
x1 = makematricesbzvc[number[d[1]], bvc]
```

```wl
tdtr1FAST[eig, Zmatrix]
tdtr1expr[eig2, 1]
```

```wl
tdtr1FAST[eig, x1]
tdtr1expr[eig2, number[d[1]]]
```

```wl
makeallmatricesbzvc[1, bvc]
% /. {{qn1_?VectorQ, qn2_?VectorQ}, mat_?ArrayQ} :> {qn1, mat}
makematricesbzvc[1, bvc]
```

```wl
cmat = makeallmatricesbzvc[c[CR, 1, UP], bvc]
```

```wl
spectral2FAST[eig, cmat]
Expand @ spectral2expr[eig2, c[CR, 1, UP]]
```

```wl
calculateSetup[evl, spl]
```

```wl
values = {};
Scan[(doit[#, calculateFAST]) &, Table[x, {x, -0.4, 0.4, 0.02}]]
```

```wl
MatrixForm @ Map[{#, expvresults[#]} &, values]
```

```wl
scale = 0.03;
pts = Map[specresults[#] /. rule[#] &, values];
pts1 = pointswithsize @  pts[[All, 1]];
pts2 = pointswithsize @  pts[[All, 2]];
GraphicsRow[{Graphics[pts1, Frame -> True], Graphics[pts2, Frame -> True]}, ImageSize -> 12 72]
```

```wl
values = {};
Scan[(doit[#, calculateFAST]) &, Table[x, {x, 0.1, 0.2, 0.005}]]
```

```wl
scale = 0.03;
pts = Map[specresults[#] /. rule[#] &, values];
pts1 = pointswithsize @  pts[[All, 1]];
pts2 = pointswithsize @  pts[[All, 2]];
GraphicsRow[{Graphics[pts1, Frame -> True], Graphics[pts2, Frame -> True]}, ImageSize -> 12 72]
```

