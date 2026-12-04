# Single-particle levels of Co-Cu atomic chains

Tight-binding model of a chain of seven atoms with one orbital per atom: one Co atom with the level energy $\epsilon_{Co}$ and six Cu atoms with the level energy $\epsilon_{Cu}$, coupled by the nearest-neighbor hopping $t_{CoCu}$ and $t_{CuCu}$. A single spin projection is considered.

```wl
snegfermionoperators[c];
snegrealconstants[tCoCu, tCuCu, \[Epsilon]Co, \[Epsilon]Cu];
params = {\[Epsilon]Co -> -0.9, \[Epsilon]Cu -> -1.9, tCoCu -> -0.2, tCuCu -> -0.2};
```

`diag` constructs the matrix of the Hamiltonian in the basis of the single-particle states $c^\dagger_{i\uparrow}|0\rangle$ with `matrixrepresentationop` and diagonalizes it; the eigenvalues are sorted in decreasing order. `plot` shows the charge densities of the three eigenstates with the highest energies.

```wl
diag[] := Module[{},
   ops = Table[c[CR, i, UP], {i, len}];
   Print[H];
   matrix = matrixrepresentationop[H, ops, ops];
   Print @ MatrixForm[matrix];
   matrix = matrix /. params;
   mysort[eig_] := Transpose @ Reverse @ Sort @ Transpose[eig];
   {val, vec} = mysort @ Eigensystem[matrix];
   Print[val];
   ];
plot[] := ListLinePlot[{vec[[1]]^2, vec[[2]]^2, vec[[3]]^2},
   PlotStyle -> {{Thickness[0.01], Black}, RGBColor[0.75, 0, 0], RGBColor[0.5, 0, 0]},
   PlotRange -> All];
```

The Co atom at the end of the chain, CoCu6:

```wl
len = 7;
H = \[Epsilon]Co number[c[1], UP] + \[Epsilon]Cu Sum[number[c[i], UP], {i, 2, len}];
H = H + tCoCu hop[c[1], c[2], UP] + tCuCu Sum[hop[c[i], c[i + 1], UP], {i, 2, len - 1}];
diag[];
plot[]
```

The Co atom in the middle of the chain, Cu3CoCu3:

```wl
len = 7;
posCo = (len + 1)/2;
H = \[Epsilon]Co number[c[posCo], UP] + \[Epsilon]Cu Sum[If[i != posCo, number[c[i], UP], 0], {i, 1, len}];
H = H + tCoCu (hop[c[posCo], c[posCo + 1], UP] + hop[c[posCo], c[posCo - 1], UP]) +
   tCuCu Sum[If[i != (posCo - 1) && i != posCo, hop[c[i], c[i + 1], UP], 0], {i, 1, len - 1}];
diag[];
plot[]
```
