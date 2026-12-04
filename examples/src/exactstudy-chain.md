# Triple quantum dot in a linear chain: spectrum as a function of the gate voltage

Exact diagonalization of three quantum dots $a$, $b$, $c$ coupled in series by the hopping $t$, with the on-site repulsion $U$ and the level shift $\delta$ (gate voltage) measured from the particle-hole symmetric point. The dots $a$ and $c$ couple to the first sites of two leads with the hopping $t_x$. The eigenvalues of the isolated chain are computed in the subspaces with well-defined charge $Q$ and total spin $S$ and plotted as functions of $\delta$.

Original notebook: Rok Zitko, June-August 2005.

```wl
snegfermionoperators[a, b, c, f, e, o]
snegrealconstants[t, tab, U, \[Delta], \[Delta]a, \[Delta]b, \
\[Delta]c]
```

Definition of the Hamiltonian:

```wl
Ha = \[Delta]a ( number[a[]] - 1) + U/2 pow[ number[a[]] - 1, 2]
Hb = \[Delta]b ( number[b[]] - 1) + U/2 pow[ number[b[]] - 1, 2]
Hc = \[Delta]c ( number[c[]] - 1) + U/2 pow[ number[c[]] - 1, 2]
H1 = -tx hop[a[], f[1]]
H2 = -tx hop[c[], f[2]]
Habc = t hop[a[], b[]] + t hop[b[], c[]]
H = H1 + H2 + Ha + Hb + Hc + Habc // Expand
```

Transformation to the even and odd combinations of the lead orbitals:

```wl
Heo = H /. {f[i_, 1, j_] -> 1/Sqrt[2] (e[i, j] + o[i, j]),
    f[i_, 2, j_] -> 1/Sqrt[2] (e[i, j] - o[i, j])} // Expand
```

The symmetric triple quantum dot, and its Hamiltonian without the coupling to the leads:

```wl
Huse = Heo /. {\[Delta]a -> \[Delta], \[Delta]b -> \[Delta], \
\[Delta]c -> \[Delta], tab -> t};
H0 = Huse /. {tx -> 0, tx -> 0}
```

The coupling term:

```wl
H1 = Huse - H0
FullSimplify[H1]
```

Basis states with well-defined $(Q, S)$:

```wl
basisops = {a[], b[], c[]};
makebasis[basisops]
vak = vacuum[];
bz = qsbasis[basisops]; bz // MatrixForm
Scan[(baza[ #[[1]] ] = #[[2]]) &, bz]
bvc = Map[{#[[1]], ap[#[[2]], vak]} &, bz]; bvc // MatrixForm
Scan[(bazavc[ #[[1]] ] = #[[2]]) &, bvc]
baza[q, s] := baza[{q, s}];
dim[{q_, s_}] := Length[baza[{q, s}]];
subspaces = bz[[All, 1]]
nrsub = Length[subspaces]
```

`diagonalizerepl[i, repl]` diagonalizes the Hamiltonian of the isolated dots in the subspace number *i* for the parameters given by the rules `repl`, as a function of $\delta$:

```wl
diagonalizerepl[i_, repl_, showvc_ : 0] := Module[{},
   subsp = subspaces[[i]];
   bb = bazavc[subsp];
   h = matrixrepresentationvc[H0, bb];
   h = Simplify[h //. repl];
   Print[MatrixForm[h]];
   hh = h //. {t -> T, \[Delta] -> delta, U -> UU};
   es = Eigensystem[hh];
   Print[es[[1]]];
   stanja = 
    Table[es[[2, j]] . bb, {j, dim[subsp]}] /. {TAB -> tab, 
      delta -> \[Delta], UU -> U, deltaa -> \[Delta]a, 
      deltab -> \[Delta]b};
   xx = {es[[1]], stanja // Simplify};
   If[showvc == 1, Print[xx]];
   xx
   ];
diagonalize[i_] := diagonalizerepl[i, {}];
```

Parameters $t = -1/2$, $U = 1$, and the range of $\delta$:

```wl
myrule = {t -> -1/2, U -> 1};
mindelta = -1.5;
maxdelta = 1.5;
```

`genpl` plots the eigenvalues of one subspace in a given style and adds an entry to the legend:

```wl
legenda = {};
ClearAll[genpl]
genpl[i_, ps__] := Module[{},
   st = diagonalizerepl[i, myrule, 0];
   Print[st[[1]] /. delta -> 0 // N];
   ps2 = Table[{ps}, {Length[st[[1]]]}];
   slika[i] = 
    Plot[Evaluate[st[[1]]], {delta, mindelta, maxdelta}, 
     PlotStyle -> ps2];
   legenda = 
    Join[legenda, {Dashing[{}], Thickness[0.004], ps, 
      Line[{{0, i}, {1, i}}], Text[subspaces[[i]], {1.2, i}]}];
   ];
```

```wl
genpl[1, {}]
```

```wl
genpl[2, Blue]
```

```wl
genpl[3, Red]
```

```wl
genpl[4, Thickness[0.008], Red]
```

```wl
genpl[5, Darker[Green]]
```

```wl
genpl[6, Darker[Green], Thickness[0.006]]
```

```wl
genpl[7, Red, Dashing[{0.01, 0.01}]]
```

```wl
genpl[8, Thickness[0.008], Red, Dashing[{0.01, 0.01}]]
```

```wl
genpl[9, Blue, Dashing[{0.01, 0.01}]]
```

```wl
genpl[10, Black, Dashing[{0.01, 0.01}]]
```

The spectrum in all subspaces, with the legend giving $(Q, S)$ of each line style:

```wl
pic2 = Show[Graphics[legenda], 
  PlotRange -> {{0.5, 1.5}, {-0.5, 10.5}}]
```

```wl
pic1 = Show[Table[slika[i], {i, 10}], 
  PlotRange -> {{mindelta, maxdelta}, {-2.5, 0.5}}]
```

```wl
picboth = Show[GraphicsRow[{pic1, pic2}]]
```

