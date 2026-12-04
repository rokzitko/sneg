# Double quantum dot with inter-dot repulsion: SU(4) symmetry

Two orbitals with the on-site repulsion $U$, the inter-orbital charge-charge repulsion $U_{12}$, and the hopping $t$. For $U_{12} = U$ and $t = 0$ the Hamiltonian commutes with the spin operators, the orbital pseudospin operators, and their products, which are the 15 generators of SU(4).

Original notebook: Rok Zitko, March 2007.

```wl
snegfermionoperators[d]
snegrealconstants[U, U12, t, \[Delta]]
```

```wl
H = Sum[\[Delta] (number[d[i]] - 1) + 
     U/2 (pow[number[d[i]] - 1, 2]), {i, 2}] + 
   U12 chargecharge[d[1], d[2]] + t hop[d[1], d[2]];
Collect[H, Cases[H, _nc, {1, \[Infinity]}]]
```

```wl
{sx, sy, sz, stot} = manyspin[{d[1], d[2]}]
```

```wl
{ox, oy, oz} = 
 Sum[Expand[nc[d[CR, i, \[Mu]], 1/2 #[[i, j]], d[AN, j, \[Mu]]]], {i, 
     2}, {j, 2}, {\[Mu], 0, 1}] & /@ {PauliX, PauliY, PauliZ}
```

The spin and pseudospin operators commute.

```wl
Expand @ Outer[ komutator, {sx, sy, sz}, {ox, oy, oz}]
```

The Hamiltonian commutes with the spin operators for any parameters.

```wl
Expand @ komutator[H, sx]
Expand @ komutator[H, sy]
Expand @ komutator[H, sz]
```

The orbital pseudospin operators commute with the Hamiltonian for $U = U_{12}$ and $t = 0$.

```wl
Expand @ komutator[H, ox]
% /. U12 -> U
```

```wl
Expand @ komutator[H, oy]
% /. U12 -> U
% /. t -> 0
```

```wl
Expand @ komutator[H, oz]
% /. t -> 0
```

The Hamiltonian without hopping for $U_{12} = U$.

```wl
H2 = H /. {t -> 0, U12 -> U};
```

```wl
pdt = Outer[nc, {sx, sy, sz}, {ox, oy, oz}] // Expand
```

The Hamiltonian for $U_{12} = U$ and $t = 0$ commutes with the direct-product operators $S_i O_j$.

```wl
Map[Expand @ komutator[H2, #] &, Flatten[pdt]]
```

The 15 generators, with factors of 2 that simplify the matrices:

```wl
gens = 2 Join[{sx, sy, sz}, {ox, oy, oz}, 2 Flatten[pdt]];
```

The quadruplet (fundamental) representation of SU(4) on the singly occupied states (cf. Georgi, p. 114).

```wl
quadruplet = {d[CR, 1, UP], d[CR, 1, DO], d[CR, 2, UP], d[CR, 2, DO]}
```

```wl
braketop[a_, op_, b_] := scalarproductop[a, nc[op, b]];
```

```wl
braketop[1, 1, 1]
braketop[d[CR, 1, UP], 1, d[CR, 1, UP]]
```

```wl
MatrixForm @ 
   Table[braketop[quadruplet[[i]], #, quadruplet[[j]]] , {i, 4}, {j, 
     4}] & /@ {2 sx, 2 sy, 2 sz}
```

```wl
MatrixForm @ 
   Table[braketop[quadruplet[[i]], #, quadruplet[[j]]] , {i, 4}, {j, 
     4}] & /@ {2 ox, 2 oy, 2 oz}
```

```wl
m = Table[
     braketop[quadruplet[[i]], #, quadruplet[[j]]] , {i, 4}, {j, 
      4}] & /@ gens;
MatrixForm /@ m
```

The matrices are traceless and have unit determinant:

```wl
Map[Det, m]
```

```wl
Map[Tr, m]
```

```wl
Outer[Tr[#1 . #2] &, m, m, 1]
```

The sextuplet representation on the two-electron states:

```wl
sextuplet = {
  nc[d[CR, 1, UP], d[CR, 2, UP]],
  1/Sqrt[2] (nc[d[CR, 1, UP], d[CR, 2, DO]] + 
     nc[d[CR, 1, DO], d[CR, 2, UP]]),
  nc[d[CR, 1, DO], d[CR, 2, DO]],
  nc[d[CR, 1, UP], d[CR, 1, DO]],
  1/Sqrt[2] (nc[d[CR, 1, UP], d[CR, 2, DO]] - 
     nc[d[CR, 1, DO], d[CR, 2, UP]]),
  nc[d[CR, 2, UP], d[CR, 2, DO]]}
```

```wl
m = Table[
     braketop[sextuplet[[i]], #, sextuplet[[j]]] , {i, 6}, {j, 
      6}] & /@ gens;
MatrixForm /@ m
```

```wl
Map[Det, m]
```

```wl
Map[Tr, m]
```

```wl
Outer[Tr[#1 . #2] &, m, m, 1]
```
