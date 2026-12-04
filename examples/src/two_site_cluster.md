# Matrix representation of the two-site Hubbard model

The Hubbard model on two sites, $H = \epsilon (n_1 + n_2) + U (n_{1\uparrow} n_{1\downarrow} + n_{2\uparrow} n_{2\downarrow}) + t \sum_\sigma (c^\dagger_{1\sigma} c_{2\sigma} + \mathrm{h.c.})$:

```wl
snegfermionoperators[c];
snegrealconstants[\[Epsilon], U, t];
H = \[Epsilon] (number[c[1]] + number[c[2]]) + U (hubbard[c[1]] + hubbard[c[2]]) + t hop[c[1], c[2]]
```

Basis with well-defined charge $Q$ (relative to half filling) and total spin $S$:

```wl
MatrixForm[b = qsbasis[{c[1], c[2]}]]
```

Matrices of the Hamiltonian in the invariant subspaces $(Q, S)$:

```wl
m = makematricesbzop[H, b];
MatrixForm@Map[{First[#], MatrixForm[Last[#]]} &, m]
```

Eigenvalues for $U = 2$, $t = 1/2$, $\epsilon = 0$:

```wl
mn = m /. {U -> 2, t -> 1/2, \[Epsilon] -> 0.};
rez = Map[{First[#], Eigenvalues[Last[#]]} &, mn];
MatrixForm@Map[{First[#], MatrixForm[Last[#]]} &, rez]
```

Eigenvalues and eigenvectors:

```wl
rez = Map[{First[#], Eigensystem[Last[#]]} &, mn];
MatrixForm@Map[{First[#], MatrixForm[Last[#]]} &, rez]
```

The ground state in the subspace $Q = 0$, $S = 0$ as a combination of the basis states:

```wl
x = rez[[3, 2, 2, 3]]
Norm[x]
y = b[[3, 2]]
x . y
```
