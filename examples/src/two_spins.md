# Two coupled spins in the bra-ket representation

Spin operators of a spin $S$ are represented as sums of $|m\rangle\langle m'|$ with `spinketbraX`, `spinketbraY`, `spinketbraZ`, and the identity `spinketbraI`. The second argument selects the position of the spin among the quantum numbers of `ket` and `bra`. Operators of the first of two spins $S_1 = S_2 = 1/2$:

```wl
S1 = 1/2;
s1x = spinketbraX[S1, {1, 0}]
s1y = spinketbraY[S1, {1, 0}]
s1z = spinketbraZ[S1, {1, 0}]
id1 = spinketbraI[S1, {1, 0}]
```

Operators of the second spin:

```wl
S2 = 1/2;
s2x = spinketbraX[S2, {0, 1}]
s2y = spinketbraY[S2, {0, 1}]
s2z = spinketbraZ[S2, {0, 1}]
id2 = spinketbraI[S2, {0, 1}]
```

The exchange coupling $\mathbf{S}_1 \cdot \mathbf{S}_2$:

```wl
S1S2 = spinketbraspinspin[{S1, S2}]
```

The Hamiltonian $H = J\,\mathbf{S}_1\cdot\mathbf{S}_2 + B\,(S_1^z + S_2^z)$ for $J = 1$, and the basis states grouped by the total $S_z$:

```wl
snegrealconstants[B];
J = 1;
H = J S1S2 + B (s1z~nc~id2 + s2z~nc~id1) // Expand
bz = spinbasis[{S1, S2}]
```

Matrices of $H$ in the subspaces $S_z = -1, 0, 1$. The eigenvalues are $1/4 - B$, $1/4$, and $1/4 + B$ for the triplet and $-3/4$ for the singlet. The field $B$ must be declared as a constant, as above; the matrix elements with an undeclared $B$ are left unevaluated:

```wl
mats = matrixrepresentationop[H, Last[#]] & /@ bz
Eigenvalues /@ mats
```
