# Basis of a fermion level coupled to a spin

Basis states of a fermion level `c[0]` in the occupation-number representation, classified by the charge $Q$ and the spin projection $S_z$:

```wl
snegfermionoperators[c];
bvc = qszbasisvc[{c[0]}];
MatrixForm[bvc]
```

Basis of a spin $3/2$, classified by $S_z$:

```wl
spinbz = spinbasis[3/2];
MatrixForm[spinbz]
```

The tensor product of the two bases. The function given as the third argument combines the quantum numbers: the charge is that of the fermion level, and the spin projections add:

```wl
newbvc = basistensorproduct[spinbz, bvc, Function[{qn1, qn2},
    {First[qn2], Last[qn2] + First[qn1]}]];
newbvc // MatrixForm
```

`QSZaddspinket` constructs the same basis directly:

```wl
QSZaddspinket[bvc, 3/2] // MatrixForm
```
