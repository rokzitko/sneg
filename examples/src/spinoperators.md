# Calculations with the spin operators of fermion levels

Original notebook: Rok Zitko, Feb 2007.

```wl
snegfermionoperators[c]
snegrealconstants[t, U, \[Delta]]
```

Two orbitals with electron-electron repulsion, coupled by electron hopping: the two-site Hubbard model.

```wl
H1 = Sum[\[Delta] (number[c[i]] - 1) + 
   U/2 pow[number[c[i]] - 1, 2], {i, 2}]
H12 = t hop[c[1], c[2]]
H = H1 + H12;
```

```wl
basisops = {c[1], c[2]}
MatrixForm[{sx, sy, sz} = Total @ Map[spinxyz, basisops]]
```

The SU(2) commutation relations:

```wl
komutator[sx, sy] == I sz // FullSimplify
komutator[sy, sz] == I sx // FullSimplify
komutator[sz, sx] == I sy // FullSimplify
```

Isotropy in spin space:

```wl
komutator[H, sx] == 0 // FullSimplify
komutator[H, sy] == 0 // FullSimplify
komutator[H, sz] == 0 // FullSimplify
```

Spin raising and lowering operators:

```wl
sp = sx + I sy // Expand
sm = sx - I sy // Expand
komutator[sz, sp] == sp // FullSimplify
komutator[sz, sm] == -sm // FullSimplify
komutator[sp, sm] == 2 sz // FullSimplify
```

Total spin squared:

```wl
S2 = Total @ Map[pow[#, 2] &, {sx, sy, sz}] // Expand
komutator[H, S2] == 0 // FullSimplify
```

```wl
pow[S2, 2] // Expand
FullSimplify[%]
```

