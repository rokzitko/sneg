# Effective hybridisation of two impurity orbitals

Two impurity orbitals $a$ and $d$ coupled to the sites of a conduction-band chain $f$. The first part gives the matrix elements of the hybridisation between the one-electron and the two-electron states of the impurities; the second part transforms a ring of two impurities and two chain sites, threaded by a magnetic flux, to the even and odd combinations of the orbitals.

Original notebook: Rok Zitko, January 2006.

```wl
snegfermionoperators[a, d, f, e, o];
snegrealconstants[v1, v2, \[Phi], \[Alpha], \[Beta], U, \[Delta]];
```

Basis states of the two impurity orbitals with well-defined charge and total spin. `s1` is the inter-orbital singlet, `s0` the $S_z = 0$ component of the triplet, and `en` a one-electron state:

```wl
basisops = {a[], d[]};
bz = qsbasis[basisops]
s1 = bz[[3, 2, 2]]
s0 = spindown[bz[[4, 2, 1]]]
en = bz[[2, 2, 1]]
```

Hybridisation of both orbitals with the chain site $f_0$:

```wl
Hi = v1 hop[d[], f[0]] + v2 hop[a[], f[0]]
```

Amplitudes of the singlet in the states created by adding an electron to an orbital with the hybridisation $v_2$ or $v_1$:

```wl
nc[conj[s1], v2 a[CR, DO], d[CR, UP]] // vev
nc[conj[s1], v2 a[CR, UP], d[CR, DO]] // vev
nc[conj[s1], v1 d[CR, DO], a[CR, UP]] // vev
nc[conj[s1], v1 d[CR, UP], a[CR, DO]] // vev
```

The corresponding amplitudes of the triplet state:

```wl
nc[conj[s0], v2 a[CR, DO], d[CR, UP]] // vev
nc[conj[s0], v2 a[CR, UP], d[CR, DO]] // vev
nc[conj[s0], v1 d[CR, DO], a[CR, UP]] // vev
nc[conj[s0], v1 d[CR, UP], a[CR, DO]] // vev
```

Hopping with a complex amplitude, $t\, c_1^\dagger c_2 + \bar t\, c_2^\dagger c_1$, summed over the spin:

```wl
hopc[op1_[j1___], op2_[j2___], sigma_, t_] :=
  t nc[op1[CR, j1, sigma], op2[AN, j2, sigma]] +
   conj[t] nc[op2[CR, j2, sigma], op1[AN, j1, sigma]];
hopt[op1_[j1___], op2_[j2___], t_] :=
  hopc[op1[j1], op2[j2], UP, t] + hopc[op1[j1], op2[j2], DO, t];
```

A ring $f_0$ - $a$ - $f_1$ - $d$ - $f_0$ threaded by the flux $\phi$, with the phase $\phi/4$ on each bond:

```wl
h1 = hopt[f[0], a[], Exp[I \[Phi]/4]] + hopt[a[], f[1], Exp[I \[Phi]/4]] +
  hopt[f[1], d[], Exp[I \[Phi]/4]] + hopt[d[], f[0], Exp[I \[Phi]/4]]
```

Combinations of the impurity orbitals with the phases $e^{\pm i\alpha}$ are orthogonal and obey canonical anticommutation relations:

```wl
c1 = 1/Sqrt[2] (Exp[I \[Alpha]] a[CR, UP] + Exp[-I \[Alpha]] d[CR, UP]);
c2 = 1/Sqrt[2] (Exp[I \[Alpha]] a[CR, UP] - Exp[-I \[Alpha]] d[CR, UP]);
nc[conj[c2], c1] // Expand // vev
antikomutator[conj[c1], c1] // Expand
antikomutator[c1, c1] // Expand
antikomutator[conj[c2], c2] // Expand
antikomutator[c2, c2] // Expand
```

Transformation to the even and odd orbitals $e$, $o$ of the impurities and to the combinations $f_2$, $f_3$ of the two chain sites; the factor $\pm i$ has opposite signs for the creation and the annihilation operators:

```wl
transform = {a[i_, j_] -> (e[i, j] + o[i, j])/Sqrt[2],
  d[i_, j_] -> (e[i, j] - o[i, j])/Sqrt[2],
  f[i_, 0, j_] -> (f[i, 2, j] + If[i == CR, I, -I] f[i, 3, j])/Sqrt[2],
  f[i_, 1, j_] -> (f[i, 2, j] - If[i == CR, I, -I] f[i, 3, j])/Sqrt[2]};
```

The ring Hamiltonian in the new orbitals, with the coefficients of the operator products collected:

```wl
collect[x_] := Collect[x, HoldPattern[nc[__]], FullSimplify];
h2 = collect[Expand[h1 /. transform]]
```

The even orbital couples only to $f_2$, with the amplitude $2\cos(\phi/4)$, and the odd orbital only to $f_3$, with the amplitude $-2\sin(\phi/4)$.

The on-site terms $\delta (n_a + n_d - 2) + \tfrac{U}{2} [(n_a - 1)^2 + (n_d - 1)^2]$ in the original and in the new orbitals:

```wl
h0 = \[Delta] (number[a[]] + number[d[]] - 2) +
    U/2 (pow[number[a[]] - 1, 2] + pow[number[d[]] - 1, 2]) // Expand;
collect[h0]
h0t = collect[Expand[h0 /. transform]]
```
