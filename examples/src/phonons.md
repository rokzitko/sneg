# Two-site Hubbard model with phonon-modulated hopping: thermal averages

Exact diagonalization of the two-site Hubbard model, $H_0 = \sum_i \tfrac{U}{2} (n_i - 1)^2 + t \sum_\sigma (d^\dagger_{1\sigma} d_{2\sigma} + \mathrm{h.c.})$, and of the same model with the hopping modulated by the displacement of a phonon mode, $H = H_0 + \omega\, a^\dagger a + g\, t\, (a + a^\dagger) \sum_\sigma (d^\dagger_{1\sigma} d_{2\sigma} + \mathrm{h.c.})$. Expectation values are computed as functions of the temperature.

The routines for the diagonalization and for thermal averages are defined in the file `diagonalize.m` in the examples directory. They use the global variables `basisops` (the levels), `H` (the Hamiltonian), and `deg` (the degeneracy of a subspace):

```wl
Get[FileNameJoin[{If[$Notebooks, NotebookDirectory[], "examples"], "diagonalize.m"}]];
snegfermionoperators[d];
snegrealconstants[\[Delta], U, t, g, \[Omega]];
H0 = Sum[U/2 pow[number[d[i]] - 1, 2], {i, 2}] + t hop[d[1], d[2]]
```

Basis with well-defined charge and total spin, and the matrices of the Hamiltonian. A subspace with the spin $S$ is $(2S+1)$-fold degenerate:

```wl
H = H0;
basisops = {d[1], d[2]};
diagSetupBasisQS[];
diagSetupHam[];
deg[{q_, s_}] := 2 s + 1;
```

`solve` diagonalizes the Hamiltonian for the given parameters, shifts the energies so that the ground-state energy is zero, and computes the partition function $Z$. `plotexpv` plots the thermal average of an operator as a function of $\log_{10} T$ and prints its value at $T = 10^{-5}$. Boltzmann factors below $e^{-700}$ are set to zero to avoid numerical underflow:

```wl
solve[params_] := (diagonalize[params];
   With[{e0 = Min[Flatten[eig2[[All, 2, 1]]]]},
    eig2 = Map[{#[[1]], {#[[2, 1]] - e0, #[[2, 2]]}} &, eig2]];
   Z = tdtr1expr[eig2, 1];);
boltzmann[x_] := If[x < -700., 0., Exp[x]];
plotexpv[op_] := Module[{expr},
   expr = tdtr1expr[eig2, op]/Z /. Exp[x_] :> boltzmann[x] /. beta -> 10^-logT;
   Print[expr /. logT -> -5.];
   Plot[expr, {logT, -5, 2}, PlotRange -> All]];
```

Diagonalization for $U = 1$, $t = 1/50$:

```wl
solve[{U -> 1, t -> 1/50}];
```

Thermal averages of the hopping operator and of the spin correlation $\mathbf{S}_1 \cdot \mathbf{S}_2$:

```wl
plotexpv[hop[d[1], d[2]]]
plotexpv[spinspin[d[1], d[2]]]
```

Occupancies of the bonding and antibonding orbitals, given as functions of the type and spin indexes:

```wl
plotexpv[number[(d[#1, 1, #2] + d[#1, 2, #2])/Sqrt[2] &]]
plotexpv[number[(d[#1, 1, #2] - d[#1, 2, #2])/Sqrt[2] &]]
```

Coupling to a phonon mode with at most $N_{ph} = 8$ phonons. The fermionic basis is extended to the product basis with `transformtoPH`:

```wl
diagSetupBasisQS[];
Nph = 8;
bz = transformtoPH[bz, {Nph}];
bvc = bzop2bzvc[bz];
Scan[(baza[#[[1]]] = #[[2]]) &, bz];
Scan[(bazavc[#[[1]]] = #[[2]]) &, bvc];
displ = phononplus[Nph] + phononminus[Nph];
H = H0 + \[Omega] phononnumber[Nph] + g t nc[displ, hop[d[1], d[2]]];
diagSetupHam[];
```

Diagonalization for $U = 1$, $t = 1/10$, $\omega = 1$, $g = 5$:

```wl
solve[{U -> 1, t -> 1/10, \[Omega] -> 1, g -> 5.}];
```

Thermal averages of the occupancy of the bonding orbital, of the phonon number and its square, of the displacement, and of the spin correlation:

```wl
plotexpv[number[(d[#1, 1, #2] + d[#1, 2, #2])/Sqrt[2] &]]
plotexpv[phononnumber[Nph]]
plotexpv[pow[phononnumber[Nph], 2]]
plotexpv[displ]
plotexpv[spinspin[d[1], d[2]]]
```
