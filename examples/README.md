# SNEG examples

The notebooks in this directory are generated from the Markdown sources in
[`src`](src). Each source consists of text and Wolfram Language code blocks;
the code is evaluated in order in a fresh kernel, and the notebook is
assembled from the source and the evaluated outputs, which are stored in
[`cache`](cache). Open a notebook in Mathematica with SNEG installed and
evaluate the cells in order; the first cell is ``Needs["sneg`"]``.

| Notebook | Subject |
|---|---|
| [`majorana_CAR.nb`](majorana_CAR.nb) | Anticommutation relations of Majorana operators |
| [`snegspinlessfermionoperator.nb`](snegspinlessfermionoperator.nb) | Spinless fermion operators and their index convention |
| [`bosons_non_ordered.nb`](bosons_non_ordered.nb) | Bosonic operators without automatic reordering |
| [`parafermions.nb`](parafermions.nb) | A parafermion algebra defined by transformation rules for `nc` |
| [`formatted_output.nb`](formatted_output.nb) | Formatted output of operator expressions |
| [`snegtoascii_asciitosneg.nb`](snegtoascii_asciitosneg.nb) | Conversion of expressions to ASCII strings and back |
| [`simplifications.nb`](simplifications.nb) | Rewriting expanded expressions with `SnegSimplify` and `SnegFullSimplify` |
| [`wick.nb`](wick.nb) | Wick's theorem, contractions, and vacuum expectation values |
| [`braket.nb`](braket.nb) | Dirac bra-ket notation combined with operator expressions |
| [`exponentials.nb`](exponentials.nb) | Exponential functions of bosonic operators |
| [`baker_hausdorff.nb`](baker_hausdorff.nb) | Baker-Hausdorff relations for operator exponentials |
| [`displacement_operators.nb`](displacement_operators.nb) | Identities for displacement operators (Bergeron et al., arXiv:1703.08443) |
| [`all_one-electron_levels.nb`](all_one-electron_levels.nb) | Occupancy of bonding and antibonding orbitals |
| [`spinoperators.nb`](spinoperators.nb) | Spin operators of fermion levels: SU(2) algebra and conserved quantities of the two-site Hubbard model |
| [`two_site_cluster.nb`](two_site_cluster.nb) | Matrices of the two-site Hubbard model in the $(Q, S)$ basis |
| [`two_spins.nb`](two_spins.nb) | Two coupled spins 1/2 in the bra-ket representation |
| [`anisotropic_spin_excitations.nb`](anisotropic_spin_excitations.nb) | Levels of a spin with magnetic anisotropy in a magnetic field |
| [`qszaddspinket.nb`](qszaddspinket.nb) | Basis of a fermion level coupled to a spin 3/2 |
| [`CoCu-chains.nb`](CoCu-chains.nb) | Single-particle levels of tight-binding Co-Cu chains |
| [`dqd-su4.nb`](dqd-su4.nb) | Double quantum dot with inter-dot repulsion: the generators of SU(4) |
| [`effective_hybridisation.nb`](effective_hybridisation.nb) | Two impurity orbitals: hybridisation matrix elements and a ring with magnetic flux |
| [`exactstudy-chain.nb`](exactstudy-chain.nb) | Triple quantum dot in series: spectrum as a function of the gate voltage |
| [`exchange.nb`](exchange.nb) | Two orbitals with exchange coupling: thermal averages and spectral functions by exact diagonalization |
| [`phonon_shift.nb`](phonon_shift.nb) | Displaced oscillator in a truncated phonon basis |
| [`phonons.nb`](phonons.nb) | Two-site Hubbard model with phonon-modulated hopping: thermal averages |
| [`sbmft.nb`](sbmft.nb) | Slave-boson representation of the electron operator |

`exchange.nb` and `phonons.nb` load the exact-diagonalization routines of
[`diagonalize.m`](diagonalize.m) from this directory.

Scripts:

* [`diagonalize.m`](diagonalize.m): routines for exact diagonalization,
  thermal averages, and spectral functions in a given basis, with the
  regression suite [`test-diagonalize.m`](test-diagonalize.m).
* [`schriefferwolff-plaquette.m`](schriefferwolff-plaquette.m): fourth-order
  Schrieffer-Wolff transformation of the Hubbard model on a four-site ring,
  compared with exact diagonalization.

Further worked examples with explanations are in
[`doc/notebooks`](../doc/notebooks) and in the manual.

## Building and checking

Run from the repository root:

```sh
wolframscript -file examples/build-examples.wl                 # evaluate changed sources, write the notebooks
wolframscript -file examples/build-examples.wl force phonons   # re-evaluate selected examples
wolframscript -file examples/build-examples.wl check           # re-evaluate all sources and compare with the caches
wolframscript -file doc/manual/test-notebook.wl examples/wick.nb   # evaluate the inputs of a built notebook and compare its outputs
```

The same commands with the argument `tests` process the notebooks of the
[`tests`](../tests) directory, which consist of comparisons that are expected
to give `True`:

```sh
wolframscript -file examples/build-examples.wl tests check
```

In the sources, write comments as text between the code blocks, not inside
the code, and use `#### ` for subsection headings.
