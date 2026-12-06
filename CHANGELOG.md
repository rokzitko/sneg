# SNEG change log

Summary of changes by release. The full notes of each release are on the
[GitHub releases page](https://github.com/rokzitko/sneg/releases). Changes
before 2015 are listed in [`ChangeLog.OLD`](ChangeLog.OLD).

## Unreleased

- `vev` of a product of boson creation operators, such as
  `vev[nc[a[CR], a[CR]]]`, is 0; before, the product was returned
  unevaluated unless it ended with an annihilation operator.
- `vev` of a product of boson and fermion operators is the product of the
  expectation values of its boson and fermion parts. Before, some of these
  products were returned unevaluated, e.g. `vev[nc[a[AN], c[CR, 1, UP]]]`,
  and `vevwick` left unevaluated cross terms between boson and Fermi-sea
  operators.
- `matrixrepresentationvcsparse` accepts operators with inexact
  coefficients. Before, a basis state annihilated by such an operator
  produced the message `SparseArray::drnk`.
- `LICENSE` contains the text of version 2 of the GNU General Public
  License, in agreement with the license statements in the source files,
  `PacletInfo.wl`, and `CITATION.cff` (GPL-2.0-or-later). Before, it
  contained the text of version 3.
- `quickISObasis`, `quickISOSZbasis`, and `quickSU2basis` use the phase
  exponent 0 for a level without a value of `nnop`, as intended. Before,
  in Mathematica 12.2 and later the undefined `nnop[c[i]]` entered the
  basis states, which could then not be simplified.
- `sumCluster` gives the correct site labels for real-space sums with
  lattice-vector displacements in more than one dimension, e.g.
  `sumCluster[sum[hop[f[R], f[R + a1]], {R}], {2, 2}, {a1 -> {1, 0}}]`.
  Before, the displacement was added to each component of the site, which
  produced malformed labels such as `f[AN, {{1, 0}, {1, 0}}]`. Results in
  one dimension and for momentum-space expressions without free momenta
  are unchanged. In more than one dimension, lattice vectors and free
  momenta without components in the rules now give the message
  `sumCluster::vector` instead of a wrong label.
- `schriefferwolff` with a projector rule `{c, f}` multiplies every term of
  the result by the local projectors of the sites on which that term acts,
  as documented. Before, number-operator terms of bonds in different
  directions, e.g. along `a1` and `a2`, also carried the projectors of the
  sites of the other bonds. The two forms agree in the projected subspace;
  results for a single bond direction are unchanged.
- `schriefferwolff` with a projector of explicit modes no longer produces
  `Part::partw` messages for operators without indexes, such as the boson
  operator `a[CR]`. The results were correct.
- `contraction`, `wick`, `vevwick`, `vevwick2`, and `vevwicknew` evaluate
  products that contain fermionic operators of a family with
  `ordering[c] = NONE` together with operators of an ordered family
  (`EMPTY` or `SEA`): operators of different families have zero
  contraction, as documented. Before, the contraction of such a pair was
  returned as an unevaluated `vev`, e.g. with `ordering[c] = NONE`,
  `vevwick[nc[c[AN, 1], d[AN, 1], d[CR, 1], c[CR, 1]]]` gave
  `1 - vev[nc[c[AN, 1], d[CR, 1]]] vev[nc[d[AN, 1], c[CR, 1]]]` instead
  of 1.
- `SnegSimplify` and `SnegFullSimplify` return results from which
  `ReleaseHold` gives back the expression also for products of operators
  on two orbitals of the same operator with symbolic indexes, such as
  `spinspin[c[k], c[q]]`, `chargecharge[c[k], c[q]]`, and
  `sum[J spinspin[c[k], c[q]], {k, q}]`. These products contain terms with
  `KroneckerDelta[k, q]` and fewer operators. Before, these terms were
  kept next to the held form, so that they were counted twice:
  `ReleaseHold[SnegSimplify[spinspin[c[k], c[q]]]]` differed from
  `spinspin[c[k], c[q]]` by
  `3/4 KroneckerDelta[k, q] (nc[c[CR, k, DO], c[AN, q, DO]] + nc[c[CR, k, UP], c[AN, q, UP]])`.
  Now `SnegSimplify[J spinspin[c[k], c[q]]]` is
  `J HoldForm[spinspin[c[k], c[q]]]`. Results for numerical indexes and
  for orbitals of different operators are unchanged.

## 2.2.2 (2026-12-04)

[Release notes](https://github.com/rokzitko/sneg/releases/tag/v2.2.2)

- Open systems: `lindbladadjoint`, `lindbladclosure`, and `lindbladmatrix`
  for the Lindblad master equation. See
  [`README_lindblad.md`](README_lindblad.md).
- **Behavior change.** Operators declared with
  `snegspinlessfermionoperators[f]` carry no spin index: `number[f[1]]` is
  `nc[f[CR, 1], f[AN, 1]]`, and `hop`, `basis`, `makebasis`, the basis
  constructors, `quadraticform`, `blochhamiltonian`, `bdghamiltonian`,
  `clusterhop`, `bogoliubovrules`, and `jordanwigner` use the same form.
  Up to 2.2.1 these functions appended the spin index 0, which was hidden in
  output, so that a hand-written `f[CR, 1]` differed from the operator in
  `number[f[1]]` (issue #5). Code that writes the index explicitly,
  `f[CR, 1, 0]`, must drop it, or declare the operator with
  `snegfermionoperators[{f, 0}]`, which keeps the spin index 0 and now shows
  it in output.
- `thermalaverage` and `lehmann` work for a single fermion mode.
- `sum[scalar[x], {q}]` with a summand that does not depend on the summation
  index gives `scalar[x] sum[1, {q}]`; in 2.0.24 to 2.2.1 the evaluation
  ended at `$IterationLimit`.
- `vevwick` leaves a product unevaluated if it contains a factor that is
  not an operator, such as a symbol that has not been declared as a
  constant; before, the factor was dropped and the product gave 0. As a
  consequence, `matrixrepresentationop` and `scalarproductop` no longer
  omit the terms of an operator whose coefficient is an undeclared symbol;
  the matrix elements are returned unevaluated and evaluate when the
  symbol is replaced by a number.
- `rulesumCollectKD` (introduced in 2.1), `QSpseudospin`, and
  `qsbasisBadOps` are public symbols again; they became private in 2.2.0.
  `qsbasisBadOps` is called by the QSZTZ basis of NRG Ljubljana.
- The example notebooks are generated from Markdown sources in
  `examples/src` with `examples/build-examples.wl`, evaluated with the
  current version and verified against their stored outputs; see
  `examples/README.md`. The notebooks `test-*.nb` are renamed
  (`baker_hausdorff`, `braket`, `formatted_output`, `simplifications`,
  `wick`). The notebooks in `tests` are generated and checked in the same
  way.
- `build-paclet.m` runs `test-sneg.m` and `examples/test-diagonalize.m`
  before packaging and stops if a suite fails. The argument `notests` skips
  the suites.
- The git hook `.githooks/pre-push` runs the same suites before a push.
  Enable it with `git config core.hooksPath .githooks`.

## 2.2.1 (2026-11-29)

[Release notes](https://github.com/rokzitko/sneg/releases/tag/v2.2.1)

- Tuple Kronecker deltas, scalar conjugation of delta and step functions,
  and declared positivity are handled within the package. Loading SNEG
  preserves the built-in definitions and formatting of `KroneckerDelta`,
  `UnitStep`, and `Power`.
- `SimplifyKD` and `FullSimplifyKD` expand equal-length tuple deltas into
  component deltas. `SnegFullSimplify` uses the assumptions from
  `snegpositiveconstants`.
- `build-paclet.m publisher ID` builds a publisher-qualified paclet for the
  Wolfram Paclet Repository.
- Help pages, manual, and the Wick-theorem teaching notebook refreshed.

## 2.2.0 (2026-11-27)

[Release notes](https://github.com/rokzitko/sneg/releases/tag/v2.2.0)

- Momentum space and periodic lattices: `sneglatticeindexes`,
  `snegmomentumindexes`, `fourier`, `blochphase`, `blochhamiltonian`,
  `sumShift`, `sumMomentumCanonical`; finite periodic and twisted clusters
  with `fourierrules`, `clusterhop`, `sumCluster`, `momentumbasis`.
- Spin algebras: spin operators of declared size with automatic reduction,
  `spincomponents`, `spinclustermatrices`, `jordanwigner`,
  `holsteinprimakoff`, `schwingerbosons`, `abrikosov`, `spintensor`,
  `stevens`, `rotatespin`; Hubbard X-operators (`snegxoperators`,
  `xoperator`, `xtofermions`).
- Quadratic Hamiltonians: `quadraticform`, `bdghamiltonian`, `bogoliubov`
  (fermions and bosons), `bogoliubovrules`, `gaussianaverage`, `meanfield`,
  `meanfieldsolve`.
- Schrieffer-Wolff transformation: `schriefferwolff`, `eigenoperators`,
  `schriefferwolffmatrix`, `fermionstox`, `xtospin`.
- Equations of motion and Green's functions: `liouvillian`,
  `spectralmoments`, `eomclosure`, `greensfunction`, `thermalaverage`,
  `lehmann`.
- `snegtex` for LaTeX output.
- Help pages in the Wolfram Documentation Center, generated from `doc/src`;
  LaTeX manual *Second Quantization with SNEG*; teaching notebooks.
- Behavior changes: internal helper functions and the names of local and
  pattern variables moved from ``Sneg` `` to ``Sneg`Private` ``; spin
  operators are moved to the left of other operators in products; summation
  indexes created by automatic renaming inherit the declarations of the
  original index; `blochhamiltonian` returns `$Failed` for Hamiltonians with
  anomalous or linear terms.
- The regression scripts return a nonzero exit status on failure.

## 2.1.1 (2026-09-24)

- `matrixhop` for spin-dependent hopping with a 2 by 2 matrix. See
  [`README_matrixhop.md`](README_matrixhop.md).

## 2.1 (2026-08-01)

[Release notes](https://github.com/rokzitko/sneg/releases/tag/v2.1)

- Multi-mode phonons: `phononbasis[{N1, N2, ...}]`, mode-resolved phonon
  operators, `phononid`, fermion-phonon bases with several modes.
- Symbolic sums: `scalar`, `Zeroonvac`, differentiation, division, and
  conjugation of sums, `FactorSeparableSumCustom`, `rulesumFactor`,
  `rulesumCollectKD`, `sumCollectSimplifyKD`.
- Projectors `projectorE`, `projectorO`, `projectorEphi`, `projectorOphi`.
- Bosonic operators accept `ordering[op] = NONE`.
- Corrections to cross-head fermion ordering, Majorana anticommutators with
  several indexes and heads, Majorana-Grassmann signs, bosonic and mixed
  Wick pairings, and commutators between different spin-operator heads.
- Fock-space dimensions for spinless and arbitrary-spin fermions corrected;
  `qsbasis` and `qsbasisvc` reject unsupported operators.
- `matrixrepresentationvcfast` and `matrixrepresentationvcsparse` handle
  complex and prefactored basis states, rectangular bases, and symbolic
  overlaps.
- Installation as a Wolfram paclet; both ``Needs["sneg`"]`` and
  ``Needs["Sneg`"]`` load the package.

## 2.0.24 (2026-08-01)

[Release notes](https://github.com/rokzitko/sneg/releases/tag/v2.0.24)

- Last release of the 2.0 series, collecting the changes made since 2.0.0.
  The functional changes are described in the 2.1 notes.

## 2.0.0 (2022-04-19)

- First version on GitHub; new version numbering.
- `snegpositiveconstants`; fix in `snegrealconstants`.

## Versions 233 to 252 (2011 to 2015)

- 233: `snegspinlessfermionoperators`.
- 234: fix of the Majorana anticommutation relations.
- 236: fix of `scalarproductvc` for inexact complex zeros.
- 238 (4.11.2015): orthogonalization code; Mathematica 6 or newer required.
- 245: `ops2vc`.
- 246: `vevwicknew`, `allcombinations`.
- 252: internal renaming to silence a warning.
