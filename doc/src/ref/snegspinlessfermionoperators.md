---
keywords: spinless fermion, declaration, spin-polarized fermions, Kitaev chain, Jordan-Wigner, canonical anticommutation relations
see also: snegfermionoperators, snegbosonoperators, snegmajoranaoperators, fermionQ, spinof, number, hop, jordanwigner, quadraticform
---
# snegspinlessfermionoperators

## Usage
- `snegspinlessfermionoperators[f, g, ...]` declares *f*, *g*, ... as spinless fermion operators, which carry no spin index.

## Details
- The operators are fermions with canonical anticommutation relations and `spinof[f]` = 0. They are written as `f[CR, j, ...]` and `f[AN, j, ...]`; all indexes after `CR`/`AN` are orbital indexes.
- The functions that construct operators from a level, such as `number`, `hop`, `basis`, `makebasis`, `qszbasisvc`, `quadraticform`, `blochhamiltonian`, and `jordanwigner`, write the operators in the same form: `number[f[j]]` is `nc[f[CR, j], f[AN, j]]`.
- `snegfermionoperators[{g, 0}]` declares fermions of spin 0 that carry the spin index 0 as the last index, `g[CR, j, 0]`, as for any other spin *s*. The two declarations give different operator forms; the last declaration of a symbol applies.
- Up to SNEG 2.2.1, `snegspinlessfermionoperators[f]` was equivalent to `snegfermionoperators[{f, 0}]`: the constructors appended the spin index 0, which was hidden in output. Expressions written for those versions with an explicit index, `f[CR, j, 0]`, must drop the index or declare the operator with `snegfermionoperators[{f, 0}]`.
- See `snegfermionoperators` for the general properties of fermion operators.

## Examples
### Basic Examples
```wl
snegspinlessfermionoperators[f];
{spinof[f], number[f[1]], hop[f[1], f[2]]}
```
Anticommutation relations:
```wl
{antikomutator[f[AN, 1], f[CR, 1]], nc[f[CR, 1], f[CR, 1]]}
```

### Scope
The basis of a spinless level has two states:
```wl
snegspinlessfermionoperators[f];
basis[f[]]
```

### Applications
The Kitaev chain with three sites, $H = \sum_j [-t(f_j^\dagger f_{j+1} + \mathrm{h.c.}) + \Delta(f^\dagger_j f^\dagger_{j+1} + f_{j+1} f_j)] - \mu \sum_j n_j$; at $t = \Delta$, $\mu = 0$ the spectrum of Bogoliubov quasiparticles has a zero mode:
```wl
snegspinlessfermionoperators[f];
snegrealconstants[t, mu, Dl];
H = Sum[-t hop[f[j], f[j + 1]] + Dl (nc[f[CR, j], f[CR, j + 1]] + nc[f[AN, j + 1], f[AN, j]]), {j, 2}] - mu Sum[number[f[j]], {j, 3}];
First[bogoliubov[H /. {t -> 1, Dl -> 1, mu -> 0}, {f[1], f[2], f[3]}]]
```

### Possible Issues
The last index of a spinless operator is an orbital index. An operator written with an additional index 0 is a different operator:
```wl
snegspinlessfermionoperators[f];
{number[f[1]], antikomutator[f[AN, 1], f[CR, 1]], antikomutator[f[AN, 1], f[CR, 1, 0]]}
```
Fermions declared with spin 0 carry the spin index 0, which is shown in output:
```wl
snegfermionoperators[{g, 0}];
{number[g[1]] // InputForm, g[CR, 1, 0]}
```
