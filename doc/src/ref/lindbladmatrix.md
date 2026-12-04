---
keywords: Lindblad master equation, Liouvillian superoperator, density matrix, steady state, open quantum systems, vectorization
see also: lindbladadjoint, lindbladclosure, thermalaverage, lehmann, matrixrepresentationvcsparse
---
# lindbladmatrix

## Usage
- `lindbladmatrix[H, {{g1, L1}, {g2, L2}, ...}, {c[1], c[2], ...}]` returns the matrix of the Lindblad superoperator in the Fock space of the fermion modes.
- `lindbladmatrix[h, {{g1, l1}, {g2, l2}, ...}]` takes the Hamiltonian and the jump operators as matrices in any basis.

## Details
- The result is the sparse $d^2 \times d^2$ matrix $\mathcal L$ of $\dot\rho = -i[H, \rho] + \sum_k \gamma_k \left( L_k \rho L_k^\dagger - \tfrac12 \{L_k^\dagger L_k, \rho\} \right)$ acting on the density matrix flattened row by row: `Flatten[rho]` obeys $d\,\mathrm{vec}(\rho)/dt = \mathcal L\,\mathrm{vec}(\rho)$, and `ArrayReshape[v, {d, d}]` recovers the matrix. Explicitly,
  $$\mathcal L = -i\,(H \otimes 1 - 1 \otimes H^T) + \sum_k \gamma_k \left[ L_k \otimes L_k^* - \tfrac12 (L_k^\dagger L_k) \otimes 1 - \tfrac12\, 1 \otimes (L_k^\dagger L_k)^T \right].$$
- In the operator form the modes are specified as in `thermalaverage`: `c` or `c[j...]` for fermion levels; the Fock space has dimension $d = 2^n$ for $n$ modes. The basis states $|n_1 n_2 \ldots n_n\rangle$ are ordered as binary numbers, $|0\ldots00\rangle, |0\ldots01\rangle, \ldots$, and the operators are represented by Jordan-Wigner matrices in the order of the modes. Only fermion modes are supported; for bosons, spins, or symmetry-adapted bases, construct the matrices (e.g. with `matrixrepresentationvcsparse` or `spinclustermatrices`) and use the matrix form.
- Stationary states are the null vectors of $\mathcal L$; the other eigenvalues have nonpositive real parts and give the relaxation rates.
- `lindbladmatrix::jump`, `lindbladmatrix::dim`, and `lindbladmatrix::mode` indicate unsupported input; `$Failed` is returned.

## Examples
### Basic Examples
A fermion level with particle gain and loss. In the basis $(|0\rangle, |1\rangle)$ the populations $\rho_{00}$, $\rho_{11}$ are the first and the last component:
```wl
snegspinlessfermionoperators[f];
snegrealconstants[e, gin, gout];
lv = lindbladmatrix[e number[f[]], {{gin, f[CR]}, {gout, f[AN]}}, {f[]}];
lv // Normal // MatrixForm
```
The stationary density matrix has the occupation $\gamma_\mathrm{in}/(\gamma_\mathrm{in} + \gamma_\mathrm{out})$:
```wl
rho = ArrayReshape[First[NullSpace[Normal[lv]]], {2, 2}];
Simplify[rho/Tr[rho]]
```

### Scope
The matrix form with the Pauli matrices of a two-level system, for decay with the rate 1 and a resonant drive. The spectrum contains the stationary state and three decaying modes:
```wl
h = PauliMatrix[1]/2;
lv = lindbladmatrix[h, {{1, {{0, 0}, {1, 0}}}}];
Eigenvalues[N[Normal[lv]]] // Chop
```

### Applications
Two interacting sites with a particle source on site 1 and a drain on site 2. The populations of the stationary state in the basis $(|00\rangle, |01\rangle, |10\rangle, |11\rangle)$:
```wl
snegspinlessfermionoperators[f];
h = -hop[f[1], f[2]] + 2 nc[number[f[1]], number[f[2]]];
jumps = {{1/2, f[CR, 1]}, {1/2, f[AN, 2]}};
lv = lindbladmatrix[h, jumps, {f[1], f[2]}];
rho = ArrayReshape[First[NullSpace[Normal[lv]]], {4, 4}];
p = Diagonal[rho/Tr[rho]]
```
The current into the system, $\gamma (1 - \langle n_1\rangle)$, equals the current out of it, $\gamma \langle n_2\rangle$:
```wl
{1 - (p[[3]] + p[[4]]), p[[2]] + p[[4]]}/2
```

### Properties & Relations
The trace is conserved: the flattened identity matrix is a left null vector of $\mathcal L$:
```wl
snegfermionoperators[c];
lv = lindbladmatrix[hubbard[c[]], {{1, c[AN, UP]}, {2, c[AN, DO]}}, {c[]}];
Union[Flatten[IdentityMatrix[4]] . Normal[lv]]
```

### Possible Issues
The operator form does not accept boson modes, whose Fock space is infinite:
```wl
snegbosonoperators[a];
lindbladmatrix[number[a[]], {{1, a[AN]}}, {a[]}]
```
