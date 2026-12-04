# Open systems: Lindblad equations of motion

SNEG derives the equations of motion of operators for the Lindblad master
equation, closes them when the generated operators span a finite set, and
constructs the matrix of the Lindblad superoperator for finite systems.

## Conventions

The density operator obeys the Markovian master equation ($\hbar = 1$)

$$\dot\rho = -i[H, \rho] + \sum_k \gamma_k \left( L_k \rho L_k^\dagger -
\tfrac12 \{L_k^\dagger L_k, \rho\} \right),$$

with a time-independent Hamiltonian $H$, jump operators $L_k$, and rates
$\gamma_k \ge 0$. The jump operators are given as a list of pairs
`{{g1, L1}, {g2, L2}, ...}`. Expectation values $\langle A\rangle =
\mathrm{Tr}(A\rho)$ follow from the adjoint (Heisenberg-picture) equation

$$\frac{d\langle A\rangle}{dt} = \langle \dot A\rangle,\qquad
\dot A = i[H, A] + \sum_k \gamma_k \left( L_k^\dagger A L_k -
\tfrac12 \{L_k^\dagger L_k, A\} \right).$$

This form is valid for fermionic, bosonic, and spin jump operators and for
observables of either fermion parity. Declare the rates and the parameters
of $H$ as constants (e.g. `snegrealconstants`); `lindbladclosure` requires
this to identify the coefficients of the operator monomials.

* `lindbladadjoint[A, H, jumps]` returns $\dot A$.
* `lindbladclosure[A, H, jumps]` returns `{ops, M, a}`: the operator
  monomials generated from $A = a\cdot O$ and the matrix $M$ of the closed
  equations $d\langle O_i\rangle/dt = \sum_j M_{ij}\langle O_j\rangle$. The
  identity operator is the monomial `1`, with $\langle 1\rangle = 1$.
* `lindbladmatrix[H, jumps, modes]` returns the sparse matrix $\mathcal L$ of
  the superoperator in the Fock space of fermion modes, for the density
  matrix flattened row by row, $d\,\mathrm{vec}(\rho)/dt = \mathcal
  L\,\mathrm{vec}(\rho)$; `lindbladmatrix[h, jumps]` takes matrices in any
  basis.

## Damped harmonic oscillator

An oscillator coupled to a bath with the mean occupation $\bar n$:

```wl
snegbosonoperators[a];
snegrealconstants[w, g, nb];
jumps = {{g (nb + 1), a[AN]}, {g nb, a[CR]}};
Simplify[lindbladadjoint[number[a[]], w number[a[]], jumps]]
(* g (nb - a^dagger a) *)
Simplify[lindbladadjoint[a[AN], w number[a[]], jumps]]
(* -(g/2 + I w) a *)
```

The occupation relaxes to $\bar n$ at the rate $\gamma$ and the amplitude
decays at the rate $\gamma/2$.

## Bloch equations

A two-level system with energy relaxation and pure dephasing:

```wl
snegspinoperators[{S, 1/2}];
snegrealconstants[w, g, gp];
jumps = {{g, S[5]}, {gp, S[3]}};      (* S^-, S^z *)
Simplify[lindbladadjoint[S[5], w S[3], jumps]]   (* -((g + gp)/2 + I w) S^- *)
Simplify[lindbladadjoint[S[3], w S[3], jumps]]   (* -g (S^z + 1/2) *)
```

With the jump operator $S^z$ at the rate $\gamma_\phi$, the transverse
relaxation rate is $1/T_2 = \gamma/2 + \gamma_\phi/2$.

## Closed equations and steady states

A fermion level with particle gain and loss:

```wl
snegspinlessfermionoperators[f];
snegrealconstants[e, gin, gout];
{ops, m, a} = lindbladclosure[number[f[]], e number[f[]],
  {{gin, f[CR]}, {gout, f[AN]}}]
(* {{f^dagger f, 1}, {{-gin - gout, gin}, {0, 0}}, {1, 0}} *)
Solve[First[m . {n, 1}] == 0, n]     (* n -> gin/(gin + gout) *)
```

The equations close for Hamiltonians quadratic in fermion or boson operators
with jump operators linear in them, and for every system with a finite number
of fermion modes or spins. Otherwise the hierarchy may not terminate;
`"MaxOperators"` bounds the number of operators, and `lindbladclosure::open`
is issued when the bound is reached.

## Superoperator matrix

```wl
lv = lindbladmatrix[e number[f[]], {{gin, f[CR]}, {gout, f[AN]}}, {f[]}];
rho = ArrayReshape[First[NullSpace[Normal[lv]]], {2, 2}];
Simplify[rho/Tr[rho]]
(* {{gout/(gin + gout), 0}, {0, gin/(gin + gout)}} *)
```

Stationary states are null vectors of $\mathcal L$; the remaining
eigenvalues give the relaxation rates. For $n$ fermion modes the basis
states $|n_1 \ldots n_n\rangle$ are ordered as binary numbers. For bosons,
spins, or symmetry-adapted bases, construct the matrices of $H$ and $L_k$
(e.g. with `matrixrepresentationvcsparse` or `spinclustermatrices`) and use
`lindbladmatrix[h, {{g1, l1}, ...}]`.

## Scope

* Markovian master equations with time-independent Hamiltonian and rates.
* Explicit modes; symbolic sums are not supported in `lindbladclosure`.
* The operator form of `lindbladmatrix` supports fermion modes only.
