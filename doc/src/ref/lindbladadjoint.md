---
keywords: Lindblad master equation, open quantum systems, dissipation, adjoint master equation, Heisenberg picture, jump operators, damping, dephasing
see also: lindbladclosure, lindbladmatrix, liouvillian, eomclosure, komutator, conj
---
# lindbladadjoint

## Usage
- `lindbladadjoint[A, H, {{g1, L1}, {g2, L2}, ...}]` returns the time derivative of the operator *A* in the Heisenberg picture for the Lindblad master equation with the Hamiltonian *H*, jump operators $L_k$ and rates $\gamma_k$.

## Details
- The density operator obeys $\dot\rho = -i[H, \rho] + \sum_k \gamma_k \left( L_k \rho L_k^\dagger - \tfrac12 \{L_k^\dagger L_k, \rho\} \right)$, with $\hbar = 1$. The result is the operator
  $$\dot A = i[H, A] + \sum_k \gamma_k \left( L_k^\dagger A L_k - \tfrac12 \{L_k^\dagger L_k, A\} \right),$$
  so that $d\langle A\rangle/dt = \langle \dot A \rangle$.
- The expression holds for fermionic, bosonic, and spin jump operators and for observables of either fermion parity; no additional signs appear for odd operators.
- With the empty list `{}` the result is $i[H, A]$. The parameters of *H* should be declared as constants (e.g. `snegrealconstants`), so that they are factored out of operator products.
- The master equation is Markovian, with time-independent *H* and rates. Symbolic sums are not expanded; give explicit modes.
- If the jump operators are not a list of pairs, `lindbladadjoint::jump` is issued and `$Failed` is returned.

## Examples
### Basic Examples
A harmonic oscillator coupled to a thermal bath with the mean occupation $\bar n$. The occupation relaxes to $\bar n$ at the rate $\gamma$, and the amplitude decays at the rate $\gamma/2$:
```wl
snegbosonoperators[a];
snegrealconstants[w, g, nb];
jumps = {{g (nb + 1), a[AN]}, {g nb, a[CR]}};
Simplify[{lindbladadjoint[number[a[]], w number[a[]], jumps], lindbladadjoint[a[AN], w number[a[]], jumps]}]
```

### Scope
Bloch equations of a two-level system with energy relaxation (rate $\gamma$) and pure dephasing by the jump operator $S^z$ (rate $\gamma_\phi$): $\langle S^-\rangle$ decays at the rate $(\gamma + \gamma_\phi)/2$ and $\langle S^z\rangle$ relaxes to $-1/2$ at the rate $\gamma$:
```wl
snegspinoperators[{S, 1/2}];
snegrealconstants[w, g, gp];
jumps = {{g, S[5]}, {gp, S[3]}};
Simplify[{lindbladadjoint[S[5], w S[3], jumps], lindbladadjoint[S[3], w S[3], jumps]}]
```
A fermion level with particle gain and loss:
```wl
snegspinlessfermionoperators[f];
snegrealconstants[e, gin, gout];
Simplify[lindbladadjoint[number[f[]], e number[f[]], {{gin, f[CR]}, {gout, f[AN]}}]]
```

### Properties & Relations
The identity operator is conserved, which expresses the conservation of the trace of the density operator:
```wl
snegbosonoperators[a];
snegrealconstants[w, g];
lindbladadjoint[1, w number[a[]], {{g, a[AN]}}]
```
Without jump operators the result is $i[H, A] = -i\,[A, H]$, the second element of `liouvillian[A, H, 1]` times $-i$:
```wl
snegfermionoperators[c];
snegrealconstants[t];
h = -t hop[c[1], c[2]];
Expand[lindbladadjoint[c[AN, 1, UP], h, {}] + I liouvillian[c[AN, 1, UP], h, 1][[2]]]
```

### Possible Issues
An undeclared parameter of the Hamiltonian is treated as a noncommuting object and is not factored out of the products. Declare it as a constant:
```wl
snegbosonoperators[a];
lindbladadjoint[a[AN], w number[a[]], {{1, a[AN]}}]
```
```wl
snegrealconstants[w];
lindbladadjoint[a[AN], w number[a[]], {{1, a[AN]}}]
```
