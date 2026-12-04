---
keywords: Lindblad master equation, open quantum systems, moment equations, closed equations of motion, steady state, relaxation rates
see also: lindbladadjoint, lindbladmatrix, eomclosure, greensfunction
---
# lindbladclosure

## Usage
- `lindbladclosure[A, H, {{g1, L1}, {g2, L2}, ...}]` returns `{ops, M, a}` such that `A == a.ops` and the Lindblad equations of motion of the operators `ops` are $\dot O_i = \sum_j M_{ij} O_j$.

## Details
- `ops` is the list of distinct normal-ordered operator monomials generated from *A* by repeated application of `lindbladadjoint`. The expectation values obey the linear equations $d\langle \mathbf O\rangle/dt = M \langle \mathbf O\rangle$.
- Constant terms appear through the identity operator, which is the monomial `1` with a vanishing row of $M$ and $\langle 1 \rangle = 1$. The stationary expectation values solve $M \langle \mathbf O\rangle = 0$ with this condition, and the eigenvalues of $M$ are the relaxation rates and frequencies of the operators in `ops`.
- The equations close for Hamiltonians that are quadratic in fermion or boson operators with jump operators that are linear in them, and for every system of a finite number of fermion modes or spins. For other systems the hierarchy may not terminate.
- *A*, *H*, and the jump operators must be free of symbolic `sum`. The rates and the parameters of *H* must be numbers or declared constants (e.g. `snegrealconstants`); otherwise `eomclosure::term` is issued, because the coefficients of the monomials cannot be identified.

| `"MaxOperators"` | `100` | stop with `lindbladclosure::open` and `$Failed` if a further distinct monomial is required; reaching the limit is not a decoupling approximation |

## Examples
### Basic Examples
A fermion level with particle gain (rate $\gamma_\mathrm{in}$) and loss (rate $\gamma_\mathrm{out}$). The occupation obeys $\dot n = \gamma_\mathrm{in} - (\gamma_\mathrm{in} + \gamma_\mathrm{out})\,n$:
```wl
snegspinlessfermionoperators[f];
snegrealconstants[e, gin, gout];
{ops, m, coef} = lindbladclosure[number[f[]], e number[f[]], {{gin, f[CR]}, {gout, f[AN]}}]
```
The stationary occupation $\gamma_\mathrm{in}/(\gamma_\mathrm{in} + \gamma_\mathrm{out})$ follows from the first row with $\langle 1\rangle = 1$:
```wl
Solve[First[m . {n, 1}] == 0, n]
```

### Applications
Two sites with hopping $t$, a particle source on site 1 and a drain on site 2. The closed set contains the occupations and the bond operators:
```wl
snegspinlessfermionoperators[f];
snegrealconstants[t, g];
{ops, m, coef} = lindbladclosure[number[f[1]], -t hop[f[1], f[2]], {{g, f[CR, 1]}, {g, f[AN, 2]}}];
ops
```
Stationary occupations and the relaxation rates for $t = 1$, $\gamma = 1$:
```wl
mn = m /. {t -> 1, g -> 1};
vars = ReplacePart[Array[x, Length[ops]], FirstPosition[ops, 1, Null, {1}] -> 1];
{vars /. First[Solve[Thread[mn . vars == 0], DeleteCases[vars, 1]]], Eigenvalues[mn]}
```

### Properties & Relations
The rows of $M$ are the images of the operators under `lindbladadjoint`:
```wl
snegbosonoperators[a];
snegrealconstants[w, g, nb];
jumps = {{g (nb + 1), a[AN]}, {g nb, a[CR]}};
{ops, m, coef} = lindbladclosure[number[a[]], w number[a[]], jumps];
Expand[(lindbladadjoint[#, w number[a[]], jumps] & /@ ops) - m . ops]
```

### Possible Issues
An anharmonic oscillator with one-photon loss generates an infinite hierarchy of moments of the amplitude:
```wl
snegbosonoperators[a];
snegrealconstants[u, g];
lindbladclosure[a[AN], u nc[a[CR], a[CR], a[AN], a[AN]], {{g, a[AN]}}, "MaxOperators" -> 5]
```
