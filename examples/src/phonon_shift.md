# Displaced oscillator in a truncated phonon basis

A phonon mode is represented in the basis of number states $|0\rangle, \ldots, |N_{ph}\rangle$. The operators `phononnumber`, `phononx`, `phononplus`, and `phononminus` are sums of $|n\rangle\langle n'|$ in this truncated space; `phononx` is the displacement $a + a^\dagger$.

```wl
Nph = 5;
snegrealconstants[omega, p];
n = phononnumber[Nph]
```

```wl
x = phononx[Nph]
```

Matrix of the Hamiltonian $H = \omega\, n + p\, x$ of an oscillator in a constant force:

```wl
kets = Table[ket[i], {i, 0, Nph}];
H = omega n + p x;
ham = Outer[(nc[conj[#1], H, #2] // Expand) &, kets, kets];
MatrixForm[ham]
```

Ground state for $\omega = 1$, $p = 0.1$:

```wl
param = {omega -> 1, p -> 0.1};
h = ham /. param;
{val, vec} = Transpose@Sort@Transpose@Eigensystem[h];
gs = vec[[1]] . kets
```

Displacement in the ground state. In the full space the oscillator is displaced by $\langle x\rangle = -2p/\omega$ and the ground-state energy is $-p^2/\omega$:

```wl
{nc[conj[gs], x, gs], val[[1]]}
```

In the truncated space the product $a^\dagger a$ of the ladder operators equals the number operator:

```wl
phononplus[Nph]~nc~phononminus[Nph] == phononnumber[Nph]
```
