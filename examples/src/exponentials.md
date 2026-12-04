# Exponential functions of bosonic operators

Products of exponential functions of bosonic operators are combined by `nc` with the Baker-Campbell-Hausdorff relation $e^{A} e^{B} = e^{A + B + [A,B]/2}$, which holds if the commutator $[A, B]$ is a number.

```wl
snegrealconstants[\[Alpha], \[Beta]];
snegbosonoperators[b];
xp = \[Alpha] b[CR]
xm = \[Beta] b[AN]
```

The product $e^{\beta b} e^{\alpha b^\dagger}$ as a single exponential:

```wl
x = nc[Exp[xm], Exp[xp]]
x = Simplify[x]
```

Commutators with the ladder operators: $[b, x] = \alpha x$ and $[b^\dagger, x] = -\beta x$.

```wl
y = komutator[b[AN], x] // Expand
y == \[Alpha] x
```

```wl
nc[conj[x], y] // Simplify
```

```wl
z = komutator[b[CR], x] // Expand
z == -\[Beta] x
```

Similarity transformation with $e^{b^\dagger}$. The creation operator is unchanged:

```wl
nc[Exp[b[CR]], b[CR], Exp[-b[CR]]]
nc[b[CR], Exp[-b[CR]]]
nc[Exp[b[CR]], b[CR]]
```

The annihilation operator is shifted, $e^{b^\dagger} b\, e^{-b^\dagger} = b - 1$:

```wl
nc[Exp[b[CR]], b[AN], Exp[-b[CR]]]
nc[b[AN], Exp[-b[CR]]]
nc[Exp[b[CR]], b[AN]]
```
