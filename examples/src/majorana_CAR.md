# Anticommutation relations of Majorana operators

Majorana operators declared with `snegmajoranaoperators` are Hermitian and obey $\{\gamma_i, \gamma_j\} = \delta_{ij}$, so that $\gamma_i^2 = 1/2$. Operators with different symbols anticommute and are sorted by `nc`:

```wl
snegmajoranaoperators[w1, w2];
nc[w1, w1]
anticommutator[w1, w1]
nc[w1, w2]
nc[w2, w1]
anticommutator[w1, w2]
```

Majorana operators with an index. For symbolic indexes the anticommutator is a Kronecker delta:

```wl
snegmajoranaoperators[w];
snegfreeindexes[j1, j2, q1, q2];
nc[w[q1], w[q1]]
anticommutator[w[q1], w[q1]]
nc[w[q1], w[q2]]
nc[w[q2], w[q1]]
anticommutator[w[q1], w[q2]]
```
