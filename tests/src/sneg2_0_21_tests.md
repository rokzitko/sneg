# Checks of collecting Kronecker deltas in sums (SNEG 2.0.21)

Each comparison is expected to give `True`.


```wl
snegfreeindexes[i, j, k, l];
```

```wl
s = sum[f[i, j] KroneckerDelta[i, j], {i, j}];
expr = sumSimplifyKD[s];
expr == sum[f[j, j], {j}]
```

```wl
s = sum[(f[i, j] KroneckerDelta[i, j] + 
     g[i, j] KroneckerDelta[i, j]), {i, j}];
expr = sumSimplifyKD[s];
expr == sum[f[j, j], {j}] + sum[g[j, j], {j}]
```

```wl
s = sum[(f[i, j] KroneckerDelta[i, j] + 
      g[i, j] KroneckerDelta[i, j]) h[i, j], {i, j}];
expr = sumSimplifyKD[s];
expr == sum[
  h[i, j]  (f[i, j]  KroneckerDelta[i, j] + 
     g[i, j]  KroneckerDelta[i, j]), {i, j}]
expr = expr /. rulesumCollectKD;
expr == sum[(f[i, j] + g[i, j])  h[i, j]  KroneckerDelta[i, j], {i, j}]
expr = sumSimplifyKD[expr];
expr == sum[(f[j, j] + g[j, j]) h[j, j], {j}]
sumCollectSimplifyKD[s] == sum[(f[j, j] + g[j, j]) h[j, j], {j}]
```
