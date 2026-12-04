# Checks of the factorization of separable sums (SNEG 2.0.20)

Each comparison is expected to give `True`.


```wl
snegfreeindexes[i, j, k, l]
```

```wl
sum[1, {}] == 1
```

```wl
s = sum[1, {i}];
expr = s /. rulesumFactor;
expr == sum[1, {i}]
```

```wl
s = sum[1, {i, j}];
expr = s /. rulesumFactor;
expr == sum[1, {i}] sum[1, {j}]
```

```wl
s = sum[1, {i, k}];
expr = s /. rulesumFactor;
expr == sum[1, {i}] sum[1, {k}]
```

```wl
s = sum[1, {i, j, l}];
expr = s /. rulesumFactor;
expr == sum[1, {i}] sum[1, {j}] sum[1, {l}]
```

```wl
s = sum[1, {i, j, k, l}];
expr = s /. rulesumFactor;
expr == sum[1, {i}] sum[1, {j}] sum[1, {k}] sum[1, {l}]
```

```wl
s = sum[f[i], {i}];
expr = s /. rulesumFactor;
expr == sum[f[i], {i}]
```

```wl
s = sum[f[i, j], {i}];
expr = s /. rulesumFactor;
expr == sum[f[i, j], {i}]
```

```wl
s = sum[f[i], {i, j}];
expr = s /. rulesumFactor;
expr == sum[1, {j}] sum[f[i], {i}]
```

```wl
s = sum[f[i, j], {i, j}];
expr = s /. rulesumFactor;
expr == sum[f[i, j], {i, j}]
```

```wl
s = sum[f[i] g[j], {i, j}];
expr = s /. rulesumFactor;
expr == sum[f[i], {i}] sum[g[j], {j}]
```

```wl
s = sum[f[i] g[j] h[k], {i, j}];
expr = s /. rulesumFactor;
expr == h[k] sum[f[i], {i}] sum[g[j], {j}]
```

```wl
s = sum[f[i] g[j, k], {i, j}];
expr = s /. rulesumFactor;
expr == sum[f[i], {i}] sum[g[j, k], {j}]
```

```wl
s = sum[f[i] g[j, k] h[k, i], {i, j}];
expr = s /. rulesumFactor;
expr == sum[g[j, k], {j}] sum[f[i] h[k, i], {i}]
```

```wl
s = sum[f[i, k] g[j, l], {i, j}];
expr = s /. rulesumFactor;
expr == sum[f[i, k], {i}] sum[g[j, l], {j}]
```

```wl
s = sum[f[i, k] g[j, l] h[k, l], {i, j}];
expr = s /. rulesumFactor;
expr == h[k, l] sum[f[i, k], {i}] sum[g[j, l], {j}]
```

```wl
s = sum[f[i, k] g[j, l] KroneckerDelta[k, l], {i, j}];
expr = s /. rulesumFactor;
expr == KroneckerDelta[k, l] sum[f[i, k], {i}] sum[g[j, l], {j}]
```

```wl
s = sum[f[i] g[j] KroneckerDelta[i, j], {i, j}];
expr = s /. rulesumFactor;
expr == sum[f[i]  g[j]  KroneckerDelta[i, j], {i, j}]
```

```wl
s = sum[f[i], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[1, {j}] sum[1, {k}] sum[f[i], {i}]
```

```wl
s = sum[f[j], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[1, {i}] sum[1, {k}] sum[f[j], {j}]
```

```wl
s = sum[f[k], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[1, {i}] sum[1, {j}] sum[f[k], {k}]
```

```wl
s = sum[f[i] g[j], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[1, {k}] sum[f[i], {i}] sum[g[j], {j}]
```

```wl
s = sum[f[i] g[k], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[1, {j}] sum[f[i], {i}] sum[g[k], {k}]
```

```wl
s = sum[f[i] g[j] h[k], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[f[i], {i}] sum[g[j], {j}] sum[h[k], {k}]
```

```wl
s = sum[f[i, j] h[k], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[f[i, j], {i, j}] sum[h[k], {k}]
```

```wl
s = sum[f[i, k] h[j], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[f[i, k], {i, k}] sum[h[j], {j}]
```

```wl
s = sum[f[i, j, k], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[f[i, j, k], {i, j, k}]
```

```wl
s = sum[(f[i, j, k] + h[i, j]) g[k], {i, j, k}];
expr = s /. rulesumFactor;
expr == sum[g[k] (f[i, j, k] + h[i, j]), {i, j, k}]
expr = sumExpand[s] /. rulesumFactor;
expr == sum[f[i, j, k] g[k], {i, j, k}] + 
  sum[g[k], {k}] sum[h[i, j], {i, j}]
```
