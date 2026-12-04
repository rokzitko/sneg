# Checks of the simplification of Kronecker deltas in sums (SNEG 2.0.18)

Sums with Kronecker deltas before and after `sumSimplifyKD`, and their vacuum expectation values. The number of values of a summation index is `n`.


```wl
snegfermionoperators[c];
snegfreeindexes[i, j];
snegrealfunctions[f, g];
snegrealconstants[n];
```

```wl
sum[nc[c[CR, i, UP], c[AN, j, UP]], {i, j}]
```

```wl
sum[0, {i}] == 0
```

```wl
sum[1, {_}] = n;
```

```wl
sum[KroneckerDelta[i, j] nc[c[CR, i, UP], c[AN, j, UP]], {i, j}]
sumSimplifyKD[%]
```

```wl
sum[KroneckerDelta[i, j] nc[c[CR, i, UP], c[AN, j, UP]] + 
  nc[c[CR, j, DO], c[AN, j, DO]], {i, j}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[KroneckerDelta[j, i] nc[c[CR, i, UP], c[AN, j, UP]] + 
  nc[c[CR, j, DO], c[AN, j, DO]], {i, j}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[KroneckerDelta[j, i] nc[c[CR, i, UP], c[AN, j, UP]] + 
  KroneckerDelta[i, j] nc[c[CR, j, DO], c[AN, j, DO]], {i, j}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[f[i, j] KroneckerDelta[j, i] nc[c[CR, i, UP], c[AN, j, UP]] + 
  f[i, j] KroneckerDelta[i, j] nc[c[CR, j, DO], c[AN, j, DO]], {i, 
  j}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[f[i, j] KroneckerDelta[j, i]] nc[c[CR, i, UP], 
   c[AN, j, UP]], {i, j}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[f[i, j] KroneckerDelta[j, i]] nc[c[CR, i, UP], 
    c[AN, j, UP]] + 
  scalar[f[i, j] KroneckerDelta[i, j]] nc[c[CR, j, DO], 
    c[AN, j, DO]], {i, j}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[f[i, j, k] KroneckerDelta[j, i]] nc[c[CR, i, UP], 
    c[AN, j, UP]] + 
  scalar[f[i, j, k] KroneckerDelta[i, k]] nc[c[CR, j, DO], 
    c[AN, j, DO]], {i, j, k}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[f[i, j, k] KroneckerDelta[j, i]] nc[c[CR, i, UP], 
    c[AN, j, UP]] + c[CR, k, UP], {i, j, k}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[
   f[i, j, k] KroneckerDelta[j, i] + 
    f[i, j, k] KroneckerDelta[i, k]] nc[c[CR, i, UP], 
   c[AN, j, UP]], {i, j, k}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[f[i, j, k]/g[i, j, k] KroneckerDelta[j, i]] nc[
   c[CR, i, UP], c[AN, j, UP]], {i, j, k}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[(f[i, j, k] KroneckerDelta[j, i] + 
      f[i, j, k] KroneckerDelta[i, k])/g[i, j, k]] nc[c[CR, i, UP], 
   c[AN, j, UP]], {i, j, k}]
sumSimplifyKD[%]
vev[%]
```

```wl
sum[scalar[
    f[i, j, k] KroneckerDelta[j, i] + 
     f[i, j, k] KroneckerDelta[i, k]] nc[c[CR, i, UP], c[AN, j, UP]] +
   c[CR, k, UP], {i, j, k}]
sumSimplifyKD[%]
vev[%]
```
