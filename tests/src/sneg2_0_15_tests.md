# Checks of scalar markers, division by constants, and Zeroonvac (SNEG 2.0.15)

Each comparison is expected to give `True`. Since SNEG 2.0.16 the marker `scalar` is not removed automatically; where an expression is compared with a form without the marker, it is removed with `rulestripscalar`.


```wl
snegfermionoperators[a, b, c]
snegrealconstants[x];
snegcomplexconstants[z];
```

```wl
sum[x, {q}] == x sum[1, {q}]
```

```wl
der[a[] + b[], d] == 0
der[sum[a[], {q}], d] == a[] der[sum[1, {q}], d]
der[sum[a[q], {q}], d] == der[sum[a[q], {q}], d]
der[sum[x a[q], {q}], d] == der[sum[x a[q], {q}], d]
```

```wl
nc[a[]/x, b[], c[]] == (a[]\[CenterDot]b[]\[CenterDot]c[])/x
nc[a[], b[]/x, c[]] == (a[]\[CenterDot]b[]\[CenterDot]c[])/x
nc[a[], b[], c[]/x] == (a[]\[CenterDot]b[]\[CenterDot]c[])/x
```

```wl
vev[a[]] == vev[a[]]
vev[a[]/x] == vev[a[]]/x
conj[a[CR, UP]/x] == a[AN, UP]/x
conj[a[CR, UP]/z] == a[AN, UP]/Conjugate[z]
```

```wl
sum[a[CR, q]/(2 f[q] + 2 g[q]), {q}] == 
 1/2 sum[a[CR, q]/(f[q] + g[q]), {q}]
sum[a[CR]/(2 f[q] + 2 g[q]), {q}] == 
 1/2 a[CR] sum[1/(f[q] + g[q]), {q}]
```

```wl
nc[a[] scalar[x + 1/x], b[], c[]] == 
 a[]\[CenterDot]b[]\[CenterDot]c[] scalar[1/x + x]
nc[a[], b[] scalar[x + 1/x], c[]] == 
 a[]\[CenterDot]b[]\[CenterDot]c[] scalar[1/x + x]
nc[a[], b[], c[] scalar[x + 1/x]] == 
 a[]\[CenterDot]b[]\[CenterDot]c[] scalar[1/x + x]
```

```wl
conj[scalar[x + 1/x] a[CR, q]] == a[AN, q] scalar[1/x + x]
```

```wl
vev[scalar[1/x + x] nc[d[CR, q], d[AN, q]]] == 
 scalar[1/x + x] vev[d[0, q]\[CenterDot]d[1, q]]
```

```wl
sum[scalar[x + 1/x], {q}] == scalar[1/x + x] sum[1, {q}]
expr = sum[scalar[q + 1/x], {q}] /. rulestripscalar;
expr == sum[q + 1/x, {q}]
sumExpand[expr] == sum[1, {q}]/x + sum[q, {q}]
```

```wl
expr = sum[scalar[1/q + x] scalar[q], {q}] /. rulestripscalar;
expr == sum[q (1/q + x), {q}]
Expand[expr] == sum[q (1/q + x), {q}]
sumExpand[expr] == sum[1, {q}] + x sum[q, {q}]
(expr /. ruleExpandUnderSum) == sum[1 + q x, {q}]
```

```wl
sumCollect[ sum[a[q], {q}] + sum[b[q], {q}] ] == sum[a[q] + b[q], {q}]
sumCollect[ 2 sum[a[q], {q}] + sum[b[q], {q}] ] == sum[2 a[q] + b[q], {q}]
sumCollect[ 2 sum[a[q], {q}] + 2 sum[b[q], {q}] ] == sum[2 a[q] + 2 b[q], {q}]
sumCollect[  sum[a[q], {q}] + 2 sum[b[q], {q}] ] == sum[a[q] + 2 b[q], {q}]
sumCollect[ x sum[a[q], {q}] + sum[b[q], {q}] ] == sum[x a[q] + b[q], {q}]
sumCollect[ x sum[a[q], {q}] + x sum[b[q], {q}] ] == sum[x a[q] + x b[q], {q}]
sumCollect[  sum[a[q], {q}] + x sum[b[q], {q}] ] == sum[a[q] + x b[q], {q}]
```

```wl
Zeroonvac[a[] + b[]] == Zeroonvac[a[]] + Zeroonvac[b[]]
Zeroonvac[x b[]] == x Zeroonvac[b[]]
Zeroonvac[scalar[x] b[]] == scalar[x] Zeroonvac[b[]]
Zeroonvac[sum[a[q], {q}]] == sum[If[q == 1, 0, a[q]], {q}]
Zeroonvac[nc[a[CR], b[CR]]] == nc[a[CR], b[CR]]
Zeroonvac[a[CR]] == a[CR]
Zeroonvac[nc[a[CR], b[AN]]] == 0
Zeroonvac[a[AN]] == 0
Zeroonvac[x] == x
```
