# Formatted output of operator expressions

Original notebook: Rok Zitko, Mar 2007.

```wl
snegfermionoperators[c, f]
```

```wl
nc[a, b]
```

```wl
c[CR, UP]
```

```wl
c[CR, UP]
c[CR, DO]
c[AN, UP]
c[AN, DO]
c[x, y]
c[x, 1, y]
c[CR, y]
c[AN, y]
```

```wl
2 c[CR, UP]
```

```wl
-2 nc[c[CR, UP], c[CR, DO]]
```

```wl
-nc[c[CR, UP], c[CR, DO]]
-(x + y) nc[c[CR, UP], c[CR, DO]]
% // Simplify
(x + y) nc[c[CR, DO], c[CR, UP]]
```

```wl
(2 - x) nc[c[CR, DO], c[CR, UP]]
(x - 2) nc[c[CR, DO], c[CR, UP]]
% + %% // Expand
```

```wl
c[CR, k, UP]
c[CR, k, DO]
c[AN, k, UP]
c[AN, k, DO]
c[CR, k, x]
c[AN, k, x]
```

```wl
c[CR, k, l, UP]
c[CR, k, l, DO]
c[AN, k, l, UP]
c[AN, k, l, DO]
```

```wl
spinspin[c[], f[]]
```

```wl
H = \[Delta] number[c[]] + U/2 pow[number[c[]] - 1, 2]
```

```wl
2 vc[0, 0]
```

```wl
1 - number[c[]]
1 - 2 number[c[]]
```

```wl
x - y number[c[]]
Expand[%]
FullSimplify[%]
```

```wl
number[c[k, \[Alpha]], UP]
```

```wl
(c + d)/(a + b) number[c[], UP]
f[x] number[c[], UP]
```

```wl
VACUUM
nc[c[CR], VACUUM]
nc[c[AN], VACUUM]
nc[conj[VACUUM], c[CR]]
nc[conj[VACUUM], c[AN]]
```

```wl
nc[conj[VACUUM], VACUUM]
vev[%]
```
