# Wick's theorem and vacuum expectation values

Original notebook: Rok Zitko, 2006, 2007.

Note: a number of functions, such as number[], depend on the fact that the last index is the spin index. Therefore the channel index must come before the spin index!

```wl
snegfermionoperators[a, c, d];
snegrealconstants[x]
```

It is important not to have interfering indeces !!!

```wl
snegfreeindexes[k, k1, k2, k3, k4, kp, \[Sigma], \[Tau], \[Delta]p]
snegfreeindexes[\[Alpha], \[Alpha]1, \[Alpha]2, \[Alpha]3, \[Alpha]4, \
\[Alpha]p]
snegfreeindexes[\[Beta]]
```

Note: O=:O:+<O>

c is SEA ordered, a and d are EMPTY ordered

```wl
ordering[c] = SEA;
ordering[c] === SEA
ordering[d] === EMPTY
```

Unequal operators: always sort cannonically, creation operators to the left, etc.

```wl
nc[c[AN, k, 1, UP], d[CR, k, 1, UP]]
```

Equal operators with EMPTY ordering

```wl
nc[a[AN, 1], a[CR, 1]]
```

```wl
nc[c[AN, k, 1, UP], c[CR, k, 1, DO]]
```

```wl
nc[c[AN, k, 1, UP], c[CR, k, 1, DO], c[AN, k1, 1, UP], 
 c[CR, k1, 1, UP]]
```

Empty band: creation operators shifted to the left

```wl
nc[d[AN, k, 1, sp1], d[CR, k, 1, sp2]]
```

Let's test improved definition of vev[], which knows more about vacuum state

```wl
vev[a[CR, UP]~nc~a[AN, UP]]
vev[a[AN, 1]~nc~a[CR, 1]]
```

```wl
number[c[k, \[Alpha]]]
vev[%]
```

```wl
vev[c[CR, k, \[Alpha], \[Sigma]]~nc~c[AN, k, \[Alpha], \[Sigma]]]
vev[c[AN, k, \[Alpha], \[Sigma]]~nc~c[CR, k, \[Alpha], \[Sigma]]]
```

```wl
vev[c[CR, k1, \[Alpha], \[Sigma]]~nc~c[AN, k2, \[Alpha], \[Sigma]]]
```

This one can be shown to be equal to 0: different number of spins!

```wl
nc[c[AN, k, 1, UP], c[CR, k, 1, DO], c[AN, k1, 1, UP], 
 c[CR, k1, 1, UP]]
vev[%]
```

```wl
nc[c[AN, k, 1, UP], c[CR, k, 1, UP], c[AN, k1, 1, UP], 
 c[CR, k1, 1, UP]]
vevwick[%]
SimplifyKD[%]
```

```wl
nc[c[CR, k1, 1, UP], c[CR, k2, 1, UP], c[AN, k1, 1, UP], 
 c[AN, k2, 1, UP]]
vevwick[%]
SimplifyKD[%]
```

```wl
vevwick[nc[c[CR, k1, \[Alpha], \[Sigma]], 
  c[AN, k2, \[Alpha], \[Sigma]], c[CR, k3, \[Alpha], \[Sigma]], 
  c[AN, k4, \[Alpha], \[Sigma]]]]
SimplifyKD[%]
```

```wl
normalorder[
 nc[c[AN, k, 1, UP], c[CR, k, 1, UP], c[AN, k1, 1, UP], 
  c[CR, k1, 1, UP]]]
vev[%]
```

Tests of normal ordering

```wl
nc[c[CR, k1, \[Alpha], \[Sigma]], c[AN, k2, \[Alpha], \[Sigma]]]
normalorder[
 nc[c[CR, k1, \[Alpha], \[Sigma]], c[AN, k2, \[Alpha], \[Sigma]]]]
```

Fermion fields in continuous space

```wl
psi[\[Alpha]_, \[Sigma]_] = 
 sum[Exp[I k x] c[AN, k, \[Alpha], \[Sigma]], {k}]
```

```wl
NumericQ[x]
NumericQ[k]
NumericQ[Exp[I k x]]
Conjugate[k] ^= k
conj[Exp[I k x]]
```

```wl
conj[psi[\[Alpha], \[Sigma]]]
```

```wl
x1 = nc[c[CR, k1, \[Alpha], \[Sigma]], c[CR, k2, \[Alpha], \[Sigma]], 
  c[AN, k3, \[Alpha], \[Sigma]], c[AN, k4, \[Alpha], \[Sigma]]]
```

```wl
contraction[c[CR, k, \[Alpha], \[Sigma]], 
 c[AN, kp, \[Alpha]p, \[Sigma]p]]
contraction[c[AN, k, \[Alpha], \[Sigma]], 
  c[CR, kp, \[Alpha]p, \[Sigma]p]] // Simplify
```

```wl
contract[{a[AN, \[Sigma]], a[CR, \[Sigma]]}, {{1, 2}}]
contract[{c[CR, k, \[Alpha], \[Sigma]], 
  c[AN, k, \[Alpha], \[Sigma]]}, {{1, 2}}]
contract[{c[CR, k1, \[Alpha], \[Sigma]], 
  c[AN, k2, \[Alpha], \[Sigma]], c[CR, k3, \[Alpha], \[Sigma]], 
  c[AN, k4, \[Alpha], \[Sigma]]}, {{1, 2}}]
contract[{c[CR, k1, \[Alpha], \[Sigma]], 
  c[AN, k2, \[Alpha], \[Sigma]], c[CR, k3, \[Alpha], \[Sigma]], 
  c[AN, k4, \[Alpha], \[Sigma]]}, {{1, 2}, {3, 4}}]
contract[{c[CR, k1, \[Alpha], \[Sigma]], 
  c[AN, k2, \[Alpha], \[Sigma]], c[CR, k3, \[Alpha], \[Sigma]], 
  c[AN, k4, \[Alpha], \[Sigma]]}, {{1, 4}, {3, 2}}]
contract[{c[CR, k1, \[Alpha], \[Sigma]], 
  c[CR, k2, \[Alpha], \[Sigma]], c[AN, k3, \[Alpha], \[Sigma]], 
  c[AN, k4, \[Alpha], \[Sigma]]}, {{1, 3}, {2, 4}}]
contract[{c[CR, k1, \[Alpha], \[Sigma]], 
  c[CR, k2, \[Alpha], \[Sigma]], c[AN, k3, \[Alpha], \[Sigma]], 
  c[AN, k4, \[Alpha], \[Sigma]]}, {{1, 4}, {2, 3}}]
```

```wl
x1
wickorder[0, x1]
wickorder[1, x1]
wickorder[2, x1] // Simplify
```

```wl
nc[c[CR, k1, 1, UP], c[CR, k2, 1, UP], c[AN, k1, 1, UP], 
 c[AN, k2, 1, UP]]
wickorder[2, %] // Simplify
```

```wl
wick[nc[c[AN, k, 1, UP], c[CR, k, 1, UP], c[AN, k1, 1, UP], 
  c[CR, k1, 1, UP]]]
SimplifyKD[%]
```

```wl
wick[nc[c[CR, k1, \[Alpha], \[Sigma]], c[AN, k2, \[Alpha], \[Sigma]], 
  c[CR, k3, \[Alpha], \[Sigma]], c[AN, k4, \[Alpha], \[Sigma]]]]
```

```wl
wick[nc[c[CR, k1, \[Alpha], \[Sigma]], c[AN, k2, \[Alpha], \[Sigma]], 
   c[CR, k3, \[Alpha], \[Tau]], 
   c[AN, k4, \[Alpha], \[Tau]]]] // Expand
```

```wl
y1 = normalorder[
  nc[c[CR, k1, \[Alpha], \[Sigma]], c[AN, k2, \[Alpha], \[Sigma]]]]
y2 = normalorder[
  nc[c[CR, k3, \[Beta], \[Tau]], c[AN, k4, \[Beta], \[Tau]]]]
```

```wl
y3 = nc[y1, y2]
y4 = vevwick[y3]
SimplifyKD[%]
```

```wl
y5 = Simplify[y3 - y4]
```

```wl
Sum[y5, {\[Alpha], 1, 2}, {\[Beta], 1, 2}, {\[Sigma], 0, 1}, {\[Tau], 
  0, 1}]
```

```wl
Simplify[%]
```

