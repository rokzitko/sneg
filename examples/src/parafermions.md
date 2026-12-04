# A parafermion algebra defined by transformation rules

Operator algebras that are not built into SNEG can be defined by rules for `nc`. This example defines $Z_N$ parafermion operators $a_j$ with

$$a_j a_k = \omega\, a_k a_j \quad (j < k), \qquad a_j^N = 1, \qquad \omega = e^{2\pi i/N}.$$

A symbol `op` is a parafermion operator if `paraN[op]` is an integer $N$:

```wl
paraQ[op_ /; IntegerQ[paraN[op]]] := True;
paraQ[_] = False;
```

The first rule brings the operators into the order of their indexes, the second removes $N$ equal adjacent operators:

```wl
snegOrderedQ[x1 : op_[___], x2 : op_[___]] /; paraQ[op] := OrderedQ[{x1, x2}];
nc[a___, x1 : op_[k1__], x2 : op_[k2__], b___] /; (paraQ[op] && ! snegOrderedQ[x1, x2]) :=
  Exp[-2 Pi I/paraN[op]] nc[a, x2, x1, b];
nc[a___, x : Longest[(w : op_[c___]) ..], b___] /; paraQ[op] && Length[{x}] >= paraN[op] :=
  nc[a, pow[w, Length[{x}] - paraN[op]], b];
```

For $N = 3$:

```wl
paraN[a] = 3;
nc[a[1], a[2]]
nc[a[2], a[1]]
```

Powers of an operator are periodic with the period $N$:

```wl
Table[pow[a[1], n], {n, 0, 6}]
```

Since $a_1^3 = 1$, it commutes with $a_2$:

```wl
{nc[a[1], a[1], a[1], a[2]], nc[a[2], a[1], a[1], a[1]]}
```

For $N = 2$ the rules give anticommuting operators with unit square:

```wl
paraN[m] = 2;
{nc[m[2], m[1]] + nc[m[1], m[2]], nc[m[1], m[1]]}
```
