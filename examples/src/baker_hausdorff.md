# The Baker-Hausdorff relations for operator exponentials

Original notebook: Rok Zitko, 2007.

```wl
snegfermionoperators[c]
snegrealconstants[l, m, n]
```

Exponential of commuting operators

```wl
x1 = l number[c[], UP]
x2 = m number[c[], DO]
komutator[x1, x2]
nc[Exp[x1], Exp[x2]]
```

Exponential of commuting operators

```wl
x1 = l number[c[]]
x2 = m pow[number[c[]], 2]
komutator[x1, x2]
nc[Exp[x1], Exp[x2]]
Simplify[%]
```

`e^A Be^-A for commuting operators`

```wl
x1 = l number[c[], UP]
x2 = number[c[], DO]
komutator[x1, x2]
nc[Exp[x1], x2, Exp[-x1]]
```

```wl
x1 = l number[c[], UP]
x2 = number[c[], DO]
komutator[x1, x2]
nc[Exp[-x1], x2, Exp[x1]]
```

Case [A,B]=cB

```wl
x1 = m number[c[], UP]
x2 = c[CR, UP]
k = komutator[x1, x2]
nc[Exp[x1], x2, Exp[-x1]]
```

```wl
x1 = m number[c[], UP]
x2 = c[AN, UP]
k = komutator[x1, x2]
nc[Exp[x1], x2, Exp[-x1]]
```

```wl
x1 = m number[c[], UP]
x2 = c[CR, UP]
k = komutator[x1, x2]
nc[Exp[-x1], x2, Exp[x1]]
```

```wl
x1 = m number[c[], UP]
x2 = c[AN, UP]
k = komutator[x1, x2]
nc[Exp[-x1], x2, Exp[x1]]
```

Abstract Pauli matrix algebra

```wl
nc[a___, \[Sigma][x_], \[Sigma][y_], b___] /; (x != y) := 
  nc[a, I Sum[Signature[{x, y, z}] \[Sigma][z], {z, 3}], b];
nc[a___, \[Sigma][x_], \[Sigma][x_], b___] := nc[a, b];
```

```wl
komutator[\[Sigma][1], \[Sigma][2]] == 2 I \[Sigma][3]
komutator[\[Sigma][2], \[Sigma][3]] == 2 I \[Sigma][1]
komutator[\[Sigma][3], \[Sigma][1]] == 2 I \[Sigma][2]
```

```wl
antikomutator[\[Sigma][1], \[Sigma][3]]
nc[Exp[I m \[Sigma][3]/2], \[Sigma][1], Exp[-I m \[Sigma][3]/2]]
nc[Exp[-I m \[Sigma][3]/2], \[Sigma][1], Exp[+I m \[Sigma][3]/2]]
nc[Exp[m \[Sigma][3]/2], \[Sigma][1], Exp[-m \[Sigma][3]/2]]
```

```wl
Exp[m \[Sigma][3]]
snegSeries[%]
```

```wl
nc[Exp[m \[Sigma][3]], 1]
```

```wl
{Sx, Sy, Sz} = spinxyz[c[]]
antikomutator[Sx, Sz] // Expand
nc[Exp[m Sz], Sx, Exp[-m Sz]]
```

```wl
Sp = Sx + I Sy // Expand
antikomutator[Sp, Sz]
% // Expand
x = nc[Exp[Sz], Sp, Exp[-Sz]]
Expand[%]
```

