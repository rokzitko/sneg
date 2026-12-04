# Simplification of operator expressions

Original notebook: Rok Zitko, March 2007.

```wl
snegfermionoperators[c, d, e, o]
snegrealconstants[\[Delta], U, t, U12, J12]
```

SnegSimplify and related functions try to transform an expression written using the second quantization operators into a simpler expression in terms of  "higher level functions", such as charge, spin, hopping, etc. operators. The operators are wrapped in HoldForm[] forms which can be removed using HoldForm[i_]->i transformation rule.

```wl
number[c[]]
x = SnegSimplify[%]
x // FullForm
x /. HoldForm[i_] -> i
```

Single-impurity Anderson model

```wl
expr = \[Delta] (number[c[]] - 1) + (U/2) pow[number[c[]] - 1, 2] // 
  Expand
SnegSimplify[%]
% // FullSimplify
```

```wl
SnegFullSimplify[expr]
FullSimplify[expr == (% //. HoldForm[i_] :> i)]
```

```wl
number[c[], UP] + number[c[], DO]
SnegSimplify[%]
2 (number[c[], UP] + number[c[], DO])
SnegSimplify[%]
Expand[2 (number[c[], UP] + number[c[], DO])]
SnegSimplify[%]
```

```wl
spinx[c[]]
SnegSimplifySpin[%]
spiny[c[]]
SnegSimplifySpin[%]
spinz[c[]]
SnegSimplifySpin[%]
```

```wl
spinx[c[]] // Expand
SnegSimplifySpin[%]
spiny[c[]] // Expand
SnegSimplifySpin[%]
spinz[c[]] // Expand
SnegSimplifySpin[%]
```

```wl
2 spinx[c[]]
SnegSimplifySpin[%]
2 spiny[c[]]
SnegSimplifySpin[%]
2 spinz[c[]]
SnegSimplifySpin[%]
```

```wl
I spinx[c[]] // Expand
SnegSimplifySpin[%]
I spiny[c[]] // Expand
SnegSimplifySpin[%]
I spinz[c[]] // Expand
SnegSimplifySpin[%]
```

```wl
U spinx[c[]]
SnegSimplifySpin[%]
U spiny[c[]]
SnegSimplifySpin[%]
U spinz[c[]]
SnegSimplifySpin[%]
```

```wl
Expand[U spinx[c[]]]
SnegSimplifySpin[%]
Expand[U spiny[c[]]]
SnegSimplifySpin[%]
Expand[U spinz[c[]]]
SnegSimplifySpin[%]
```

```wl
s1 = spinx[c[]] // Expand
SnegSimplifySpin[s1]
s1 = spinx[c[k]]
SnegSimplifySpin[s1]
s1 = spinx[c[k, l]]
SnegSimplifySpin[s1]
```

For spin-z operator, there are two possible simplifications.

```wl
s3 = spinz[c[]]
SnegSimplify[s3]
SnegSimplifySpin[s3]
```

```wl
s3 = spinz[c[]] // Expand
SnegSimplify[s3]
SnegSimplifySpin[s3]
```

```wl
nc[spinx[c[]], spinx[d[]]]
SnegFullSimplify[%]
nc[spiny[c[]], spiny[d[]]]
SnegFullSimplify[%]
nc[spinz[c[]], spinz[d[]]]
SnegSimplifySpin[%]
```

```wl
nc[spinx[c[]], spinx[d[]]] // Expand
SnegFullSimplify[%]
nc[spiny[c[]], spiny[d[]]] // Expand
SnegFullSimplify[%]
nc[spinz[c[]], spinz[d[]]] // Expand
SnegSimplifySpin[%]
```

On-site spin-spin correlation can be expressed in terms of charge operators

```wl
spinspin[c[], c[]]
SnegFullSimplify[%]
```

```wl
sxz = nc[spinx[c[]], spinz[d[]]]
SnegSimplifySpin[sxz]
FullForm[sxz == (% /. HoldForm[i_] -> i)]
```

```wl
sxx = nc[spinx[c[]], spinx[d[]]]
SnegSimplifySpin[sxx]
```

```wl
s2a = nc[spinx[c[]], spiny[d[]]]
s2b = nc[spiny[c[]], spinx[d[]]]
s2 = Expand[s2a + s2b]
SnegSimplifySpin[s2]
```

```wl
s = spinx[c[]]~nc~spinx[d[]]
SnegSimplifySpin[s]
```

```wl
s = spinx[c[]]~nc~spinx[d[]] + spiny[c[]]~nc~spiny[d[]] // Expand
SnegSimplifySpin[%]
```

```wl
s12 = spinxyz[c[]]~inner~spinxyz[d[]]
SnegSimplifySpin[s12]
```

```wl
s12 = spinxyz[c[]]~inner~spinxyz[d[]] // Expand
SnegSimplifySpin[s12]
```

```wl
hop[c[], d[]]
SnegSimplify[%]
hop[c[3], d[3]]
SnegSimplify[%]
hop[c[k], d[l, m]]
SnegSimplify[%]
```

```wl
twohop[c[], d[]]
SnegSimplify[%]
```

```wl
Expand [twohop[e[], o[]]]
SnegSimplify[%]
```

```wl
Expand [2 twohop[e[], o[]]]
SnegSimplify[%]
```

```wl
Expand [hop[e[], o[]]]
SnegSimplify[%]
```

```wl
Expand [2 hop[e[], o[]]]
SnegSimplify[%]
```

```wl
hubbard[c[]]
SnegSimplify[%]
```

```wl
expr = -hubbard[c[]]
SnegSimplify[expr]
```

```wl
hubbard[c[1]]
SnegSimplify[%]
```

```wl
hubbard[c[k, l]]
SnegSimplify[%]
```

Special rule (???)

```wl
xx = +2 spinz[e[]]~nc~spinz[o[]] - 1/2 chargecharge[e[], o[]] // Expand
SnegSimplify[%]
```

```wl
chargecharge[e[], o[]]
SnegSimplify[%]
```

```wl
-1/2 chargecharge[e[], o[]]
SnegSimplify[%]
```

```wl
xx1 = -2 spinz[e[]]~nc~spinz[o[]]
xx2 = -1/2 chargecharge[e[], o[]]
Expand[xx1 + xx2]
SnegSimplify[%]
Expand[2 (xx1 + xx2)]
SnegSimplify[%]
```

```wl
Expand[2 (U + t) (xx1 + xx2)]
SnegSimplify[%]
Simplify[%]
```

Two site Hubbard model

```wl
H = \[Delta] (number[c[]] + number[d[]]) + 
  U/2 pow[number[c[]] - 1, 2] + U/2 pow[number[d[]] - 1, 2] + 
  t hop[c[], d[]]
```

```wl
SnegFullSimplify[H]
FullSimplify[H == (% /. HoldForm[i_] -> i)]
```

```wl
SnegSimplify[H]
```

```wl
Expand[H]
temp = Simplify[H]
SnegFullSimplify[temp]
```

We switch to even and odd combination of atomic orbitals

```wl
Hprime = 
 H /. {c[i__] -> 1/Sqrt[2] (e[i] + o[i]), 
    d[i__] -> 1/Sqrt[2] (e[i] - o[i])} // Expand
```

```wl
HJ = J12 spinspin[c[], d[]]
HJ = HJ /. {c[i__] -> 1/Sqrt[2] (e[i] + o[i]), 
     d[i__] -> 1/Sqrt[2] (e[i] - o[i])} // Expand;
x12 = SnegFullSimplify[%];
FullSimplify[%]
Expand[%]
```

Two site extended Hubbard model

```wl
H = \[Delta] (number[c[]] + number[d[]]) + 
  U/2 pow[number[c[]] - 1, 2] + U/2 pow[number[d[]] - 1, 2] + 
  t hop[c[], d[]] + U12 chargecharge[c[], d[]] + 
  J12 spinspin[c[], d[]]
```

```wl
Hprime = 
 H /. {c[i__] -> 1/Sqrt[2] (e[i] + o[i]), 
    d[i__] -> 1/Sqrt[2] (e[i] - o[i])} // Expand
```
