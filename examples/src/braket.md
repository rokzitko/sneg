# Dirac bra-ket notation combined with operator expressions

Original notebook: Rok Zitko, May 2006, March 2007.

```wl
snegfermionoperators[a, b]
snegrealconstants[J]
```

Empty bra and ket

```wl
bra[]
ket[]
```

Simple bras and kets

```wl
bra[1]
2 bra[1]
bra[1] + bra[2]
ket[1]
2 ket[1]
ket[1] + ket[2]
nc[ket[1], bra[1]]
```

Simple cases for brakets

```wl
nc[bra[1], ket[1]]
nc[bra[1], ket[2]]
nc[bra[x], ket[y]]
nc[bra[x], ket[y], bra[w], ket[z]]
```

Cases with several quantum numbers. Null is a placeholder representing an undefined value.

```wl
bra[1, 2]
bra[1, Null]
bra[Null, 2]
bra[1, 2, 3]
bra[1, Null, 3]
```

In evaluating brakets, paired Null elements are ignored.

```wl
nc[bra[Null], ket[Null]]
nc[bra[Null, Null], ket[Null, Null]]
nc[bra[Null, Null, x, Null], ket[Null, Null, y, Null]]
nc[bra[Null, Null, x, Null], ket[Null, Null, y, 1]]
nc[bra[1, Null], ket[Null, 2]]
```

Scalar product is evaluated only when bra and ket have compatible pair pattern.

```wl
nc[bra[x, Null], ket[y, 1]]
nc[bra[Null, x1], %]
```

Bras and kets are shifted to the right of operator expressions

```wl
operatorQ[a]
nc[ket[], bra[], a[]]
nc[bra[], a[]]
nc[a[], bra[], b[]]
nc[bra[1], a[], ket[1]]
```

Test concatenation of indeces: do nothing if the patterns are no compatible!

```wl
a1 = nc[ket[x1], ket[y1]]
a2 = nc[bra[y2], bra[x2]]
```

These are allowes and are suitably concatenated

```wl
nc[ket[Null, y1], ket[x1, Null]]
nc[ket[x1, Null], ket[Null, y1]]
nc[bra[Null, y2], bra[x2, Null]]
nc[bra[x2, Null], bra[Null, y2]]
```

```wl
k1 = ket[Null, y1]~nc~ket[x1, Null]
b1 = bra[x2, Null]~nc~bra[Null, y2]
nc[b1, k1]
```

```wl
spinket[1/2]
spinbra[1/2]
```

Spin operators in ket/bra representation

```wl
sz = spinketbraZ[1/2]
sp = spinketbraP[1/2]
sm = spinketbraM[1/2]
sx = spinketbraX[1/2]
sy = spinketbraY[1/2]
```

```wl
nc[sz, ket[1/2]]
nc[sz, ket[-1/2]]
```

```wl
ops = {a[], b[]};
makebasis[ops]
v = vacuum[]
MatrixForm[bz = qsbasis[ops]]
MatrixForm[bvc = Map[{#[[1]], ap[#[[2]], v]} &, bz]]
```

Basis for spin 1/2 operator represented by pseudospin a[]

```wl
baza = QSpseudospin[bvc, a[]];
baza // MatrixForm
```

Operator Sz.sz

```wl
oz = nc[sz, 1/2 (number[b[], UP] - number[b[], DO])] // Expand
```

```wl
op = nc[sp, b[CR, DO]~nc~b[AN, UP]]
om = nc[sm, b[CR, UP]~nc~b[AN, DO]]
```

```wl
spinspin[a[], b[]] // Expand
```

```wl
ss = oz + 1/2 (op + om) // Expand
```

```wl
spinbasis[1/2]
```

```wl
ket[x1]
conj[%]
```

```wl
{ket[x1], ket[x2]}
conj[%]
```

```wl
ap[Null, vc[]]
```

```wl
ap[ket[1], vc[]]
```

```wl
ap[ket[1], vc[0, 0]]
```

```wl
ap[bra[x], %]
```

Consecutive additing of quantum numbers

```wl
ap[ket[1, Null, Null], vc[0, 0]]
ap[ket[Null, 2, Null], %]
xx = ap[ket[Null, Null, 3], %]
```

Do nothing!

```wl
ap[ket[1], vc[0, 0]]
ap[ket[2], %]
```

```wl
xx
ap[bra[x1, x2, x3], xx]
ap[bra[x1, Null, Null], xx]
```

```wl
baza // MatrixForm
```

Normalisation

```wl
b1 = baza[[2, 2, 1]]
c1 = conj[b1]
c1~nc~b1
vev[%]
```

Heisenberg Hamiltonian

```wl
H = J ss
```

```wl
b1 = baza[[2, 2, 1]]
c1 = conj[b1]
nc[c1, H, b1] // Simplify
vev[%]
```

```wl
b1 = baza[[3, 2, 1]]
c1 = conj[b1]
nc[c1, H, b1] // Simplify
vev[%]
```

```wl
sb = baza[[4, 2]]
matrixrepresentationop[H, sb, sb]
```

```wl
x = nc[a[CR, UP], ket[1/2]]
ap[x, v]
```

```wl
MatrixForm[baza]
MatrixForm[bazavc = Map[{#[[1]], ap[#[[2]], v]} &, baza]]
```

```wl
sb = bazavc[[2, 2]]
matrixrepresentationvc[H, sb]
```

