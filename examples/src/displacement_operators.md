# Algebra of displacement operators

Identities for the displacement operator $D(z) = e^{z a^\dagger - \bar z a}$ of a bosonic mode, following H. Bergeron, E. M. F. Curado, J. P. Gazeau, and L. M. C. S. Rodrigues, "Weyl-Heisenberg integral quantization(s): a compendium", arXiv:1703.08443. The comments give the equation numbers in that reference.

```wl
snegbosonoperators[a];
snegcomplexconstants[z, z1, z2];
```

```wl
o[z1_, z2_] := z1 Conjugate[z2] - Conjugate[z1] z2;
```

```wl
d[z_] := Exp[z a[CR] - Conjugate[z] a[AN]]
```

```wl
d1[z_] := 
  nc[Exp[-1/2 Abs[z]^2], Exp[z a[CR]], Exp[-Conjugate[z] a[AN]]];
d2[z_] := 
  nc[Exp[1/2 Abs[z]^2], Exp[-Conjugate[z] a[AN]], Exp[z a[CR]]];
```

Eq. (6.1) of Bergeron et al.:

```wl
d[-z] == conj[d[z]]
d[-z] == 1/d[z]
```

Eq. (6.6) of Bergeron et al.:

```wl
d1[z]
FullSimplify[%]
% == d[z]
```

Eq. (6.6) of Bergeron et al.:

```wl
d2[z]
FullSimplify[%]
% == d[z]
```

Eq. (6.10) of Bergeron et al.:

```wl
commutator[a[AN], d1[z]]
FullSimplify[%]
% == z d[z]
```

```wl
commutator[a[CR], d1[z]]
FullSimplify[%]
% == Conjugate[z] d[z]
```

Eq. (6.16) of Bergeron et al.:

```wl
nc[d[z1], d[z2]]
expr1 = FullSimplify[%]
Exp[1/2 o[z1, z2]] d[z1 + z2]
expr2 = FullSimplify[%]
FullSimplify[expr1 == expr2]
```

Eq. (6.18) of Bergeron et al.:

```wl
expr1 = nc[d[z1], d[z2], conj@d[z1]]
expr2 = Exp[o[z1, z2]] d[z2]
FullSimplify[expr1 == expr2]
```

Eq. (6.20) of Bergeron et al.:

```wl
nc[d[z], a[AN], conj@d[z]] // Simplify
nc[d[z], a[CR], conj@d[z]] // Simplify
```
