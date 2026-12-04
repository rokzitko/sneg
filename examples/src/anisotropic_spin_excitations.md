# Levels of an anisotropic spin in a magnetic field

The matrices of the components of a spin $S$ are given by `spinmatrixX`, `spinmatrixY`, and `spinmatrixZ`. For $S = 1$:

```wl
S = 1;
sx = spinmatrixX[S]
sy = spinmatrixY[S]
sz = spinmatrixZ[S]
```

Uniaxial anisotropy $D S_z^2$ with $D = 1$ in a field along the anisotropy axis, $H = B S_z + D S_z^2$. The energy levels $D m^2 + B m$ are linear in the field:

```wl
d = 1;
H = B sz + d sz . sz
{val, vec} = Eigensystem[H]
Plot[val, {B, 0, 5}]
```

Field perpendicular to the axis, $H = B S_x + D S_z^2$:

```wl
H = B sx + d sz . sz
{val, vec} = Eigensystem[H]
Plot[val, {B, 0, 5}]
```

A spin $S = 5/2$ with uniaxial and transverse anisotropy in a perpendicular field, $H = B S_x + D S_z^2 + E (S_x^2 - S_y^2)$ with $D = 1$, $E = 0.2$:

```wl
S = 5/2;
sx = spinmatrixX[S];
sy = spinmatrixY[S];
sz = spinmatrixZ[S];
e = 0.2;
H = B sx + d sz . sz + e (sx . sx - sy . sy);
Plot[Evaluate[Eigenvalues[H]], {B, 0, 30}]
```
