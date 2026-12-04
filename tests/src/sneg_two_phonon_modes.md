# Checks of phonon operators for several modes (SNEG 2.0.13)

Each comparison is expected to give `True`.


```wl
phononbasis[2] == {ket[0], ket[1], ket[2]}
```

```wl
phononbasis[{2}] == {ket[0], ket[1], ket[2]}
```

```wl
phononbasis[{2, 2}] == {ket[0, 0], ket[0, 1], ket[0, 2], ket[1, 0], 
  ket[1, 1], ket[1, 2], ket[2, 0], ket[2, 1], ket[2, 2]}
```

```wl
phononnumber[2] == nc[ket[1], bra[1]] + 2*nc[ket[2], bra[2]]
```

```wl
Expand@ketbratensorproduct[phononnumber[3], phononnumber[4]] == 
 nc[ket[1, 1], bra[1, 1]] + 2*nc[ket[1, 2], bra[1, 2]] + 
  3*nc[ket[1, 3], bra[1, 3]] + 4*nc[ket[1, 4], bra[1, 4]] + 
  2*nc[ket[2, 1], bra[2, 1]] + 4*nc[ket[2, 2], bra[2, 2]] + 
  6*nc[ket[2, 3], bra[2, 3]] + 8*nc[ket[2, 4], bra[2, 4]] + 
  3*nc[ket[3, 1], bra[3, 1]] + 6*nc[ket[3, 2], bra[3, 2]] + 
  9*nc[ket[3, 3], bra[3, 3]] + 12*nc[ket[3, 4], bra[3, 4]]
```

```wl
phononid[3] == 
 nc[ket[0], bra[0]] + nc[ket[1], bra[1]] + nc[ket[2], bra[2]] + 
  nc[ket[3], bra[3]]
```

```wl
Expand @ phononnumber[1, {2, 3}] == 
 nc[ket[1, 0], bra[1, 0]] + nc[ket[1, 1], bra[1, 1]] + 
  nc[ket[1, 2], bra[1, 2]] + nc[ket[1, 3], bra[1, 3]] + 
  2*nc[ket[2, 0], bra[2, 0]] + 2*nc[ket[2, 1], bra[2, 1]] + 
  2*nc[ket[2, 2], bra[2, 2]] + 2*nc[ket[2, 3], bra[2, 3]]
```

```wl
Expand @ phononnumber[2, {2, 3}] == 
 nc[ket[0, 1], bra[0, 1]] + 2*nc[ket[0, 2], bra[0, 2]] + 
  3*nc[ket[0, 3], bra[0, 3]] + nc[ket[1, 1], bra[1, 1]] + 
  2*nc[ket[1, 2], bra[1, 2]] + 3*nc[ket[1, 3], bra[1, 3]] + 
  nc[ket[2, 1], bra[2, 1]] + 2*nc[ket[2, 2], bra[2, 2]] + 
  3*nc[ket[2, 3], bra[2, 3]]
```

```wl
phononplus[3] == 
 nc[ket[1], bra[0]] + Sqrt[2]*nc[ket[2], bra[1]] + 
  Sqrt[3]*nc[ket[3], bra[2]]
```

```wl
phononplus[2, {2, 3}] == 
 nc[ket[0, 1], bra[0, 0]] + Sqrt[2]*nc[ket[0, 2], bra[0, 1]] + 
  Sqrt[3]*nc[ket[0, 3], bra[0, 2]] + nc[ket[1, 1], bra[1, 0]] + 
  Sqrt[2]*nc[ket[1, 2], bra[1, 1]] + 
  Sqrt[3]*nc[ket[1, 3], bra[1, 2]] + nc[ket[2, 1], bra[2, 0]] + 
  Sqrt[2]*nc[ket[2, 2], bra[2, 1]] + Sqrt[3]*nc[ket[2, 3], bra[2, 2]]
InputForm[%]
```

```wl
phononminus[3] == 
 nc[ket[0], bra[1]] + Sqrt[2]*nc[ket[1], bra[2]] + 
  Sqrt[3]*nc[ket[2], bra[3]]
```

```wl
phononminus[2, {2, 3}] == 
 nc[ket[0, 0], bra[0, 1]] + Sqrt[2]*nc[ket[0, 1], bra[0, 2]] + 
  Sqrt[3]*nc[ket[0, 2], bra[0, 3]] + nc[ket[1, 0], bra[1, 1]] + 
  Sqrt[2]*nc[ket[1, 1], bra[1, 2]] + 
  Sqrt[3]*nc[ket[1, 2], bra[1, 3]] + nc[ket[2, 0], bra[2, 1]] + 
  Sqrt[2]*nc[ket[2, 1], bra[2, 2]] + Sqrt[3]*nc[ket[2, 2], bra[2, 3]]
```

```wl
phononx[3] == 
 nc[ket[0], bra[1]] + nc[ket[1], bra[0]] + 
  Sqrt[2]*nc[ket[1], bra[2]] + Sqrt[2]*nc[ket[2], bra[1]] + 
  Sqrt[3]*nc[ket[2], bra[3]] + Sqrt[3]*nc[ket[3], bra[2]]
```

```wl
phononx[2, {2, 3}] == 
 nc[ket[0, 0], bra[0, 1]] + nc[ket[0, 1], bra[0, 0]] + 
  Sqrt[2]*nc[ket[0, 1], bra[0, 2]] + 
  Sqrt[2]*nc[ket[0, 2], bra[0, 1]] + 
  Sqrt[3]*nc[ket[0, 2], bra[0, 3]] + 
  Sqrt[3]*nc[ket[0, 3], bra[0, 2]] + nc[ket[1, 0], bra[1, 1]] + 
  nc[ket[1, 1], bra[1, 0]] + Sqrt[2]*nc[ket[1, 1], bra[1, 2]] + 
  Sqrt[2]*nc[ket[1, 2], bra[1, 1]] + 
  Sqrt[3]*nc[ket[1, 2], bra[1, 3]] + 
  Sqrt[3]*nc[ket[1, 3], bra[1, 2]] + nc[ket[2, 0], bra[2, 1]] + 
  nc[ket[2, 1], bra[2, 0]] + Sqrt[2]*nc[ket[2, 1], bra[2, 2]] + 
  Sqrt[2]*nc[ket[2, 2], bra[2, 1]] + 
  Sqrt[3]*nc[ket[2, 2], bra[2, 3]] + Sqrt[3]*nc[ket[2, 3], bra[2, 2]]
```

```wl
expr1 = phononx[1, {2, 3}];
expr2 = phononx[2, {2, 3}];
expr1 =!= expr2
```
