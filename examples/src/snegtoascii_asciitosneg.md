# Conversion of expressions to ASCII strings and back

`snegtoascii` converts operators and states in an expression to strings in a compact notation, and `asciitosneg` converts the strings back. For operators that follow the convention that the first index is `CR` or `AN`, the round trip reproduces the expression.

```wl
snegfermionoperators[c];
snegbosonoperators[a];
snegrealconstants[eps, U];
```

An operator without the type index is a special case in which the transformation is not one-to-one:

```wl
x = c[]
y = snegtoascii[x]
z = asciitosneg[y]
FullForm[z == x]
```

Operators with the type index are mapped one-to-one:

```wl
x = c[AN]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = c[CR]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = number[a[]]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = number[c[]]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = number[c[k]]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = number[c[k, l]]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

In a sum with symbolic coefficients only the operator products are converted to strings, as the full form of the result shows:

```wl
x = eps number[c[]] + U hubbard[c[]]
y = snegtoascii[x]
FullForm[y]
z = asciitosneg[y]
z == x
```

```wl
x = ket[]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = ket[m]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = ket[m, n]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = number[c[]]~nc~ket[m]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = nc[(eps number[c[]] + U hubbard[c[]]), ket[m, n]]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```

```wl
x = nc[bra[1], op, number[c[]], ket[m]]
y = snegtoascii[x]
z = asciitosneg[y]
z == x
```
