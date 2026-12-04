# Occupancy of bonding and antibonding orbitals

The bonding and antibonding orbitals of two sites are created by $c^\dagger_{s\sigma} = (c^\dagger_{1\sigma} + c^\dagger_{2\sigma})/\sqrt2$ and $c^\dagger_{a\sigma} = (c^\dagger_{1\sigma} - c^\dagger_{2\sigma})/\sqrt2$, with a symbolic spin index $\sigma$:

```wl
snegfermionoperators[c];
snegfreeindexes[\[Sigma]];
cs = 1/Sqrt[2] (c[CR, 1, \[Sigma]] + c[CR, 2, \[Sigma]]);
ca = 1/Sqrt[2] (c[CR, 1, \[Sigma]] - c[CR, 2, \[Sigma]]);
```

Their occupancies, summed over the spin:

```wl
nc[cs, conj[cs]]
ns = Sum[%, {\[Sigma], 0, 1}]
nc[ca, conj[ca]]
na = Sum[%, {\[Sigma], 0, 1}]
```

In terms of the site operators, $n_{s,a} = (n_1 + n_2 \pm h_{12})/2$, where $h_{12}$ is the hopping operator between the sites:

```wl
ns - 1/2 (number[c[1]] + number[c[2]] + hop[c[1], c[2]]) // ExpandAll
na - 1/2 (number[c[1]] + number[c[2]] - hop[c[1], c[2]]) // ExpandAll
```
