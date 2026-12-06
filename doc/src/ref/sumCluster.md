---
keywords: finite ring, periodic cluster, momentum sums, momentum conservation, lattice vectors
see also: fourier, fourierrules, clusterhop, momentumbasis, sum, blochphase
---
# sumCluster

## Usage
- `sumCluster[expr, dims]` evaluates typed lattice and momentum sums on a finite periodic cluster with side lengths *dims*.
- `sumCluster[expr, dims, rules]` substitutes the lattice vectors specified in *rules*.

## Details
- Sites and momenta have integer labels starting at zero. Indices are folded modulo the cluster dimensions before evaluating operator products and momentum deltas. In dimension greater than one supply vectors in lattice coordinates.
- In dimension greater than one the labels are integer vectors, and *rules* must give the components of every lattice vector and of every momentum that is not summed; otherwise the message `sumCluster::vector` is issued and the result is `$Failed`.
- Symbolic lattice sizes become the product of the side lengths. Do not use a conflicting declared numeric size. Untyped dummy indices remain symbolic.
- Only periodic boundary conditions are supported. For a twist, build the bonds with `clusterhop` and transform with `fourierrules`.

| `"IndexPosition"` | `1` | position of the lattice label after the operator type |
| `"Operators"` | `Automatic` | operator heads whose labels are folded, inferred by default |

## Examples
### Basic Examples
The term crossing the boundary of a three-site ring is included once:
```wl
snegspinlessfermionoperators[f]; sneglatticeindexes[{R}, Ns];
ring = sumCluster[sum[hop[f[R], f[R+1]], {R}], {3}];
Expand[ring - clusterhop[1, f, f, 1, {3}]]
```
Hopping along the first lattice vector of a $2\times 2$ cluster. Each pair of neighbours is connected by two bonds, as in `clusterhop`:
```wl
snegspinlessfermionoperators[f]; sneglatticeindexes[{R}, Ns]; sneglatticevectors[a1];
sq = sumCluster[sum[hop[f[R], f[R + a1]], {R}], {2, 2}, {a1 -> {1, 0}}]
Expand[sq - clusterhop[1, f, f, {1, 0}, {2, 2}]]
```
### Applications
Periodicity identifies the neighbours in the density at sites $R$ and $R+L$:
```wl
snegfermionoperators[c]; sneglatticeindexes[{R}, Ns];
sumCluster[sum[number[c[R+3]] - number[c[R]], {R}], {3}]
```
