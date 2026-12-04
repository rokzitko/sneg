# Bosonic operators without automatic reordering

By default `nc` brings products of bosonic operators to normal order, so that commutators are evaluated:

```wl
snegbosonoperators[a];
commutator[a[AN], a[AN] + a[CR]]
```

The reordering is controlled by `snegOrderedQ`. If every pair of operators of a bosonic symbol is declared to be ordered, the products are kept as written:

```wl
snegOrderedQ[x1 : op_[___], x2 : op_[___]] /; bosonQ[op] := True;
commutator[a[AN], a[AN] + a[CR]]
```

The same behavior for a single operator symbol is obtained with the ordering convention `NONE`:

```wl
snegbosonoperators[b];
ordering[b] = NONE;
nc[b[AN], b[CR]]
```
