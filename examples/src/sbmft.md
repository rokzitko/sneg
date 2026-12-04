# Slave-boson representation of the electron operator

The local states of an orbital are represented by auxiliary bosons $e$ (empty), $s_\sigma$ (singly occupied with spin $\sigma$), and $b$ (doubly occupied), together with pseudofermions $f_\sigma$. The boson `s` carries the spin as its index:

```wl
snegfermionoperators[d, f];
snegbosonoperators[b, e, s];
```

The electron creation operator is represented by $(b^\dagger s_{\bar\sigma} + s_\sigma^\dagger e)\, f_\sigma^\dagger$:

```wl
sb[\[Sigma]_] = nc[nc[b[CR], s[AN, 1 - \[Sigma]]] + nc[s[CR, \[Sigma]], e[AN]], f[CR, \[Sigma]]]
sb[UP]
sb[DO]
```

The rule `rfactor` collects terms with a common right factor:

```wl
rfactor = {nc[a__, c__] + nc[b__, c__] :> nc[block[nc[a] + nc[b]], c]};
nc[sb[UP], conj[sb[UP]]] + nc[sb[DO], conj[sb[DO]]]
% //. rfactor
```
