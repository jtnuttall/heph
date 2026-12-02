# heph-aligned-storable-singletons

This package provides [singletons](https://hackage.haskell.org/package/singletons)
instances for various types in [heph-aligned-storable](https://hackage.haskell.org/package/heph-aligned-storable).
These instances allow for powerful type-level techniques to be applied to
GPU programming in Haskell.

One interesting use-case, for example, is type-directed shader program
and descriptor set emission in the context of a strongly-typed eDSL. I hope to
release a package in the near future that demonstrates this use-case.
