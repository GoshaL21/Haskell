# Recursion schemes in Haskell

Category theory course project: a small arithmetic expression language built with the
[`recursion-schemes`](https://hackage.haskell.org/package/recursion-schemes) library.

- **Catamorphism** (`cata`): eval, pretty-print, size, depth, free variables, simplifier
- **Paramorphism** (`para`): annotate subterms the simplifier would change
- **Anamorphism** (`ana`): generate random expressions from a seed
- **Hylomorphism** (`hylo`): merge sort

## Run
    cabal update
    cabal run demo
