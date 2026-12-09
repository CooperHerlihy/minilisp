# Mini Lisp

A small Lisp interpreter written in Haskell. Supports a small custom dialect for
simplicity.

## Examples

```lisp
(+ 1 2 3)
```

```lisp
(* (- 15 8) (/ 6 3))
```

```lisp
(+ (- (* 15 2) 8) (* (/ 6 3) 10))
```

## Building

First, install GHC (Glasgow Haskell Compiler) and Cabal (build system). The
usual way to install these is through [GHCup](https://www.haskell.org/ghcup/).

Then, from the project root:

```sh
cabal build
```

On NixOS, `nix develop` provides the toolchain described in `flake.nix`.

To run the test suite:

``` sh
cabal test
```

To run the interactive repl:
``` sh
cabal run
```

## License

MIT. See [LICENSE.md](LICENSE.md).
