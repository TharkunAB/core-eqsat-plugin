# core-eqsat-plugin

`core-eqsat-plugin` is a self-contained GHC Core-to-Core optimization plugin (`Core.EqSat.Plugin`) backed by a Cranelift-style acyclic e-graph engine (`Core.EqSat.AEGraph`).

## Design

Following Chris Fallin's aegraph design for Cranelift (PLDI 2023), `Core.EqSat.AEGraph` uses:

- **Strictly acyclic append-only DAG**: every `ValId` references only strictly smaller `ValId`s.
- **Persistent union nodes (`AEUnion`)**: equivalence classes are immutable DAG nodes without global union-find or rebuilding phases.
- **Scoped GVN**: a persistent scope stack deduplicates identical pure operations in dominating scopes without violating control-flow dominance.
- **Eager directional rewriting**: smart constructors fire rewrite rules at node-construction time and join competing alternatives via `AEUnion`.
- **Single-pass bottom-up extraction**: because the graph is strictly acyclic, minimum-cost extraction runs in one ascending pass `0 .. n - 1`.

## Supported rewrites

- **Unboxed `Int#` and `Word#` arithmetic**: additive and multiplicative identities, self-cancellation (`x -# x => 0#`), constant folding, and cost-guided strength reduction (`x *# 2# <==> x +# x`).
- **Boxed `Int` and `Word` arithmetic**: identities (`+ 0`, `- 0`, `- x`, `* 1`, `* 0`) and constant folding.
- **Boolean logic**: double-negation elimination (`not (not b) => b`).
- **List algebra and fusion**: `map id xs => xs`, `map f (map g xs) => map (\x -> f (g x)) xs`, `length (map f xs) => length xs`, `xs ++ [] => xs`, `[] ++ xs => xs`, and `reverse (reverse xs) => xs`.
- **Scoped GVN**: shares pure subexpressions across dominating lexical scopes.

## Usage

Enable the plugin per module or via `ghc-options`:

```haskell
{-# OPTIONS_GHC -fplugin=Core.EqSat.Plugin #-}
```

Pass `-fplugin-opt=Core.EqSat.Plugin:stats` to print per-module Core AST size, rewrite, union, and GVN counts to `stderr`.

## Building, testing, and benchmarking

```bash
cabal build -w /path/to/ghc all
cabal test -w /path/to/ghc all
cabal haddock -w /path/to/ghc --with-haddock=/path/to/haddock \
  --haddock-hyperlink-source --haddock-quickjump all
GHC=/path/to/ghc ./bench/run_aegraph_bench.sh
```

### Benchmark snapshot (`bench/AEGraphBench.hs`, 24 functions, GHC 10.1, `-dcore-lint`)

| Mode | `.o` size | `-ddump-simpl` lines | Core AST nodes (pass) |
| --- | ---: | ---: | --- |
| `-O0` baseline | 34,024 B | 194 | — |
| `-O0` + `Core.EqSat.Plugin` | 15,712 B (−53.8%) | 137 (−29.4%) | `1272 -> 674` (−47.0%, 118 rewrites, 118 unions, 19 GVN hits) |
| `-O1` baseline | 12,880 B | 149 | — |
| `-O1` + `Core.EqSat.Plugin` | 11,952 B (−7.2%) | 140 (−6.0%) | `1272 -> 674` (−47.0%, 118 rewrites, 118 unions, 19 GVN hits) |

## License

BSD-3-Clause. See [LICENSE](LICENSE).
