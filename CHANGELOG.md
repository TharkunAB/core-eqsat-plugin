# Revision history for core-eqsat-plugin

## 0.1.0.0 -- 2026-12-02

* Initial standalone release of `Core.EqSat.AEGraph` and `Core.EqSat.Plugin`.
* Cranelift-style acyclic e-graph engine with persistent union nodes, scoped
  GVN, eager directional rewrite rules, and single-pass bottom-up extraction.
* GHC Core-to-Core plugin covering unboxed `Int#`/`Word#` arithmetic, boxed
  `Int`/`Word` arithmetic, `Bool` negation, scoped GVN, and list fusion/algebra.
* `-dcore-lint` test suite and compile-time/Core-size benchmark harness.
