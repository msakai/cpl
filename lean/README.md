# A Lean 4 formalization of "A Categorical Programming Language"

[![lean](https://github.com/msakai/cpl/actions/workflows/lean.yaml/badge.svg)](https://github.com/msakai/cpl/actions/workflows/lean.yaml)

This directory contains a formalization in [Lean 4](https://lean-lang.org/) and [Mathlib](https://github.com/leanprover-community/mathlib4) of the theory in

> Tatsuya Hagino, *A Categorical Programming Language*, PhD thesis, University of Edinburgh, 1987.
> Available at <https://web.sfc.keio.ac.jp/~hagino/index.html.en>.

The Haskell interpreter in the parent directory implements the language.
The Lean development proves the thesis's results about it: categorical data types are well defined, reduction is sound, and every program terminates.

## What is proved

All results below are proved without `sorry` and use only the axioms `propext`, `Quot.sound` and `Classical.choice` (checked by CI).

| Thesis | Result | Lean |
|---|---|---|
| Props 2.4.4, 2.4.8 | Functorial expressions have most general unifiers; typable expressions have principal types | `CPL.FExp.Unifiable.exists_mgu`, `CPL.Exp.exists_principal` |
| Thm 2.6.9 | Every CSL theory has an initial model (the free category) | `CPL.FreeCat.initial` |
| Prop 3.1.5 | Left/Right of a dialgebra generalize adjunctions | `CPL.leftAdjunction`, `CPL.rightAdjunction` |
| Prop 3.4.4 | In a model of a CDT declaration, the declared functor is `Left[F, G]` / `Right[F, G]` | `CPL.DeclSeq.leftFunctor_eq`, `rightFunctor_eq` |
| Prop 3.5.1 | Adámek's theorem: the colimit of `0 → T(0) → T²(0) → ⋯` is an initial `T`-algebra if `T` preserves it; dually for final coalgebras | `CPL.Adamek.algebra_isInitial`, `CPL.Adamek.coalgebra_isTerminal` |
| Footnote 10 of Prop 3.5.1 | The transfinite chain `T^α(0)` exists (with colimits at limit stages), and if it converges at some stage, that stage is an initial `T`-algebra | `CPL.Transfinite.initialChain`, `CPL.Transfinite.InitialChain.isInitial_algebra` |
| Thms 3.5.2, 3.5.5 | If `C` is ω-cocomplete with an initial object, `G(·, A)` has a left adjoint `H_A` and `F(·, A)` is ω-cocontinuous, then `Left[F, G](A)` exists and is `colim_n (H_A ∘ F_A)ⁿ(0)`; dually for `Right` | `CPL.leftAt`, `CPL.rightAt` |
| Ex 3.5.6 | In a cartesian closed category with list objects, `dyn'(I, O) ≅ exp(list(I), O)` | `CPL.RightAt.isoDynList`, `CPL.rightAtDynList` |
| 3.3 | The standard declarations (Fig 3.1) give terminal and initial objects, products, coproducts, exponentials and a natural number object; a model is a cartesian closed category | `CPL.CDT.Library`, `CPL.Examples.LibraryCCC` |
| Props 3.3.2, 3.3.8, 3.3.9 | Primitive recursion; `ladjlist` and `radjlist` degenerate | `CPL.NNO.primRec_existsUnique`, `CPL.LAdjList.isInitial`, `CPL.RAdjList.iso` |
| Props 3.3.3, 3.3.5 | In sets, `nat`, `list`, `inflist`, `conat`, `exp` are ℕ, lists, streams, ℕ∞ and functions | `CPL.Examples.SetModel` |
| 3.3.6 | `nat → conat` is a monomorphism (left open in the thesis), in particular in every model of Fig 3.1 | `CPL.NNO.toConat_mono`, `CPL.Examples.LibraryConat.toConatC_mono` |
| Thm 4.3.1 | Reduction is sound | `CPL.DeclSeq.Red.sound` |
| Thm 4.3.2, Cor 4.3.3 | Every element reduces to a canonical element (normalization, by Tait's method) | `CPL.DeclSeq.normalization`, `exists_canonical` |
| Thms 4.4.1–4.4.3 | Computable objects solve domain equations | `CPL.DeclSem.left_isInitial`, `right_isTerminal`, `CPL.DeclSeq.sym_splits` |
| Thm 4.5.4 | Normalization of FULL reduction | `CPL.DeclSeq.full_normalization` |
| 5.1 | An executable evaluator with fuel for the reduction rules; every result it returns is a reduction | `CPL.DeclSeq.eval`, `CPL.DeclSeq.eval_sound` |

[`docs/paper-map.md`](docs/paper-map.md) maps every formalized definition and theorem of the thesis to its Lean name and file.
Where the thesis has gaps or errors, the definitions were fixed. [`docs/deviations.md`](docs/deviations.md) records each change and what it affects.

Not formalized:
- When the transfinite chain of footnote 10 converges (e.g. at a regular cardinal `κ` for a functor preserving colimits of `κ`-chains).
- The explicit limit computation of Example 3.5.6 (`T_{I,O}ⁿ(1) ≅ exp(1 + I + ⋯ + Iⁿ⁻¹, O)`, with limit `exp(1 + I + I² + ⋯, O)`). Its result `dyn'(I, O) ≅ exp(list(I), O)` is proved directly from the universal property of `list(I)`.
- The completeness of the evaluator (it finds every reduction, given enough fuel), and running the programs of `samples/` (Section 5.1).
- The embedding into a typed λ-calculus (Section 5.2).

## Layout

| Directory | Contents |
|---|---|
| `CPL/Category/` | Category theory missing from Mathlib: the categories `C^v` of variances, Adámek's theorem |
| `CPL/CSL/` | Chapter 2: variances, mixed-variance functors, signatures, structures, expressions, the free category |
| `CPL/CDT/` | Chapter 3: dialgebras, CDT declarations and their semantics, the standard declarations |
| `CPL/Prog/` | Chapter 4: canonical elements, reduction, soundness, normalization, domain equations, FULL reduction |
| `CPL/Examples/` | Examples: concrete declarations, reductions, models in sets |

[`PLAN.md`](PLAN.md) (in Japanese) is the development plan and records the design decisions.

## Building

Install [elan](https://github.com/leanprover/elan), then:

```bash
cd lean
lake exe cache get   # download Mathlib's prebuilt .olean files
lake build
```

The Lean toolchain is pinned in `lean-toolchain`, and Mathlib is pinned in `lakefile.toml` to the release tag of the same version. A weekly workflow proposes bumps (`docs/auto-bump.md`), so the versions are not repeated here.

## How it was written

The formalization was written with [Claude Code](https://claude.com/claude-code). [`CLAUDE.md`](CLAUDE.md) holds the conventions it follows and the Lean pitfalls met along the way.
