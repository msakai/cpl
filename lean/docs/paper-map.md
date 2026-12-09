# Paper ↔ Lean map

One row per numbered item of Hagino (1987) that has been formalized, or is deliberately covered by an existing Mathlib notion.
Status: `stated` (statement only, `sorry`), `proved`, `mathlib` (covered by a Mathlib definition or lemma), `skipped` (out of scope, see `PLAN.md` §6).

| Paper | Lean name | File | Status | Notes |
|---|---|---|---|---|
| Def 2.1.1 | `CPL.Var` | CPL/CSL/Variance.lean | proved | constructors `pos`, `neg`, `free` (⊥), `fixed` (⊤) |
| Def 2.1.2 | `CPL.VarCat`, `CPL.VHom` | CPL/Category/VarianceCat.lean | proved | C^⊤ keeps the objects of C, C^⊥ has one object (`PUnit`); see D1 |
| Def 2.1.3 | `CPL.Var.mul`, `CommSemiring Var` | CPL/CSL/Variance.lean | proved | `u • v` is `u * v` |
| Prop 2.1.4 | — | | not yet | `(C^u)^v = C^{u•v}`; not needed so far |
| Prop 2.1.5 | — | | not yet | `(C × D)^u ≅ C^u × D^u`; not needed so far |
| Def 2.1.6 | `Lattice Var`, `BoundedOrder Var` | CPL/CSL/Variance.lean | proved | `⊑` is `≤`, `⊔` is `⊔` (and `+`) |
| Prop 2.1.7 | `CPL.VarCat.embed` | CPL/Category/VarianceCat.lean | proved | the embedding functor `e_{u,v}` |
| Def 2.1.8 | `CPL.MixedFunctor` | CPL/CSL/MixedFunctor.lean | proved | a functor from a `Pi` category |
| Def 2.1.9 | `CPL.VarCat.negF`, `CPL.MixedFunctor.negate`, `fix`, `toFree` | CPL/Category/VarianceCat.lean, CPL/CSL/MixedFunctor.lean | proved | only in the form needed by Def 2.1.14 |
| Def 2.1.13 | `CPL.MixedFunctor.coerce`, `coerceF` | CPL/CSL/MixedFunctor.lean | proved | |
| Def 2.1.14 | `CPL.MixedFunctor.comp`, `argFunctor`, `CPL.FExp.varity` | CPL/CSL/MixedFunctor.lean, CPL/CSL/FExp.lean | proved | at a target varity `w ⊒ u ᵥ* V`; see D2 |
| Lemma 2.1.15 (1) | `CPL.VarCat.embed_negF`, `CPL.MixedFunctor.coerceF_negPi` | CPL/Category/VarianceCat.lean, CPL/CSL/MixedFunctorLaws.lean | proved | the case `w = −`, the only one needed |
| Lemma 2.1.15 (3) | `CPL.MixedFunctor.argFunctor_embed` | CPL/CSL/MixedFunctorLaws.lean | proved | in the form `e_{u,v} ∘ Gᵛ\|_w = Gᵘ\|_w` |
| Lemma 2.1.15 (4) | `CPL.MixedFunctor.coerce_coerce` | CPL/CSL/MixedFunctorLaws.lean | proved | |
| Lemma 2.1.15 (5)–(7) | `CPL.MixedFunctor.argFunctor_negF`, `coerceF_argFunctor` | CPL/CSL/MixedFunctorLaws.lean | proved | (7) for `u = −`; (5), (6) are definitional for `Functor.pi'` |
| Prop 2.1.16 | `CPL.MixedFunctor.comp_comp` | CPL/CSL/MixedFunctorLaws.lean | proved | for any intermediate varities; see D2 |
| Ex 2.1.17 | `CPL.Examples.FunctorialCalculus.K` | CPL/Examples/FunctorialCalculus.lean | proved | varity `(⊤, −)` by `decide` |
| `CFE(Γ)`, `ξ` on `CFE(Γ)` (Section 2.1) | `CPL.FSig`, `CPL.FExp`, `CPL.FExp.interp` | CPL/CSL/FExp.lean, CPL/CSL/MixedFunctor.lean | proved | de Bruijn variables `Fin n` |
| Prop 2.1.16, 2.1.18 (varity part) | `CPL.FExp.varity_subst` | CPL/CSL/FExp.lean | proved | the varity of `K[L]` is `varity K ᵥ* (varity Lᵢ)ᵢ` |
| Prop 2.1.18 | `CPL.FExp.interp_subst` | CPL/CSL/MixedFunctorLaws.lean | proved | `ξ(K[L]) = ξK[ξL]` |
