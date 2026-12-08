# Deviations from the paper

Every place where the formalization departs from Hagino (1987): errors or gaps in the paper, definitions changed to make a proof go through, extra hypotheses, and representation choices that change how a statement reads.

Format for each entry:

```
## D<n>: <short title>
- Paper: <item number, pdf page> — what the paper says
- Problem: why it cannot be taken as is
- Change: what the Lean development does instead
- Impact: which later results depend on the change
- Lean: <declaration names / files>
```

## D1: Representation of `C^v` and of mixed variant functors

- Paper: Def 2.1.2, 2.1.8 (pdf pages 25–26). `C^⊤` is "the category with the objects of C and identities only"; `C^⊥` is the one-point category; a mixed variant functor of varity `v₁…vₙ` is a functor `C^{v₁} × ⋯ × C^{vₙ} → C`.
- Problem: none in the paper. In Lean, using Mathlib's `Opposite` and `Discrete` for the four cases gives categories with hom types in different universes and different object types, so they cannot form one `Pi` category indexed by `Fin n`.
- Change: one type family `VarCat C v` with morphisms `VHom C v`. `C^−` uses the object type of `C` with reversed morphisms (equivalent to `Cᵒᵖ`, `VarCat.negEquivOp`). `C^⊤` uses morphisms `X = Y`. `C^⊥` has one object (`PUnit`), as in the paper.
- Impact: none on statements; mixed variant functors are Mathlib functors out of `∀ i, VarCat C (vs i)`.
- Lean: `CPL.VarCat`, `CPL.VHom`, `CPL.MixedFunctor` (CPL/Category/VarianceCat.lean, CPL/CSL/MixedFunctor.lean)

## D2: Functorial expressions are interpreted at a target varity

- Paper: Section 2.1 (pdf page 31) defines `ξ(λ(X₁…Xₙ).E)` as a functor of varity `varity E`, through the composition `F[G₁, …, Gₙ]` of Def 2.1.14.
- Problem: in Lean, a varity computed inside a type (e.g. `VarCat C (u • v)`) does not reduce for variable `u`, `v`, which forces casts between propositionally equal types.
- Change: `FExp.interp ξ K w h` gives the functor of `K` at any varity `w` with `h : varity K ≤ w`. The paper's functor is `interp' ξ K = interp ξ K (varity K) le_rfl`; larger `w` are the coercions `F|_w` of Def 2.1.13. The varity algebra (Def 2.1.14) appears only in the proofs of `≤`.
- Impact: Prop 2.1.16 and 2.1.18 will be stated for `interp` at arbitrary target varities.
- Lean: `CPL.FExp.interp`, `CPL.MixedFunctor.argFunctor` (CPL/CSL/MixedFunctor.lean)

## D3: Functor symbols carry their arity and varity as functions

- Paper: Def 2.2.1 presents `Γ` as a `Var*`-indexed set.
- Change: `FSig` has a type of symbols with `arity : Sym → ℕ` and `varity : (F : Sym) → Fin (arity F) → Var`. This is the same data as a `Var*`-indexed set.
- Impact: none.
- Lean: `CPL.FSig` (CPL/CSL/FExp.lean)

## Candidates (to be confirmed when the relevant phase is reached)

- **Def 2.6.5 / Prop 2.6.8** (pdf pages 47–48): the congruence ≡ that defines the free category has no functor laws (F(I) = I, F(e∘e′) = F(e)∘F(e′)). For a general CSL theory, ξF may then fail to be a functor. Options: add the functor laws to ≡, or assume Θ contains them. For theories coming from CDT declarations, the laws should follow from LFEQ/RFEQ and uniqueness (LCEQ/RCEQ).
- **Section 2.6** assumes Γ has no free-variant (⊥) functors "without loss of generality". This needs to be stated as an explicit hypothesis, or the reduction justified.
- **Section 4.3** (pdf pages 102–114) proves normalization only for simple left/right objects (footnotes 2 and 3) and leaves the general case as "obvious". The general case (Def 4.1.7 with productive objects (P)) has to be worked out.
- **Def 4.3.5** iterates over ordinals. The formalization will use Knaster–Tarski least/greatest fixed points instead (no change to the statement).
