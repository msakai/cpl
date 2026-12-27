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

## D2: Composition is taken at a target varity

- Paper: Def 2.1.13–2.1.14 (pdf pages 28–29) define the composite `F[G₁, …, Gₙ]` as a functor of the computed varity `wᵢ = ⊔ₖ uₖ • vₖᵢ`; Section 2.1 (pdf page 31) defines `ξ(λ(X₁…Xₙ).E)` through it.
- Problem: in Lean, a varity computed inside a type (e.g. `VarCat C (− • (− • v))`) does not reduce for a variable `v`, which forces casts between propositionally equal types such as `VarCat C (− • − • v)` and `VarCat C v`.
- Change: `MixedFunctor.comp F G w h` is the composite at any varity `w` with `h : u ᵥ* V ≤ w`, i.e. `F[G₁, …, Gₙ]|_w`. The coercions of Def 2.1.13 are built into each argument (`argFunctor`), so the varities of the `Gₖ` stay as they are. Where the paper has an equality of varities that does not hold definitionally (`− • − • v = v`), the proofs use the embedding `e_{v,v'}` between the two, which is the identity for each concrete variance. `FExp.interp ξ K` is the functor of `K` at its own varity, as in the paper.
- Impact: Prop 2.1.16 (`comp_comp`) is stated for any intermediate varities `a ⊒ u ᵥ* V`, `bₖ ⊒ Vₖ ᵥ* W` and any final varity `w` above both computed ones; the paper's statement is the case `a = u ᵥ* V`, `b = V ᵥ* W`, `w = u ᵥ* V ᵥ* W`. Prop 2.1.18 (`interp_subst`) compares `ξ(K[L])` with `ξK[ξL]` taken at the varity of `K[L]`, which equals the computed one by `varity_subst`.
- Lean: `CPL.MixedFunctor.comp`, `CPL.MixedFunctor.argFunctor`, `CPL.FExp.interp` (CPL/CSL/MixedFunctor.lean); `CPL.MixedFunctor.comp_comp`, `CPL.FExp.interp_subst` (CPL/CSL/MixedFunctorLaws.lean)

## D3: Signature components are symbol types with domain and codomain functions

- Paper: Def 2.2.1 (pdf page 34). `Γ` is a `Var*`-indexed set; `Δ` is a set indexed by pairs `⟨K, L⟩` of closed functorial expressions; `Ψ` is a set indexed by `⟨⟨K₁, L₁⟩ … ⟨Kₘ, Lₘ⟩, ⟨K, L⟩⟩`, with all the expressions of one symbol having the same number of variables.
- Problem: none in the paper. Indexing `Δ` by the expressions themselves makes the composite of two signature morphisms a cast (its components land in `Δ''_{τ'σ'K, τ'σ'L}`, and `τ'(σ'K) = (τ'σ')K` holds only propositionally).
- Change: `Γ` is kept as the paper has it: `FSig.Sym k v` is the set of functor symbols of varity `v : Fin k → Var`, so maps of functor symbols and assignments `ξ` preserve varities by their types. `Δ` and `Ψ` are types of symbols indexed by the number `n` of variables (and the number `m` of premises), with the domains and codomains as functions of the symbol (`CSig.ntDom`, `ntCod`, `facPremDom`, `facPremCod`, `facDom`, `facCod`). A signature morphism maps symbols and satisfies equations between expressions (`CSig.Hom.ntDom_nt`, …). The data is the same as the paper's: `Δ_{K,L}` is `{α : NT n // ntDom α = K ∧ ntCod α = L}`.
- Impact: none on statements. `CSig` is a category with no casts in composition.
- Lean: `CPL.FSig`, `CPL.CSig`, `CPL.CSig.Hom` (CPL/CSL/FExp.lean, CPL/CSL/Signature.lean)

## D4: Structure morphisms are stated with `eqToHom`

- Paper: Def 2.3.3 (pdf page 38) requires `T(ξα_{A}) = ζα_{T(A)}` and `T(ξψ_{A}(f)) = ζψ_{T(A)}(T(f))`.
- Problem: the two sides have types `T(ξK(A)) → T(ξL(A))` and `ζK(T(A)) → ζL(T(A))`. The objects agree by condition (1) of the definition, extended to closed functorial expressions (`FExp.obj_map`), but only propositionally.
- Change: conditions (2) and (3) compose the right-hand sides with `eqToHom` along `FExp.obj_map`.
- Impact: none on meaning.
- Lean: `CPL.CStruct.Hom` (CPL/CSL/Structure.lean)

## D5: Annotated expressions and their typing

- Paper: Def 2.4.1, 2.4.5 (pdf pages 39–40). Annotations are arbitrary closed functorial expressions; typing is a set of rules.
- Problem: rule (5) for a fixed-variant (`⊤`) argument reads "`I : Kᵢ → Kᵢ` if `vᵢ` is `⊤`", which leaves open whether `eᵢ` itself must be `I`.
- Change:
  - `AExp S V l` has annotations of a fixed number `l` of variables. The typing rules force this in the paper as well: every expression in a derivation of `ρ ⊢ e : K → L` has the number of variables of `K` and `L`, which is also what the denotation (Def 2.4.10) needs.
  - Typing is extrinsic: `AExp.HasType ρ e K L` is an inductive `Prop` over raw annotated expressions (`PLAN.md` §2.3-3).
  - Rule (5) for `vᵢ = ⊤` requires `eᵢ = I[Kᵢ]` (and then `Lᵢ = Kᵢ`). This is the only reading under which `F(e₁, …, eₙ)` has a denotation, because `C^⊤` has only identities.
- Impact: none on statements; types are unique (`AExp.HasType.unique`) because each rule determines the type from the expression.
- Lean: `CPL.AExp`, `CPL.AExp.HasType`, `CPL.AExp.type` (CPL/CSL/Exp.lean)

## D6: Sentences are equations between annotated expressions

- Paper: Def 2.5.1, 2.5.2 (pdf page 45). A conditional equation is a sequence of pairs of expressions `e ∈ Exp(Γ, Δ, Ψ)`, typed through their most general annotations (Def 2.4.9, Prop 2.4.8).
- Change: the sides of an equation are annotated expressions `AExp S V l` typed in a common environment `ρ` (`CPL.TEq`, `CPL.CEq`). Every typable expression has a most general annotation (Prop 2.4.8), so the paper's equations are the special case where each side is a most general annotation; the existence of these annotations (step 2i) is not needed to state or use the equations.
- Also: a morphism variable assignment `ω` is taken at the fixed objects `A₁, …, Aₗ` (`CPL.AExp.MorAssignment ξ ρ A`). The denotation at `A` only uses `ω` at `A`, and satisfaction quantifies over both `A` and `ω`, so this is equivalent to the paper's assignments `ω(f, A₁, …, Aₗ)`.
- Impact: none on meaning. Instances `(e[K₁, …, Kₗ])[e''/f]` of Def 2.6.5 (6) are directly annotated expressions.
- Lean: `CPL.TEq`, `CPL.CEq`, `CPL.CSig.Assignment.Satisfies` (CPL/CSL/Sentence.lean)

## D7: Typos in equations 9 and 11 of Example 2.5.3

- Paper: Example 2.5.3 (pdf page 46), equations 9 `ev ∘ curry(prod(f, I)) = f` and 11 `exp(f, g) = curry(g ∘ eval ∘ prod(f, I))`.
- Problem: neither is typable with the signature of Example 2.2.2, where `ev : prod(exp(X, Y), X) →· Y`. In 9, `curry(prod(f, I))` has codomain `exp(X, prod(…, X))`, not a product. In 11, `f : Z → X` must act on the second component of `prod(exp(X, Y), Z)`.
- Change: 9 is `ev ∘ prod(curry(f), I) = f` and 11 is `exp(f, g) = curry(g ∘ ev ∘ prod(I, f))` (`eval` is `ev`). These are the standard CCC equations.
- Impact: none; Example 2.5.3 is an illustration.
- Lean: `CPL.Examples.CCC.eq9`, `CPL.Examples.CCC.eq11` (CPL/Examples/CCCTheory.lean)

## D8: Missing laws in the congruence of the free category

- Paper: Def 2.6.5 (pdf page 47) defines `≡` by: equivalence, congruence for `∘`, `I ∘ e ≡ e ≡ e ∘ I`, congruence for functor and factorizer symbols, and instances of `Θ`. Prop 2.6.6 says composition is "trivially associative", and Def 2.6.7 / Prop 2.6.8 take `ξF` to be a functor.
- Problem: on expressions, `(e₁ ∘ e₂) ∘ e₃` and `e₁ ∘ (e₂ ∘ e₃)` are different, and nothing in `≡` relates them. For the same reason `ξF(⟨I⟩, …) = ⟨F(I, …)⟩` need not be `⟨I⟩`, and `ξF` need not preserve composition, unless `Θ` happens to contain these laws. So for a general theory, `C` is not a category and `ξF` is not a functor.
- Change: `FreeCat.Rel` has three more rules: `assoc`, `fn_id` (`F(I[K₁], …, I[Kₖ]) ≡ I[F(K₁, …, Kₖ)]`) and `fn_comp` (`F(e₁', …) ∘ F(e₁, …) ≡ F(e₁' ∘ e₁, …)`, the composites taken in `C^{vᵢ}`: `e₁ ∘ e₁'` for a contravariant argument, the identity for a fixed one). We did not choose the alternative of assuming `Θ` contains these laws. All three hold in every CSL structure (`FreeCat.Rel.sound`), so the result is still initial among all models of `Θ`.
- Impact: none on Thm 2.6.9 as stated in the paper. For theories coming from CDT declarations the added laws should be derivable anyway.
- Lean: `CPL.FreeCat.Rel` (CPL/CSL/FreeCat.lean), `CPL.FreeCat.Rel.sound` (CPL/CSL/FreeSound.lean)

## D9: No free-variant functors in the free structure

- Paper: Section 2.6 (pdf page 46) assumes "for simplicity" that `Γ` has no free-variant (`⊥`) functors, noting that such arguments can always be discarded.
- Problem: an object of `C^⊥` is the single object of the one-point category. It carries no expression, so `ξF` cannot recover the argument expression from it.
- Change: the hypothesis is explicit: `S.Γ.NoFree` (`FSig.NoFree`: no functor symbol has a `⊥` argument) is an argument of `FreeCat.assignment`, `FreeCat.struct` and the results built on them. The reduction that discards free-variant arguments is not formalized.
- Impact: Prop 2.6.8 and Thm 2.6.9 are stated for signatures satisfying `FSig.NoFree`. The free category `FreeCat Θ` and the congruence do not need it.
- Lean: `CPL.FSig.NoFree` (CPL/CSL/FExp.lean), `CPL.FreeCat.assignment` (CPL/CSL/FreeStruct.lean)

## D10: Variances of the parameter of `Right`, and the equation characterizing `Left(f)`

- Paper: Def 3.1.3 (pdf page 57) takes `F : C × D → E` and `G : C × D⁻ → E` for both `Left[F, G]` and `Right[F, G]`, and Prop 3.1.4 makes `Right[F, G]` a functor `D⁻ → C`. The proof of Prop 3.1.4 characterizes `Left(f)` by `G(Left(f), f) ∘ η_B ∘ F(Left(f), f) = η_A`.
- Problem: Prop 3.1.5 uses `Right[λ(X, Y). F(X), λ(X, Y). Y]`, where `λ(X, Y). Y` is covariant in `Y`. This does not fit `G : C × D⁻ → E`. Separately, the equation for `Left(f)` does not type-check: `G(Left(f), f)` starts at `G(Left(A), B)`, not at `G(Left(B), B)` where `η_B` ends, and `η_A` ends at `G(Left(A), A)`, not at `G(Left(B), A)`. The diagram in the same proof gives the intended condition.
- Change: `Right` takes `F : C × Dᵒᵖ ⥤ E` and `G : C × D ⥤ E`, and `Right[F, G]` is a functor `D ⥤ C`. This is the paper's definition with `D` replaced by `Dᵒᵖ`. `Left` keeps the paper's variances. `Left(f)` is characterized by `G(Left(f), I) ∘ η_A = G(I, f) ∘ η_B ∘ F(Left(f), f)`, read off the diagram. Dually, `Right(f)` is characterized by `G(Right(f), f) ∘ ε_A ∘ F(I, f) = ε_B ∘ F(Right(f), I)`.
- Impact: none on the results. In Chapter 3 the declared functors take parameters of mixed variance, so the parameter category is a product of categories `C^v` and either convention covers it.
- Lean: `CPL.RightAt`, `CPL.rightFunctor`, `CPL.leftMap_comm`, `CPL.rightMap_comm` (CPL/CDT/Dialgebra.lean)

## D11: `E[e⃗]` in the equations of Section 3.4, and no free-variant declared functors

- Paper: Def 3.4.1 (pdf pages 77–78) writes `Eᵢ[ψ(f⃗)/L]`, `Eᵢ[g/L]` and `Eᵢ[hᵢ/Xᵢ]` (footnotes 8, 9) for a functorial expression with morphisms put in for its variables. Def 3.2.2 gives the declared functor the variance (∗) or (∗∗), which is `⊥` for a parameter occurring in no `Eᵢ`, `Eᵢ'`.
- Problem: read literally, `E[e⃗]` is not always typable by Def 2.4.5.
  - At an argument of fixed variance, rule (5) demands a literal identity `I[K]`, but `E[e⃗]` puts a compound expression there.
  - At an argument of free variance, rule (5) wants a morphism in a definite direction, which the variances below it do not determine.
  - Free-variant symbols do arise: a parameter that occurs nowhere makes the declared functor free-variant in it. This also conflicts with Section 2.6, which assumes no free-variant symbols (D9).
- Change:
  - `FExp.mapE` puts `I[Eⱼ[K⃗]]` at arguments of fixed variance. All variables below such an argument have fixed variance and are mapped to identities, so the denotation is the same.
  - The declared functor gets the variance `Decl.extVar`: `Decl.var` with `⊥` replaced by `+`. A functor constant in `Xⱼ` is also covariant in it. With this, the empty signature and every signature obtained from it by declarations have no free-variant symbols (`Decl.extΓ_noFree`), and `E[e⃗]` is typable (`FExp.mapE_hasType`).
  - In `LFEQ`/`RFEQ`, for a parameter in which the declared functor has fixed variance, `Bⱼ` is `Aⱼ` and `hⱼ` is `I[Aⱼ]`, as rule (5) demands for `L(h₁, …, hₙ)`.
- Impact: none on the declarations of the paper, which have no unused parameters. The equations are stated for signatures with no free-variant symbols (`FSig.NoFree`), which covers every sequence of declarations starting from the empty signature.
- Lean: `CPL.FExp.mapE`, `CPL.FExp.mapE_hasType` (CPL/CSL/MapExp.lean), `CPL.Decl.extVar` (CPL/CDT/Decl.lean), `CPL.DeclEq.objB`, `CPL.DeclEq.hArg` (CPL/CDT/TheoryFEQ.lean)

## D12: The proof of Prop 3.3.8 (`ladjlist` is initial), and the form of Def 3.3.1

- Paper: the proof of Prop 3.3.8 (pdf page 76) says that the initial object `0` makes the characteristic diagram of `ladjlist(A)` commute, because `list(0) ≅ 1`. Def 3.3.1 rule 8 (pdf page 67) admits any `f : prod(nat, A) → nat` that satisfies two equations, and Prop 3.3.2 shows such an `f` exists.
- Problem: for `0` (with `α : A → list(0) ≅ 1`) to be `ladjlist(A)`, every `f : A → list(B)` must factor as `list(h) ∘ α` with `h : 0 → B`, that is, `f` must be `nil ∘ !`. The proof does not show this, and in general it is false: in `Set`, `A = 1` and `f` a one-element list. The proposition is still true, because `ladjlist(A)` existing forces it.
- Change: we prove that if `ladjlist(A)` exists, every `f : A → list(B)` is `nil ∘ !` (`LAdjList.eq_toUnit_nil`).
  1. Morphisms `A → list(1)` correspond to morphisms `ladjlist(A) → 1`, so `nil ∘ ! = [*] ∘ !`.
  2. Folding `list(1)` into `exp(A, Y)` then gives `s ∘ y = y` for all `y : A → Y` and `s : Y → Y` (`ListObj.comp_eq_self_of_nil_eq_single`).
  3. Take `s = nil ∘ !`.

  Then `ladjlist(A)` is initial directly, without assuming an initial object.
- Further changes:
  - Rule 8 is generalized from codomain `nat` to any codomain `Y`, and Prop 3.3.2 also proves uniqueness (`NNO.primRec_existsUnique`).
  - In the inductive `NNO.IsPrimRec`, rule 8 takes the unique solution `primRec g h`. `IsPrimRec.of_isRec` recovers the paper's form.
- Impact: none on the statements. Prop 3.3.8 is stated as `IsInitial`. Prop 3.3.9 assumes an initial object and `radjlist(0)`, as the paper's proof does.
- Lean: `CPL.LAdjList.isInitial`, `CPL.LAdjList.eq_toUnit_nil` (CPL/CDT/ListAdjoint.lean), `CPL.NNO.IsPrimRec`, `CPL.NNO.primRec_existsUnique` (CPL/CDT/NNO.lean)

## D13: Elements and the form of canonical elements (Def 4.1.1, Prop 4.3.4)

- Paper: Def 4.1.1 (pdf page 86) defines elements as expressions `ρ ⊢ e : λ(X⃗).1 → K` and assumes that the first declaration is that of `1`. Prop 4.3.4 (pdf pages 104–105) says that a canonical element of `R(E⃗)` for a right object `R` (RC) is `ψR(e⃗) ∘ c`, and one of `L(E⃗)` for a left object `L` (LC) is `αL,j ∘ c`.
- Problems:
  - `I : 1 → 1` is a canonical element of `1 = R()` (`R` = the terminal object, a right object), but it is not `ψ₁() ∘ c`.
  - The proof needs every *left* object of the sequence to have the form (LC). Otherwise `αL ∘ c` can have the codomain `R(E⃗)`, for example with `α : 1 → prod(L, L)`. Whether `R` itself has the form (RC) does not matter.
- Changes:
  - `T`, the terminal object, is a parameter of `AExp.IsElement` rather than the first declaration.
  - Prop 4.3.4 (`DeclSeq.canonical_right`, `canonical_left`) has a third case, `c = I` with codomain equal to the domain `T`. It assumes `DeclSeq.LeftComputable`, which follows from `DeclSeq.Computable`.
  - It is stated for canonical expressions of any type, not only elements.
- Impact: none on the reduction rules. The `I` case is exactly when there is nothing left to reduce.
- Lean: `CPL.AExp.IsElement`, `CPL.DeclSeq.Canonical`, `DeclSeq.canonical_right`, `DeclSeq.canonical_left` (CPL/Prog/Element.lean)

## D14: The reduction rules (Def 4.1.7)

- Paper: Def 4.1.7 (pdf pages 96–97) gives the rules for `⟨e, c⟩ ⇒ c'` and `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c''⟩`. Section 4.1 (pdf page 88) assumes that elements contain no functor applications, "because we can always replace them with factorizers". In R-NAT-F, the side conditions `R ∈ Eᵢ` and `Yᵢ ∈ E'_{P,j}` choose `i` and `j`.
- Problems:
  - Rule L-FACT produces `eⱼ ∘ E_{L,j}[ψL(e⃗)/L]` and rule R-NAT produces `E'_{R,j}[ψR(e⃗)/R] ∘ eⱼ`. `E[e/X]` applies functors, so the premises contain functor applications, for which no rule is given. The paper's proof of Prop 4.3.9 reduces `L(e)` and `R(e)` by expanding them with `LFEQ`/`RFEQ`.
  - The choices of `i` and `j` in R-NAT-F are unique only because `E` is productive in `R`. That is an assumption on how the rule is used, not part of the rule.
- Changes:
  - A new rule FN: `⟨F(e⃗), c⟩ ⇒ c'` when `⟨ψ(…), c⟩ ⇒ c'`, where `ψ(…)` is the right-hand side of `LFEQ` (resp. `RFEQ`) of the declaration of `F` at `h⃗ = e⃗` (`Entry.fnExpand`). The objects `A⃗`, `B⃗` of `LFEQ` are read off the types of `e⃗`.
  - R-NAT-F has the extra premises that `i` and `j` are the only choices and that `E_{P,j}` is `P`. Then `⇝` is deterministic without assumptions.
  - The relations are defined on all ground expressions, not only on canonical elements, with the terminal object `T` as a parameter (R-NAT-F builds `ψP(…) ∘ I[T]`). `⇝` has a functorial expression `E` of one variable, which stands for `R`. The other objects of `E` are already substituted.
  - L-FACT takes the objects of `E_{L,j}[ψL(e⃗)/L]` from the annotation of `ψL`, not from that of `α_{L,j}`. R-NAT-F gives the new `ψP` the objects `T, E⃗[C/R]`, where `C` is the domain of `ψR(e⃗)`. For well-typed configurations they agree with the others.
- Impact: Thm 4.3.1 (4d) has to cover FN, which is sound by `LFEQ`/`RFEQ`. The normalization theorem (4e) has to cover it as well, as the paper's Prop 4.3.9 does.
- Lean: `CPL.DeclSeq.Red`, `CPL.DeclSeq.Dest`, `CPL.DeclSeq.Entry.fnExpand` (CPL/Prog/Reduction.lean), `DeclSeq.Red.det`, `DeclSeq.Dest.det` (CPL/Prog/ReductionDet.lean)

## D15: The Well-Definedness Theorem (Thm 4.3.1)

- Paper: Thm 4.3.1 (pdf pages 102–104) says that if `⟨e, c⟩ ⇒ c'` for a canonical `c`, then `c'` is canonical and `e ∘ c = c'` holds in `⟨Γ, Δ, Ψ, Θ⟩` (or any structure of it). Its proof shows at the same time that if `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c'⟩` for `E` productive in `R` and "more general than the type of `c`", then `c'` is canonical and `c = E[ψR(e⃗)/R] ∘ c'`. Section 4.3 assumes that all declarations are computable.
- Problems:
  - "More general than the type of `c`" and the type of `c'` are left implicit.
  - In R-NAT-F the new factorizer `ψP(ê₁ ∘ E_{P,1}[c/P], …, c'', …)` is taken at the objects `E⃗[C/R]` instead of `E⃗[R(P⃗)/R]` (`C` is the domain of `ψR(e⃗)`). Its arguments `êₖ ∘ E_{P,k}[c/P]` keep their types only because `Y_q` (the argument of `P` containing `R`) occurs in no `E_{P,k}` and in no `E'_{P,k}` except `E'_{P,j}`. These are parts of the form (P) of Def 4.1.5, but the proof does not mention them.
- Changes:
  - `⇒`: if `e ∘ c : T → K`, then `c'` is a canonical element of `K` and `e ∘ c ≡ c'` in the free category of the theory of the sequence (`DeclSeq.Red.sound`). Equality in every model follows from the soundness of `≡` (`DeclSeq.Red.den_eq`).
  - `⇝` (for a right object `R`, `E` productive in `R`): if `c : T → E[R(P⃗)]`, then `ψR` is taken at objects `C, P⃗`, `c''` is a canonical element of `E[C/R]`, and `c ≡ E[ψR(e⃗)/R] ∘ c''` (`DeclSeq.Dest.sound`).
  - The proof uses the computability of the sequence: (LC) in L-FACT, (RC) to make `E_{R,j}` productive in R-NAT, and the whole form (P) (including the facts above) in R-NAT-F. The uniqueness premises added to R-NAT-F (D14) follow from productivity and are not used.
  - `E[e⃗]` is a functor in `e⃗` up to `≡` (`FExp.mapE_rel`, `mapE_id_rel`, `mapE_comp_rel` in CPL/CSL/FreeMapE.lean). The paper uses this silently; it follows from the laws of D8.
- Impact: none on the statement of the normalization theorem (4e), which can use `Red.sound` for the canonical forms it produces.
- Lean: `CPL.DeclSeq.Red.sound`, `CPL.DeclSeq.Dest.sound`, `CPL.DeclSeq.Red.den_eq` (CPL/Prog/Soundness.lean, SoundnessRules.lean, SoundnessNatF.lean), `CPL.DeclSeq.reqc_eqv` (CPL/Prog/REQC.lean)

## D16: The normalization theorem (Thm 4.3.2)

- Paper: Section 4.3 (pdf pages 104–114) proves normalization by Tait's computability method. Def 4.3.5 defines `F̃` for a simple left object and for right objects whose domains `E_{R,j}` are `R` or `prod(R, E'')` (footnotes 2 and 3), and says that the general case is obvious. `L̃` and `R̃` are computed by iteration over ordinals. Cor 4.3.17 uses that every canonical element of `1` is computable.
- Problems:
  - For a general domain `E_{R,j}` productive in `R` (Def 4.1.5), the definition of `R̃` has to say which elements of `E_{R,j}[R(E⃗)]` are built around a given `c`, and Lemmas 4.3.13 and 4.3.15 need two facts about them: such an element has a single `R`-component, and `⇝` takes it apart. Both are proved by induction on the productive functor `P` of the form (P), and the induction does not go through as the form is stated:
    - If some `E_{P,k}` other than the one of `Y_q` is not `P` itself (say `prod(P, A)`), the element `ψP(ê⃗) ∘ c` produced by R-NAT-F must be shown computable by comparing `⟨êₖ, d⟩` for two canonical elements `d` that are only equal up to `≡`. Nothing relates `⟨êₖ, d⟩` for such `d`.
    - R-NAT-F reduces `⟨êⱼ, c⟩`, while the computability of `ψP(ê⃗) ∘ c` gives the reduction of `⟨α_{P,j}, ψP(ê⃗) ∘ c⟩`, which is `⟨E'_{P,j}[ψP(ê⃗)/P] ∘ êⱼ, c⟩`. `E'_{P,j}[ψP(ê⃗)/P]` is `E'_{P,j}[I⃗]` but not `I`, and nothing says that the result of `⟨êⱼ, c⟩` is computable.
  - The paper takes `T = 1` (the first declaration). With an arbitrary `T`, `I[T]` need not be computable (e.g. for `T = nat`), and `⟨αR, I⟩` is stuck when `T` is a right object `R(…)` with natural transformations.
- Changes:
  - The form (P) of Def 4.1.5 requires every `E_{P,k}` to be `P` itself (`Decl.ProductiveIn`). This implies the paper's condition that `Y_q` occurs in no `E_{P,k}`. `prod` has the form; the computability of Fig 3.1 is unchanged.
  - The first premise of R-NAT-F is `⟨E'_{P,j}[ψP(ê⃗)/P] ∘ êⱼ, c⟩ ⇒ c'` (`Entry.rnatArg`, the premise of R-NAT for `⟨α_{P,j}, ψP(ê⃗) ∘ c⟩`) instead of `⟨êⱼ, c⟩ ⇒ c'`. Thm 4.3.1 still holds: `E'_{P,j}[ψP(ê⃗)/P] ≡ I` since `P` is unconditioned.
  - `R̃(C⃗)` is the greatest fixed point of `S ↦ { c | for every j and c₀ ∈ Ẽ_{R,j}({c}, C⃗), ⟨α_{R,j}, c₀⟩ ⇒ c'' with c'' ∈ Ẽ'_{R,j}(S, C⃗) }`. For `E_{R,j} = R` it is the paper's definition; for `prod(R, E'')`, `Ẽ_{R,j}({c}, C⃗)` contains the pairs whose first component reduces to `c`.
  - Fixed points are taken by Knaster–Tarski (least/greatest fixed points of arbitrary maps on sets), and the inductions on `β` become induction on the least fixed point and coinduction on the greatest one. Every `F̃(K⃗, C⃗)` contains only canonical elements of `F(K⃗)`, and carries its objects `K⃗`.
  - The normalization theorem assumes that `T` is a right object with no natural transformations (`DeclSeq.IsTerminal`), as `1` is.
  - Prop 4.3.9, the monotonicity of `F̃`, and the two facts above are proved together for each declared functor by induction on the order of the declarations (`DeclSeq.GoodAt`, `DeclSeq.goodAt`).
- Impact: Thm 4.3.2 and Cor 4.3.3 hold for every computable sequence (with this form (P)) starting from the empty signature, with `T` terminal. Together with `Red.det`, the reduction rules define a total function.
- Lean: `CPL.Decl.ProductiveIn` (CPL/Prog/Computable.lean), `CPL.DeclSeq.Dest` (CPL/Prog/Reduction.lean), `CPL.DeclSeq.symI`, `DeclSeq.rightStep` (CPL/Prog/Interp.lean), `DeclSeq.DecompAt`, `DeclSeq.DestAt`, `DeclSeq.IsTerminal` (CPL/Prog/NormBasic.lean), `DeclSeq.normalization` (CPL/Prog/Normalization.lean)

## D17: Properties of computable objects (Section 4.4)

- Paper: Thms 4.4.1 and 4.4.2 (pdf pages 114–116) give `L(X⃗) ≅ ∐ⱼ E_{L,j}(L(X⃗), X⃗)` for a computable left object and `R(X⃗) ≅ ∏ⱼ E'_{R,j}(R(X⃗), X⃗)` for a right object with every `α_{R,j} : R → E'_{R,j}`, "in any CSL structure which has `L` and coproducts", with a unique morphism to (from) any other solution. Thm 4.4.3 (pdf pages 117–118) says that a functor `P(Y⃗)` productive in `Yᵢ` is isomorphic to `Yᵢ × F(Y₁, …, Yᵢ₋₁, Yᵢ₊₁, …, Yₙ)` for some functor `F`. Its proof rewrites the declaration of `P` with exponentials, `α_{P,k} : P → exp(G_k, E'_{P,k})` where `E_{P,k} ≅ P × G_k`, and applies Thm 4.4.2.
- Changes:
  - Thms 4.4.1 and 4.4.2 are stated in a structure satisfying the equations of the declaration (Prop 3.4.4), for a category with `m`-ary coproducts (products) in Mathlib's sense, not necessarily given by a declared `coprod`. The functor `E_{L,j}(·, A⃗)` is the one of Prop 3.4.4. The algebra is initial (`left_isInitial`), which gives the isomorphism (Lambek's lemma) and the unique morphism to any algebra, not only to an isomorphism `A ≅ ∐ⱼ E_{L,j}(A, A⃗)`.
  - Thm 4.4.3 is stated on objects: for every tuple `B⃗` there is an isomorphism `P(B⃗) ≅ Bᵢ × F(B⃗)` where the object `F(B⃗)` does not depend on `Bᵢ` (`Splits`). Naturality in `B⃗` and the functoriality of `F` are not formalized (they would need functors from the mixed-variance categories of Chapter 2 for the remaining arguments).
  - With the form (P) of D16 every `E_{P,k}` is `P`, so `G_k = 1`, no exponentials are needed, and Thm 4.4.2 applies to the declaration of `P` directly: `P(B⃗) ≅ ∏ₖ E'_{P,k}(B⃗) ≅ E'_{P,j}(B⃗) × ∏_{k ≠ j} E'_{P,k}(B⃗)`, and the induction hypothesis splits `E'_{P,j}`. The statement needs finite products in the category, and neither computability nor exponentials.
  - Thm 4.4.3 is proved for productive functorial expressions too (the remark at the start of the paper's proof), by induction on the expression, and for the declared functors by induction on the sequence of declarations.
- Impact: none on other results.
- Lean: `CPL.DeclSem.left_isInitial`, `DeclSem.right_isTerminal` (CPL/Prog/DomainEq.lean), `CPL.Splits`, `CPL.DeclSeq.productive_splits` (CPL/Prog/ProductiveIso.lean)

## D18: Full evaluation (Defs 4.5.1, 4.5.2, Prop 4.5.3)

- Paper: Def 4.5.1 (pdf pages 118–119) defines unconditioned canonical elements `p ::= I | α_{L,j} ∘ p | ψR(e⃗) ∘ p | ψC(…, eⱼ, …, pₖ, …)` (`R` not unconditioned, `C` unconditioned, `pₖ` unconditioned when `E_{C,k}` is `C`). Def 4.5.2 gives the system FULL. Its rule FULL-R-NAT is written with `ψP(…, ψR(e⃗) ∘ p, …)`, which "means picking up `ψR(e⃗)` according to the occurrence of `R` in `E_{R,j}`". Prop 4.5.3 says that a FULL reduction implies a LAZY one. Thm 4.5.4 states normalization for FULL, justified by "a FULL reduction is nothing but the repeated application of LAZY reductions".
- Changes:
  - As for canonical elements (D13), the element `ψC(…)` has domain `T` and is written `ψC(…) ∘ I[T]` (`UCan.cfac`), and FULL-C-FACT produces `ψC[T, K⃗](e⃗') ∘ I[T]`.
  - FN (D14) is added: functor applications are expanded with `LFEQ`/`RFEQ` as in LAZY.
  - The destructuring of FULL-R-NAT is a separate relation `FDest`, like `Dest` for LAZY. For `E_{R,j} = R` the element is `ψR(e⃗) ∘ p''`; for an unconditioned `R` it is `ψR(e⃗) ∘ I`, so `p'' = I`, which is the paper's example `⟨pi1, pair(p₁, p₂)⟩ ⇒⇒ p'` from `⟨p₁, I⟩ ⇒⇒ p'`. For `E_{R,j} = P(E⃗)`, the form (P) of D16 makes `P` unconditioned with every `E_{P,k} = P`, so the element is `ψP(p⃗) ∘ I` with unconditioned canonical components, and `FDest` goes into the result of `α_{P,j}` on it (D19). `FDest` asks `P` to be unconditioned, which follows from productivity.
  - Well-definedness of FULL (the paper: "as we have proved theorem 4.3.1, we can easily show") is proved by reusing the cases of Thm 4.3.1 (`RedSound`, `DestSound`). FULL-C-FACT is REQC (Prop 4.1.4); the destructuring of `ψP(p⃗) ∘ I` is LAZY's R-NAT-F for `c = I`, up to `pₖ ∘ I ≡ pₖ`.
  - Prop 4.5.3 also gives `c' ≡ p'`. Its proof uses the LAZY normalization theorem (Thm 4.3.2), so it assumes `T` terminal (`DeclSeq.IsTerminal`).
  - Thm 4.5.4 is proved by Tait's method (D19).
- Impact: none on the LAZY results.
- Lean: `CPL.DeclSeq.UCan`, `DeclSeq.FRed`, `DeclSeq.FDest` (CPL/Prog/Full.lean), `DeclSeq.FRed.sound`, `DeclSeq.FRed.lazy` (CPL/Prog/FullSound.lean)

## D19: The normalization theorem for FULL (Thm 4.5.4)

- Paper: Thm 4.5.4 (pdf page 120) says that FULL normalizes, "since a FULL reduction is nothing but the repeated application of LAZY reductions".
- Problems:
  - The argument does not work. A FULL reduction is not a sequence of LAZY reductions of the same pairs. After `⟨e₂, p⟩`, FULL continues `⟨e₁, ·⟩` with the fully evaluated result, LAZY with the lazy one. With `exp`, CPL has higher-order primitive recursion, so no simple measure shows termination.
  - FULL evaluates elements again. FULL-C-FACT stores `eⱼ ∘ E_{C,j}[p/C]`, and later reductions evaluate `⟨p, I⟩`. With the rule as stated this gives `p` with `eₖ ∘ E_{C,k}[I/C]` in place of its arguments `eₖ`, not `p` itself.
  - FULL-R-NAT on `ψP(p⃗) ∘ I` goes into the component `pⱼ`. The computability of `ψP(p⃗) ∘ I` only says something about the result of `⟨α_{P,j}, ψP(p⃗) ∘ I⟩`, which is `⟨E'_{P,j}[ψP(p⃗)/P] ∘ pⱼ, I⟩`. This is the problem of D16 again.
- Changes:
  - FULL-C-FACT takes `e'ⱼ = eⱼ` when `p = I` (`Entry.cfactArg`), instead of `eⱼ ∘ E_{C,j}[I/C]`. These are equal (`≡`), and then every unconditioned canonical element `p : T → K` satisfies `⟨p, I⟩ ⇒⇒ p` (`DeclSeq.ucan_fred_id`).
  - `FDest.app` goes into the result `p'` of `⟨E'_{P,j}[ψP(p⃗)/P] ∘ pⱼ, I⟩ ⇒⇒ p'` instead of `pⱼ`, as LAZY's R-NAT-F does (D16).
  - Thm 4.5.4 is proved by Tait's method, as Thm 4.3.2. The construction of Section 4.3 is stated for a reduction system (`DeclSeq.RedSys`: a reduction relation, its canonical elements and its destructuring, with the rules both evaluations share), so `F̃` (Def 4.3.5) and most lemmas hold for FULL with unconditioned canonical elements (`DeclSeq.full`) as for LAZY (`DeclSeq.lazy`). Only the parts that depend on the reductions of right objects are proved for FULL separately. They differ from LAZY in two cases:
    - FULL-C-FACT, in Lemma 4.3.15 and in Prop 4.3.9 for an unconditioned right object: `ψR(e⃗') ∘ I` is shown computable by coinduction, using `⟨p, I⟩ ⇒⇒ p`.
    - The destructuring of `ψP(p⃗) ∘ I`.
  - The theorem assumes, as Thm 4.3.2, a computable sequence from the empty signature and a terminal `T` (`DeclSeq.IsTerminal`). FULL is deterministic (`DeclSeq.FRed.det`), which the proof uses as LAZY's uses `Red.det`.
- Impact: FULL, like LAZY, defines a total function on the elements of computable sequences. Every element is equal in the theory to an unconditioned canonical element (`DeclSeq.exists_ucan`).
- Lean: `CPL.DeclSeq.Entry.cfactArg`, `DeclSeq.FDest` (CPL/Prog/Full.lean), `DeclSeq.FRed.det` (CPL/Prog/FullDet.lean), `DeclSeq.ucan_fred_id` (CPL/Prog/FNormBasic.lean), `DeclSeq.ffunctAt_right_u` (CPL/Prog/FNormEntry.lean), `DeclSeq.fdestAt` (CPL/Prog/FNormProd.lean), `DeclSeq.fcalc_fac_right_u`, `DeclSeq.full_normalization`, `DeclSeq.exists_ucan` (CPL/Prog/FNormalization.lean)

## D20: Principal types (Props 2.4.4, 2.4.8)

- Paper: Prop 2.4.8 (pdf pages 41–42) computes the most general annotated expression of `e` by structural induction. For a composition it unifies the domain of `e₁` with the codomain of `e₂` and takes for `ρ` "the result of combining" `ρ₁[…]` and `ρ₂[…]`. For a factorizer it unifies the types of the arguments with the premises. For a functor it takes the typings of the arguments as they are. A morphism variable `f` gets the type `λ(X, Y).X → λ(X, Y).Y`. Prop 2.4.4 (pdf page 40) states most general unification of two expressions; its last clause reads "less general than `K` and `K′`" for "`K` and `L`".
- Problems:
  - A morphism variable that occurs in two subexpressions gets a type in each, and combining the contexts needs these types unified: the principal type of `f ∘ f` is `X → X`, not `X → Y`. The algorithm only unifies the domain and codomain of the composition.
  - The typings of the subexpressions have to be put on disjoint type variables before they are combined. The paper leaves this implicit.
  - An argument of variance `⊤` of a functor must be an identity (Def 2.4.5 (5)); the algorithm does not say so.
- Changes:
  - A typing of `e` (`Exp.Typing`) includes the context `ρ`. A principal typing is one of which every typing is an instance, for the annotated expression, its type, and the types of the morphism variables of `e` (`Exp.Typing.IsPrincipal`). The paper's form, a most general annotated expression, follows (`AExp.HasType.exists_mostGeneral`).
  - The proof builds a principal joint typing of a family of expressions (the arguments of a factorizer or a functor, or the two sides of a composition) by induction on its length. It puts the typings on disjoint variables (`Fin (l₁ + l₂)`) and unifies the types of the shared morphism variables. It then solves the equations of the composition or the factorizer with a most general unifier.
  - Prop 2.4.4 is proved for systems of equations, in the strong form that every unifier `τ` factors through the most general one `σ` (`τ = σ[τ]`).
  - Unification and inference are not defined as executable functions: only the existence of the most general unifier and of the principal typing is proved. Equality of functor symbols is decided classically. Morphism variables are taken from a type with decidable equality.
- Impact: none on other results; Def 2.4.10 and the later chapters use annotated expressions.
- Lean: `CPL.FExp.exists_mgu`, `FExp.Unifiable.exists_mgu` (CPL/CSL/Unify.lean), `CPL.Exp.exists_famPrincipal`, `Exp.exists_principal`, `AExp.HasType.exists_mostGeneral` (CPL/CSL/Inference.lean)

## D21: Existence of `Left` and `Right` (Section 3.5)

- Paper: Prop 3.5.1 and Thm 3.5.2 (pdf pages 80–81) assume that `C` is ω-cocomplete, "i.e. it has colimit of any ω-chain diagram", and build the chain `0 → T(0) → T²(0) → ⋯`. Thm 3.5.5 (pdf page 83), the dual, says `Right[F, G](A) = limit_n (K_A ∘ F_A)ⁿ(1)`, where `K_A` is a right adjoint of `F_A`. Ex 3.5.6 calls the right adjoint `H` and computes with `T = H ∘ G`.
- Problems:
  - The chain starts at an initial object `0`, which ω-cocompleteness in this sense does not give. Without it the statements fail: the poset `ℤ ∪ {∞}` has colimits of all ω-chains and the identity functor preserves them, but it has no initial object, so no initial algebra of the identity (Ex 3.5.3 with `F_A` the identity). Dually Thm 3.5.5 needs a terminal object `1`.
  - In Thm 3.5.5, `K_A ∘ F_A` is a typo for `K_A ∘ G_A`: a dialgebra `F_A(B) → G_A(B)` corresponds to `B → K_A(G_A(B))`, a coalgebra of `K_A ∘ G_A`. Ex 3.5.6 uses this form.
- Change: the part of Thms 3.5.2 and 3.5.5 that does not involve chains is stated as an equivalence of categories between dialgebras and (co)algebras, and initial (co)algebras give `Left` (`Right`). The (co)algebra for `Right` is that of `K_A ∘ G_A`. `Right` has the variances of D10 (`F : C × Dᵒᵖ ⥤ E`). Adámek's theorem (Prop 3.5.1) and its dual assume an initial (terminal) object explicitly, and only that `T` preserves the colimit (limit) of the one chain, not of all ω-chains. Thms 3.5.2 and 3.5.5 themselves keep the paper's hypotheses (`HasColimitsOfShape ℕ C`, `PreservesColimitsOfShape ℕ (F(·, A))`) plus the initial (terminal) object; the equality `Left[F, G](A) = colim_n …` holds by definition. In Ex 3.5.6 the parameter object `⟨I, O⟩` lives in `Cᵒᵖ × C` (so that `F` is covariant in `I` with the variances of D10), the product is written `I ⊗ A` rather than `A × I` (the order of Mathlib's `curry`), and the right adjoint is called `K` as in Thm 3.5.5. The result `dyn'(I, O) ≅ exp(list(I), O)` of Ex 3.5.6 is proved in a cartesian closed category with list objects (`CPL.ListObj`), not by the paper's computation of the stages `T_{I,O}ⁿ(1) ≅ exp(1 + I + ⋯ + Iⁿ⁻¹, O)` and their limit `exp(1 + I + I² + ⋯, O)`, which needs countable coproducts, their distributivity and `exp(·, O)` turning them into products; instead `exp(list(I), O)` is shown to be a final `T_{I,O}`-coalgebra from the universal property of `list(I)`: a coalgebra morphism `X → exp(list(I), O)` and a `list`-algebra morphism `list(I) → exp(X, O)` are transposes of the same `X × list(I) → O` (`CPL/CDT/DynList.lean`). It then follows from the uniqueness of final coalgebras, without ω-limits. Footnote 10 (pdf page 80) extends the chain along the ordinals when it does not converge at `ω`, but does not say that it converges; it need not (the power set functor on sets has no initial algebra), and the formalization proves only that a stage where it converges is an initial algebra. Ordinals are replaced by a well-ordered type `J` with a successor function, as in Mathlib's small object argument, and the chain is described up to isomorphism.
- Impact: none on other results.
- Lean: `CPL.Dialgebra.algebraEquiv`, `coalgebraEquiv`, `CPL.leftAtOfInitial`, `CPL.rightAtOfTerminal` (CPL/CDT/ExistenceAdj.lean), `CPL.Adamek.algebra_isInitial`, `Adamek.coalgebra_isTerminal` (CPL/Category/Adamek.lean), `CPL.leftAt`, `CPL.rightAt`, `CPL.dynAdjunction`, `CPL.RightAt.isTerminal_dyn` (CPL/CDT/Existence.lean), `CPL.Transfinite.InitialChain.isInitial_algebra`, `CPL.Transfinite.initialChain` (CPL/Category/Transfinite.lean)
