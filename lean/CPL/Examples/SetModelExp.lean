module

public import CPL.Examples.SetModelList

/-!
# `exp` in sets (Hagino, Section 3.3.3)

In every model of the declarations of Figure 3.1 in the category of types, `exp(A, B)` is the set
of functions `A → B`, with `eval(f, a) = f a`: `CPL.Examples.SetModel.expEquiv`,
`expEquiv_eval`.

The declaration is `right object exp(X, Y) with curry is eval: prod(exp, X) → Y`. By Prop 3.4.4
`⟨ξexp(A, B), ξeval⟩` is a terminal object of `DAlg(ξprod(·, A), B)` (`DeclSem.rightAtOfC`). The
functions `A → B` with application form another terminal object, given the action of `ξprod` on
morphisms (the naturality of the projections, `DeclSem.rightProjP_natural`).
-/

@[expose] public section

namespace CPL.Examples.SetModel

open CategoryTheory Limits Opposite CPL DeclSem DomainEq CDT.Library CPL.Examples.DomainEq
open scoped CategoryTheory.Prod

universe u

variable (ξ : S₁₀.Assignment (Type u)) (hξ : ξ.Models theory)

/-- The declarations after `exp` in `seq`. -/
abbrev afterExp : DeclSeq S₅ S₁₀ := .cons nat nat_valid afterNat

/-- The declarations before `exp` in `seq`. -/
abbrev beforeExp : DeclSeq CSig.empty S₄ :=
  .cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <|
  .cons coprod coprod_valid <| .nil _

include hξ in
theorem exp_models : (ξ.reduct afterExp.hom).Models
    (S₄.declEqs exp (beforeExp.noFree CSig.empty_noFree) exp_valid) :=
  DeclSeq.models_declEqs beforeExp exp exp_valid afterExp ξ hξ

/-- `X ↦ prod(X, A)`, the domain of `eval`. -/
abbrev expF : Type u × (Par exp.extVar (Type u))ᵒᵖ ⥤ (Fin 1 → Type u) :=
  rightF (ξ.reduct afterExp.hom) rfl exp_valid

/-- `X ↦ B`, the codomain of `eval`. -/
abbrev expG : Type u × Par exp.extVar (Type u) ⥤ (Fin 1 → Type u) :=
  rightG (ξ.reduct afterExp.hom) rfl exp_valid

/-- The parameters `(A, B)`. -/
abbrev expPar (A B : Type u) : Par exp.extVar (Type u) := ofCs ![A, B]

/-- The arguments `(X, A)` of `prod` in `prod(X, A)`. -/
def expArg (X A B : Type u) :
    {P : Par prod.extVar (Type u) // (expF ξ).obj (X, op (expPar A B)) 0 = (prodF ξ).obj P} :=
  ⟨_, rfl⟩

/-- The action of `X ↦ (X, A)` on morphisms. -/
def expMapArg (A B : Type u) {X Y : Type u} (h : X ⟶ Y) :
    {φ : (expArg ξ X A B).1 ⟶ (expArg ξ Y A B).1 //
      (expF ξ).map (h ×ₘ 𝟙 (op (expPar A B))) 0 = (prodF ξ).map φ} :=
  ⟨_, rfl⟩

/-- `pi1 : prod(X, A) → X`. -/
noncomputable def expFst (X A B : Type u) : (expF ξ).obj (X, op (expPar A B)) 0 ⟶ X :=
  rightProjP (ξ.reduct afterProd.hom) id prod_dom prod_cod (expArg ξ X A B).1 0

/-- `pi2 : prod(X, A) → A`. -/
noncomputable def expSnd (X A B : Type u) : (expF ξ).obj (X, op (expPar A B)) 0 ⟶ A :=
  rightProjP (ξ.reduct afterProd.hom) id prod_dom prod_cod (expArg ξ X A B).1 1

include hξ in
theorem exp_universal₂ (X A B : Type u) (T : Type u) (f : T ⟶ X) (g : T ⟶ A) :
    ∃! h : T ⟶ (expF ξ).obj (X, op (expPar A B)) 0,
      h ≫ expFst ξ X A B = f ∧ h ≫ expSnd ξ X A B = g := by
  obtain ⟨h, hh, hu⟩ := rightProjP_universal _ prod_valid _ rfl (id : Fin 2 → Fin 2) prod_dom
    prod_cod (prod_models ξ hξ) (expArg ξ X A B).1 T
    (Fin.cases (motive := fun i => T ⟶ toCs (expArg ξ X A B).1 (id i)) f
      (Fin.cases (motive := fun i => T ⟶ toCs (expArg ξ X A B).1 (id i.succ)) g
        (fun i => i.elim0)))
  refine ⟨h, ⟨hh 0, hh 1⟩, fun h' hh' => hu h' fun i => ?_⟩
  fin_cases i
  · exact hh'.1
  · exact hh'.2

/-- In sets, `prod(X, A)` is `X × A`. -/
noncomputable def expPair (X A B : Type u) : (expF ξ).obj (X, op (expPar A B)) 0 ≃ X × A :=
  prodEquivOfUniversal (expFst ξ X A B) (expSnd ξ X A B) (exp_universal₂ ξ hξ X A B)

include hξ in
theorem expPair_ext {X A B : Type u} {x y : (expF ξ).obj (X, op (expPar A B)) 0}
    (h₁ : expFst ξ X A B x = expFst ξ X A B y) (h₂ : expSnd ξ X A B x = expSnd ξ X A B y) :
    x = y :=
  prod_ext_of_universal _ _ (exp_universal₂ ξ hξ X A B) h₁ h₂

theorem expFst_pair (X A B : Type u) (x : X) (a : A) :
    expFst ξ X A B ((expPair ξ hξ X A B).symm (x, a)) = x :=
  congrArg Prod.fst ((expPair ξ hξ X A B).apply_symm_apply (x, a))

theorem expSnd_pair (X A B : Type u) (x : X) (a : A) :
    expSnd ξ X A B ((expPair ξ hξ X A B).symm (x, a)) = a :=
  congrArg Prod.snd ((expPair ξ hξ X A B).apply_symm_apply (x, a))

include hξ in
/-- `prod(h, I)` applies `h` to the first component. -/
theorem exp_map_fst (A B : Type u) {X Y : Type u} (h : X ⟶ Y)
    (x : (expF ξ).obj (X, op (expPar A B)) 0) :
    expFst ξ Y A B ((expF ξ).map (h ×ₘ 𝟙 (op (expPar A B))) 0 x) = h (expFst ξ X A B x) := by
  have := rightProjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) prod_dom prod_cod
    (prod_models ξ hξ) (expMapArg ξ A B h).1 0 (prod_extVar 0) HEq.rfl
  rw [(expMapArg ξ A B h).2]
  exact ConcreteCategory.congr_hom this x

include hξ in
/-- `prod(h, I)` keeps the second component. -/
theorem exp_map_snd (A B : Type u) {X Y : Type u} (h : X ⟶ Y)
    (x : (expF ξ).obj (X, op (expPar A B)) 0) :
    expSnd ξ Y A B ((expF ξ).map (h ×ₘ 𝟙 (op (expPar A B))) 0 x) = expSnd ξ X A B x := by
  have := rightProjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) prod_dom prod_cod
    (prod_models ξ hξ) (expMapArg ξ A B h).1 1 (prod_extVar 1) HEq.rfl
  rw [(expMapArg ξ A B h).2]
  exact ConcreteCategory.congr_hom this x

/-! ## Functions with application -/

/-- Application `(f, a) ↦ f a`. -/
noncomputable def expStrSet (A B : Type u) :
    ∀ i, (expF ξ).obj ((A → B), op (expPar A B)) i ⟶ (expG ξ).obj ((A → B), expPar A B) i
  | 0 => TypeCat.ofHom fun p => expFst ξ _ A B p (expSnd ξ _ A B p)

/-- The dialgebra `⟨A → B, application⟩`. -/
noncomputable def expAlgSet (A B : Type u) : RDAlg (expF ξ) (expG ξ) (expPar A B) :=
  ⟨A → B, expStrSet ξ A B⟩

include hξ in
/-- The functions with application are a terminal dialgebra: currying. -/
theorem expAlgSet_universal (A B : Type u) (Y : RDAlg (expF ξ) (expG ξ) (expPar A B)) :
    ∃! h : Y.carrier ⟶ (A → B), Y.str ≫ (expG ξ).map (h ×ₘ 𝟙 (expPar A B)) =
      (expF ξ).map (h ×ₘ 𝟙 (op (expPar A B))) ≫ expStrSet ξ A B := by
  let s : (expF ξ).obj (Y.carrier, op (expPar A B)) 0 → B := fun p => Y.str 0 p
  let g : Y.carrier → A → B := fun y a => s ((expPair ξ hξ _ A B).symm (y, a))
  have key : ∀ (h : Y.carrier ⟶ (A → B)) (p : (expF ξ).obj (Y.carrier, op (expPar A B)) 0),
      expStrSet ξ A B 0 ((expF ξ).map (h ×ₘ 𝟙 (op (expPar A B))) 0 p) =
        h (expFst ξ _ A B p) (expSnd ξ _ A B p) := fun h p => by
    show expFst ξ (A → B) A B _ (expSnd ξ (A → B) A B _) = _
    rw [exp_map_fst ξ hξ, exp_map_snd ξ hξ]
  refine ⟨TypeCat.ofHom g, ?_, fun h hh => ?_⟩
  · funext i
    fin_cases i
    ext p
    refine Eq.trans ?_ (key _ p).symm
    show s p = s _
    congr 1
    exact (expPair_ext ξ hξ (expFst_pair ξ hξ _ _ _ _ _) (expSnd_pair ξ hξ _ _ _ _ _)).symm
  · ext y a
    have e := ConcreteCategory.congr_hom (congrFun hh 0) ((expPair ξ hξ _ A B).symm (y, a))
    have e' := (key h ((expPair ξ hξ _ A B).symm (y, a))).symm.trans e.symm
    rw [expFst_pair, expSnd_pair] at e'
    exact e'

/-- The dialgebra `⟨A → B, application⟩` is terminal. -/
noncomputable def expAlgSet_isTerminal (A B : Type u) : IsTerminal (expAlgSet ξ A B) :=
  IsTerminal.ofUniqueHom
    (fun Y => ⟨(expAlgSet_universal ξ hξ A B Y).choose,
      (expAlgSet_universal ξ hξ A B Y).choose_spec.1⟩)
    (fun Y m => Dialgebra.hom_ext ((expAlgSet_universal ξ hξ A B Y).choose_spec.2 m.hom m.comm))

/-! ## `exp(A, B) ≃ (A → B)` -/

/-- `ξexp(A, B)` with `ξeval`, the terminal dialgebra of Prop 3.4.4. -/
noncomputable def expAt (A B : Type u) : RightAt (expF ξ) (expG ξ) (expPar A B) :=
  rightAtOfC _ exp_valid _ rfl (exp_models ξ hξ) ![A, B]

/-- `ξexp(A, B)`. -/
abbrev exp₁ (A B : Type u) : Type u := Lobj (ξ.reduct afterExp.hom) ![A, B]

/-- The isomorphism of the two terminal dialgebras. -/
noncomputable def expDialgIso (A B : Type u) : (expAt ξ hξ A B).alg ≅ expAlgSet ξ A B :=
  IsTerminal.uniqueUpToIso (expAt ξ hξ A B).isTerminal (expAlgSet_isTerminal ξ hξ A B)

/-- In sets, `exp(A, B)` is the set of functions `A → B`. -/
noncomputable def expIso (A B : Type u) : exp₁ ξ A B ≅ (A → B) where
  hom := (expDialgIso ξ hξ A B).hom.hom
  inv := (expDialgIso ξ hξ A B).inv.hom
  hom_inv_id := congrArg Dialgebra.Hom.hom (expDialgIso ξ hξ A B).hom_inv_id
  inv_hom_id := congrArg Dialgebra.Hom.hom (expDialgIso ξ hξ A B).inv_hom_id

/-- In sets, `exp(A, B)` is the set of functions `A → B`. -/
noncomputable def expEquiv (A B : Type u) : exp₁ ξ A B ≃ (A → B) := (expIso ξ hξ A B).toEquiv

/-- `ξeval : prod(exp(A, B), A) → B`. -/
abbrev expEval (A B : Type u) :
    (expF ξ).obj (exp₁ ξ A B, op (expPar A B)) 0 ⟶ (expG ξ).obj (exp₁ ξ A B, expPar A B) 0 :=
  rightEps exp_valid (ξ.reduct afterExp.hom) rfl ![A, B] 0

/-- `eval(f, a)` is the application of the function of `f` to `a`. -/
theorem expEquiv_eval (A B : Type u) (p : (expF ξ).obj (exp₁ ξ A B, op (expPar A B)) 0) :
    expEval ξ A B p = expEquiv ξ hξ A B (expFst ξ _ A B p) (expSnd ξ _ A B p) := by
  have e := ConcreteCategory.congr_hom (congrFun (expDialgIso ξ hξ A B).hom.comm 0) p
  exact e.trans (congrArg₂ (fun (f : A → B) (a : A) => f a)
    (exp_map_fst ξ hξ A B (expIso ξ hξ A B).hom p) (exp_map_snd ξ hξ A B (expIso ξ hξ A B).hom p))

end CPL.Examples.SetModel
