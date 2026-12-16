module

public import CPL.CSL.MixedFunctorLaws
public import CPL.CSL.Signature

/-!
# CSL structures (Hagino, Section 2.3)

A CSL structure `⟨C, ξ⟩` of a signature `⟨Γ, Δ, Ψ⟩` is a category `C` with a mixed variant functor
`ξF` for each functor symbol `F`, a family of morphisms `ξα_{A₁, …, Aₙ} : ξK(A) → ξL(A)` for each
natural transformation symbol `α : K →· L`, and a family of functions on hom-sets for each
factorizer symbol.

Main definitions:

* `FExp.obj ξ K A`: the object `ξK(A₁, …, Aₙ)` for objects `A₁, …, Aₙ` of `C`.
* `CSig.Assignment`: the assignment `ξ` of a CSL structure (Def 2.3.1).
* `CStruct`: CSL structures `⟨C, ξ⟩` (Def 2.3.1).
* `CStruct.Hom`: CSL structure morphisms (Def 2.3.3), and the category `CMod` (Def 2.3.4).

Main results:

* `FExp.obj_subst`: `ξ(K[L₁, …, Lₙ])(A) = ξK(ξL₁(A), …, ξLₙ(A))` (Prop 2.1.18 on objects).
* `FExp.obj_map`: a functor `T` that commutes with the functor symbols commutes with every
  closed functorial expression, on objects: `T(ξK(A)) = ζK(T(A))`.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁ v₂ u₂ v₃ u₃ v u

variable {C : Type u₁} [Category.{v₁} C] {D : Type u₂} [Category.{v₂} D]
  {E : Type u₃} [Category.{v₃} E]

namespace MixedFunctor

variable {n : ℕ}

theorem coerceF_obj_ofC (V w : Fin n → Var) (h : V ≤ w) (A : Fin n → C) :
    (coerceF V w h).obj (fun j => VarCat.ofC (w j) (A j)) = fun j => VarCat.ofC (V j) (A j) :=
  funext fun _ => VarCat.embedObj_ofC _ _ _ _

/-- `Gᵘ|_w` on objects coming from `C`. -/
theorem argFunctor_obj_ofC {V : Fin n → Var} (G : MixedFunctor C V) (u : Var)
    (w : Fin n → Var) (h : ∀ j, u * V j ≤ w j) (A : Fin n → C) :
    (argFunctor G u w h).obj (fun j => VarCat.ofC (w j) (A j)) =
      VarCat.ofC u (G.obj (fun j => VarCat.ofC (V j) (A j))) := by
  cases u with
  | pos =>
    change G.obj ((coerceF V w _).obj _) = _
    rw [coerceF_obj_ofC]
    rfl
  | neg =>
    change G.obj ((coerceF V (fun j => .neg * w j) _).obj
      (fun j => VarCat.negObj (w j) (VarCat.ofC (w j) (A j)))) = _
    simp only [VarCat.negObj_ofC]
    rw [coerceF_obj_ofC]
    rfl
  | free => rfl
  | fixed =>
    change G.obj ((coerceF V _ _).obj ((coerceF _ w _).obj _)) = _
    rw [coerceF_obj_ofC, coerceF_obj_ofC]
    rfl

end MixedFunctor

namespace FExp

open MixedFunctor

variable {Γ : FSig} {n m : ℕ}

/-- The object `ξK(A₁, …, Aₙ)` of `C`, for objects `A₁, …, Aₙ` of `C` (Hagino, Def 2.3.1). -/
def obj (ξ : Γ.Assignment C) (K : FExp Γ n) (A : Fin n → C) : C :=
  (K.interp ξ).obj (fun j => VarCat.ofC _ (A j))

@[simp] theorem obj_var (ξ : Γ.Assignment C) (i : Fin n) (A : Fin n → C) :
    (var i).obj ξ A = A i := by
  change VarCat.posEquiv.functor.obj (VarCat.embedObj _ _ _ (VarCat.ofC _ (A i))) = _
  rw [VarCat.embedObj_ofC]
  rfl

theorem obj_app (ξ : Γ.Assignment C) {k : ℕ} {v : Fin k → Var} (F : Γ.Sym k v)
    (E : Fin k → FExp Γ n) (A : Fin n → C) :
    (app F E).obj ξ A = (ξ F).obj (fun k => VarCat.ofC (v k) ((E k).obj ξ A)) :=
  congrArg (ξ F).obj (funext fun _ => argFunctor_obj_ofC _ _ _ _ A)

/-- Hagino, Prop 2.1.18 on objects: `ξ(K[L₁, …, Lₙ])(A) = ξK(ξL₁(A), …, ξLₙ(A))`. -/
theorem obj_subst (ξ : Γ.Assignment C) (K : FExp Γ n) (L : Fin n → FExp Γ m) (A : Fin m → C) :
    (K.subst L).obj ξ A = K.obj ξ (fun i => (L i).obj ξ A) := by
  induction K with
  | var i => rw [subst_var', obj_var]
  | app F E ih => simp only [subst_app, obj_app, ih]

/-- A functor `T` with `T ∘ ξF = ζF ∘ (T^{v₁} × ⋯ × T^{vₖ})` for every functor symbol `F`
(Hagino, Def 2.3.3 (1)) satisfies `T(ξK(A₁, …, Aₙ)) = ζK(T(A₁), …, T(Aₙ))` for every closed
functorial expression `K`. -/
theorem obj_map (T : C ⥤ D) (ξ : Γ.Assignment C) (ζ : Γ.Assignment D)
    (hT : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : Γ.Sym k v),
      ξ F ⋙ T = Functor.pi (fun j => VarCat.map T (v j)) ⋙ ζ F)
    (K : FExp Γ n) (A : Fin n → C) :
    T.obj (K.obj ξ A) = K.obj ζ (fun i => T.obj (A i)) := by
  induction K with
  | var i => simp only [obj_var]
  | app F E ih =>
    rw [obj_app, obj_app]
    refine (Functor.congr_obj (hT F) _).trans (congrArg (ζ F).obj (funext fun k => ?_))
    change (VarCat.map T _).obj (VarCat.ofC _ _) = _
    rw [VarCat.map_obj_ofC, ih]

end FExp

/-- Hagino, Def 2.3.1: the assignment `ξ` of a CSL structure `⟨C, ξ⟩` of a signature `S`.

1. a mixed variant functor `ξF : C^{v₁} × ⋯ × C^{vₖ} → C` for each functor symbol `F` of varity
   `v₁ … vₖ`;
2. a morphism `ξα_{A₁, …, Aₙ} : ξK(A₁, …, Aₙ) → ξL(A₁, …, Aₙ)` for each natural transformation
   symbol `α : K →· L` of `n` variables and objects `A₁, …, Aₙ`;
3. a function `ξψ_{A₁, …, Aₙ} : ∏ᵢ Hom(ξKᵢ(A), ξLᵢ(A)) → Hom(ξK(A), ξL(A))` for each factorizer
   symbol `ψ` with premises `Kᵢ → Lᵢ` and conclusion `K → L`. -/
structure CSig.Assignment (S : CSig) (C : Type u₁) [Category.{v₁} C] where
  /-- The functors assigned to the functor symbols. -/
  fn : S.Γ.Assignment C
  /-- The morphisms assigned to the natural transformation symbols. -/
  nt : ∀ {n : ℕ} (α : S.NT n) (A : Fin n → C), (S.ntDom α).obj fn A ⟶ (S.ntCod α).obj fn A
  /-- The functions assigned to the factorizer symbols. -/
  fac : ∀ {n m : ℕ} (ψ : S.Fac n m) (A : Fin n → C),
    (∀ i, (S.facPremDom ψ i).obj fn A ⟶ (S.facPremCod ψ i).obj fn A) →
      ((S.facDom ψ).obj fn A ⟶ (S.facCod ψ).obj fn A)

/-- Hagino, Def 2.3.1: a CSL structure `⟨C, ξ⟩` of a signature `S`: a category `C` with an
assignment `ξ`. -/
structure CStruct (S : CSig) where
  /-- The objects of the category `C`. -/
  carrier : Type u
  /-- The category `C`. -/
  [cat : Category.{v} carrier]
  /-- The assignment `ξ`. -/
  ξ : S.Assignment carrier

attribute [instance] CStruct.cat

namespace CStruct

variable {S : CSig}

/-- Hagino, Def 2.3.3: a CSL structure morphism `T : ⟨C, ξ⟩ → ⟨D, ζ⟩`: a functor `T : C → D`
which commutes with the functors, natural transformations and factorizers assigned to the
symbols. Since `ξK(A)` and `ζK(T(A))` are only propositionally equal (`FExp.obj_map`), the
conditions on natural transformations and factorizers are stated up to `eqToHom`. The two
structures may live in different universes (the free structure of Section 2.6 is in `Type`). -/
@[ext] structure Hom (X : CStruct.{v₁, u₁} S) (Y : CStruct.{v₂, u₂} S) where
  /-- The functor `T`. -/
  functor : X.carrier ⥤ Y.carrier
  /-- (1) `T ∘ ξF = ζF ∘ (T^{v₁} × ⋯ × T^{vₖ})`. -/
  map_fn : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : S.Γ.Sym k v),
    X.ξ.fn F ⋙ functor = Functor.pi (fun j => VarCat.map functor (v j)) ⋙ Y.ξ.fn F
  /-- (2) `T(ξα_{A₁, …, Aₙ}) = ζα_{T(A₁), …, T(Aₙ)}`. -/
  map_nt : ∀ {n : ℕ} (α : S.NT n) (A : Fin n → X.carrier),
    functor.map (X.ξ.nt α A) =
      eqToHom (FExp.obj_map functor _ _ map_fn _ A) ≫ Y.ξ.nt α (fun i => functor.obj (A i)) ≫
        eqToHom (FExp.obj_map functor _ _ map_fn _ A).symm
  /-- (3) `T(ξψ_{A₁, …, Aₙ}(f₁, …, fₘ)) = ζψ_{T(A₁), …, T(Aₙ)}(T(f₁), …, T(fₘ))`. -/
  map_fac : ∀ {n m : ℕ} (ψ : S.Fac n m) (A : Fin n → X.carrier)
    (f : ∀ i, (S.facPremDom ψ i).obj X.ξ.fn A ⟶ (S.facPremCod ψ i).obj X.ξ.fn A),
    functor.map (X.ξ.fac ψ A f) =
      eqToHom (FExp.obj_map functor _ _ map_fn _ A) ≫
        Y.ξ.fac ψ (fun i => functor.obj (A i)) (fun i =>
          eqToHom (FExp.obj_map functor _ _ map_fn _ A).symm ≫ functor.map (f i) ≫
            eqToHom (FExp.obj_map functor _ _ map_fn _ A)) ≫
        eqToHom (FExp.obj_map functor _ _ map_fn _ A).symm

namespace Hom

/-- The identity structure morphism: the identity functor. -/
def id (X : CStruct.{v₁, u₁} S) : Hom X X where
  functor := 𝟭 _
  map_fn _ _ F := by simp only [VarCat.map_id]; rfl
  map_nt α A := by simp
  map_fac ψ A f := by simp

/-- Composition of structure morphisms: the composite of the functors. -/
def comp {X : CStruct.{v₁, u₁} S} {Y : CStruct.{v₂, u₂} S} {Z : CStruct.{v₃, u₃} S}
    (T : Hom X Y) (T' : Hom Y Z) : Hom X Z where
  functor := T.functor ⋙ T'.functor
  map_fn _ _ F := by
    rw [← Functor.assoc, T.map_fn, Functor.assoc, T'.map_fn, ← Functor.assoc]
    simp only [VarCat.map_comp]
    rfl
  map_nt α A := by simp [T.map_nt, T'.map_nt, eqToHom_map]
  map_fac ψ A f := by simp [T.map_fac, T'.map_fac, eqToHom_map]

end Hom

/-- Hagino, Def 2.3.4: the category `CMod(S)` of CSL structures of `S` and structure
morphisms. -/
instance : Category (CStruct.{v₁, u₁} S) where
  Hom := Hom
  id := Hom.id
  comp := Hom.comp

end CStruct

end CPL
