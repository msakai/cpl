module

public import CPL.CSL.FreeCat

/-!
# Soundness of the congruence of the free category

Expressions related by `≡` (Def 2.6.5, with the extra laws of `docs/deviations.md` D8) have the
same denotation in every CSL structure satisfying `Θ`. This is the well-definedness of the functor
`T(⟨e⟩) = ζe` in the proof of Hagino, Thm 2.6.9.

Main results:

* `VarCat.ofHom_eqToHom`, `VarCat.ofHom_comp`: `ofHom` preserves identities and composition.
* `AExp.den_vcomp`: the denotation of a composite in `C^v`.
* `FreeCat.Rel.sound`: `e ≡ e'` implies `ζe = ζe'` in every model of `Θ`.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-- The composite in `C^v` of `f : O(a) →ᵛ O(b)` and `g : O(b) →ᵛ O(c)`, as a morphism of `C`. -/
def Var.compHom {α : Type*} (O : α → C) : (v : Var) → {a b c : α} →
    (O (v.src a b) ⟶ O (v.tgt a b)) → (O (v.src b c) ⟶ O (v.tgt b c)) →
      (O (v.src a c) ⟶ O (v.tgt a c))
  | .neg, _, _, _, f, g => g ≫ f
  | .pos, _, _, _, f, g => f ≫ g
  | .free, _, _, _, f, g => f ≫ g
  | .fixed, _, _, _, f, g => f ≫ g

namespace VarCat

/-- `ofHom` sends an `eqToHom` to an identity. -/
theorem ofHom_eqToHom (v : Var) {X : C} (p : v.src X X = v.tgt X X) (h : v = .fixed → X = X) :
    VarCat.ofHom v (eqToHom p) h = 𝟙 _ := by
  cases v <;> rfl

/-- `ofHom` preserves composition. -/
theorem ofHom_comp {α : Type*} (O : α → C) (v : Var) {a b c : α}
    (f : O (v.src a b) ⟶ O (v.tgt a b)) (g : O (v.src b c) ⟶ O (v.tgt b c))
    (h₁ : v = .fixed → O a = O b) (h₂ : v = .fixed → O b = O c)
    (h₃ : v = .fixed → O a = O c) :
    VarCat.ofHom v (X := O a) (Y := O b)
        (eqToHom (Var.src_map O _ _ _).symm ≫ f ≫ eqToHom (Var.tgt_map O _ _ _)) h₁ ≫
      VarCat.ofHom v (X := O b) (Y := O c)
        (eqToHom (Var.src_map O _ _ _).symm ≫ g ≫ eqToHom (Var.tgt_map O _ _ _)) h₂ =
      VarCat.ofHom v (X := O a) (Y := O c)
        (eqToHom (Var.src_map O _ _ _).symm ≫ Var.compHom O v f g ≫
          eqToHom (Var.tgt_map O _ _ _)) h₃ := by
  have key : ∀ {X Y Z : C} (p₁ : X = X) (p₂ : Y = Y) (p₃ : Y = Y) (p₄ : Z = Z) (p₅ : X = X)
      (p₆ : Z = Z) (f : X ⟶ Y) (g : Y ⟶ Z),
      (eqToHom p₁ ≫ f ≫ eqToHom p₂) ≫ eqToHom p₃ ≫ g ≫ eqToHom p₄ =
        eqToHom p₅ ≫ (f ≫ g) ≫ eqToHom p₆ := by
    intros; simp
  cases v
  · exact key _ _ _ _ _ _ f g
  · exact key _ _ _ _ _ _ g f
  · rfl
  · exact Subsingleton.elim _ _

end VarCat

namespace AExp

variable {S : CSig} {V : Type} {l : ℕ} (ξ : S.Assignment C) {ρ : Ctx S V l} (A : Fin l → C)
  (ω : MorAssignment ξ ρ A)

/-- The denotation of a composite in `C^v`. -/
theorem den_vcomp (v : Var) {e e' : AExp S V l} {K L M : FExp S.Γ l}
    (h : HasType ρ e (v.src K L) (v.tgt K L)) (h' : HasType ρ e' (v.src L M) (v.tgt L M))
    (hfix : v = .fixed → e = .id K) (hfix' : v = .fixed → e' = .id L) :
    den ξ A ω (vcomp v e' e) _ _ (HasType.vcomp v h h' hfix hfix') =
      Var.compHom (FExp.obj ξ.fn · A) v (den ξ A ω e _ _ h) (den ξ A ω e' _ _ h') := by
  cases v with
  | pos => exact den_comp ξ A ω h' h
  | neg => exact den_comp ξ A ω h h'
  | free => exact den_comp ξ A ω h' h
  | fixed =>
    obtain rfl := hfix rfl
    obtain rfl := hfix' rfl
    have h₁ : K = L := h.id_inv
    have h₂ : L = M := h'.id_inv
    subst h₁ h₂
    exact (Category.comp_id _).symm

end AExp

namespace FreeCat

open AExp

variable {S : CSig} {Θ : CTheory S}

/-- Soundness of `≡`: related expressions have the same denotation in every structure satisfying
`Θ` (the well-definedness in the proof of Hagino, Thm 2.6.9). -/
theorem Rel.sound {ζ : S.Assignment C} (hζ : ζ.Models Θ) (A : Fin 0 → C)
    (ω : MorAssignment ζ (Ctx.empty S 0) A) {K L : GFExp S} {e e' : GExp S}
    (hr : Rel Θ K L e e') (h : HasType (Ctx.empty S 0) e K L)
    (h' : HasType (Ctx.empty S 0) e' K L) : den ζ A ω e K L h = den ζ A ω e' K L h' := by
  induction hr with
  | refl => rfl
  | symm _ ih => exact (ih h' h).symm
  | trans r₁ _ ih₁ ih₂ => exact (ih₁ h r₁.typed.2).trans (ih₂ _ h')
  | comp r₁ r₂ ih₁ ih₂ =>
    rw [den_comp ζ A ω r₁.typed.1 r₂.typed.1, den_comp ζ A ω r₁.typed.2 r₂.typed.2,
      ih₁ _ r₁.typed.2, ih₂ _ r₂.typed.2]
  | id_comp he =>
    rw [den_comp ζ A ω (.id _) he]
    simp
  | comp_id he =>
    rw [den_comp ζ A ω he (.id _)]
    simp
  | assoc h₁ h₂ h₃ =>
    rw [den_comp ζ A ω (.comp h₁ h₂) h₃, den_comp ζ A ω h₁ h₂, den_comp ζ A ω h₁ (.comp h₂ h₃),
      den_comp ζ A ω h₂ h₃, Category.assoc]
  | fn F r hfix hfix' ih =>
    rw [den_fn ζ A ω F _ _ _ (fun i => (r i).typed.1) hfix,
      den_fn ζ A ω F _ _ _ (fun i => (r i).typed.2) hfix']
    congr 1
    funext i
    exact ih i _ _
  | fac ψ Ks r ih =>
    rw [den_fac ζ A ω ψ Ks _ (fun i => (r i).typed.1),
      den_fac ζ A ω ψ Ks _ (fun i => (r i).typed.2)]
    congr 3
    funext i
    rw [ih i _ (r i).typed.2]
  | @fn_id k v F Ks =>
    have hs : ∀ i, HasType (Ctx.empty S 0) (AExp.id (Ks i)) ((v i).src (Ks i) (Ks i))
        ((v i).tgt (Ks i) (Ks i)) := fun i => by
      rw [Var.src_self, Var.tgt_self]; exact .id _
    rw [den_fn ζ A ω F _ Ks Ks hs (fun _ _ => rfl)]
    simp only [denFn, den]
    simp only [eqToHom_trans, VarCat.ofHom_eqToHom]
    erw [CategoryTheory.Functor.map_id]
    simp
  | @fn_comp k v F es es' Ks Ls Ms hs hfix hs' hfix' =>
    rw [den_comp ζ A ω (.fn F es' Ls Ms hs' hfix') (.fn F es Ks Ls hs hfix),
      den_fn ζ A ω F es Ks Ls hs hfix, den_fn ζ A ω F es' Ls Ms hs' hfix',
      den_fn ζ A ω F _ Ks Ms (fun i => HasType.vcomp (v i) (hs i) (hs' i) (hfix i) (hfix' i))
        (fun i hv => vcomp_fixed (v i) hv (hfix i))]
    simp only [denFn, Category.assoc, eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
    rw [← Functor.map_comp_assoc]
    congr 3
    funext i
    rw [den_vcomp ζ A ω (v i) (hs i) (hs' i) (hfix i) (hfix' i)]
    exact VarCat.ofHom_comp (FExp.obj ζ.fn · A) (v i) _ _ _ _ _
  | @inst φ hφ Ms σ hσ _ ih =>
    exact (hζ φ hφ).inst Ms σ hσ A ω fun i => ih i _ _
end FreeCat

end CPL
