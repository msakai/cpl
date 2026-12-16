module

public import CPL.CSL.FreeCat

/-!
# Soundness of the congruence of the free category

Expressions related by `≡` (Def 2.6.5, with the extra laws of `docs/deviations.md` D8) have the
same denotation in every CSL structure satisfying `Θ`. This is the well-definedness of the functor
`T(⟨e⟩) = ζe` in the proof of Hagino, Thm 2.6.9.

Main results:

* `AExp.den_vcomp`: the denotation of a composite in `C^v`.
* `FreeCat.Rel.sound`: `e ≡ e'` implies `ζe = ζe'` in every model of `Θ`.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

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
