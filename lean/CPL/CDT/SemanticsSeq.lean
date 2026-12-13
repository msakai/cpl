module

public import CPL.CDT.Semantics
public import CPL.CSL.Reduct

/-!
# Prop 3.4.4 for sequences of declarations

A CSL structure of a declaration sequence `D₁, …, Dₗ` (Def 3.4.3) is a model of the final theory.
For the declaration `Dᵢ`, restricting such a model along the later extensions gives a model of the
equations of `Dᵢ` (`DeclSeq.models_declEqs`), so the results of `CPL/CDT/Semantics.lean` apply:
the functor declared by `Dᵢ` is `Left[F⃗, G⃗]` (resp. `Right[F⃗, G⃗]`)
(`DeclSeq.leftFunctor_eq`, `DeclSeq.rightFunctor_eq`).
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

namespace DeclSeq

/-- Concatenation of declaration sequences. -/
def append : {S₁ S₂ S₃ : CSig} → DeclSeq S₁ S₂ → DeclSeq S₂ S₃ → DeclSeq S₁ S₃
  | _, _, _, .nil _, ds => ds
  | _, _, _, .cons D hD ds₁, ds => .cons D hD (ds₁.append ds)

theorem theoryFrom_append {S₁ S₂ S₃ : CSig} (ds₁ : DeclSeq S₁ S₂) (ds₂ : DeclSeq S₂ S₃)
    (h : S₁.Γ.NoFree) (Θ : CTheory S₁) :
    (ds₁.append ds₂).theoryFrom h Θ = ds₂.theoryFrom (ds₁.noFree h) (ds₁.theoryFrom h Θ) := by
  induction ds₁ with
  | nil => rfl
  | cons D hD ds₁ ih => exact ih _ _ _

variable {C : Type u₁} [Category.{v₁} C]

/-- A model of the theory obtained from `Θ` by a declaration sequence restricts to a model of
`Θ`. -/
theorem models_reduct {S S' : CSig} (ds : DeclSeq S S') (h : S.Γ.NoFree) (Θ : CTheory S)
    (ξ : S'.Assignment C) (hξ : ξ.Models (ds.theoryFrom h Θ)) : (ξ.reduct ds.hom).Models Θ := by
  induction ds with
  | nil S => rw [hom, CSig.Assignment.reduct_id]; exact hξ
  | @cons S S' D hD ds ih =>
    have h' := ih (D.extΓ_noFree h) (S.declTheory D h hD Θ) ξ hξ
    rw [hom, CSig.Assignment.reduct_comp]
    exact (CSig.Assignment.models_rename_iff _ _ Θ).1
      fun φ hφ => h' φ (S.rename_subset_declTheory D h hD Θ hφ)

/-- In a model of a declaration sequence `ds₁, D, ds₂` (from the empty signature), the reduct
along `ds₂` satisfies the equations of `D` (Def 3.4.1). -/
theorem models_declEqs {S S' : CSig} (ds₁ : DeclSeq CSig.empty S) (D : Decl S.Γ) (hD : D.Valid)
    (ds₂ : DeclSeq (S.extend D) S') (ξ : S'.Assignment C)
    (hξ : ξ.Models (ds₁.append (.cons D hD ds₂)).theory) :
    (ξ.reduct ds₂.hom).Models (S.declEqs D (ds₁.noFree CSig.empty_noFree) hD) := by
  have h := models_reduct ds₂ _ _ ξ (by
    rw [theory, theoryFrom_append] at hξ
    exact hξ)
  exact fun φ hφ => h φ (S.declEqs_subset_declTheory D _ hD _ hφ)

/-- Hagino, Prop 3.4.4: in a structure of a declaration sequence, a functor `L` declared by
`left object L(X⃗) with ψ is α⃗ : E⃗ → E⃗' end object` is `Left[F⃗, G⃗]`. -/
theorem leftFunctor_eq {S S' : CSig} (ds₁ : DeclSeq CSig.empty S) (D : Decl S.Γ)
    (hD : D.Valid) (ds₂ : DeclSeq (S.extend D) S') (ξ : S'.Assignment C)
    (hξ : ξ.Models (ds₁.append (.cons D hD ds₂)).theory) (hl : D.side = .left) :
    leftFunctor (DeclSem.leftAt _ hD (ξ.reduct ds₂.hom) hl
        (models_declEqs ds₁ D hD ds₂ ξ hξ)) =
      ξ.fn (ds₂.hom.fsig.map (S.newSym D)) :=
  DeclSem.leftFunctor_eq _ hD _ hl _

/-- Hagino, Prop 3.4.4: in a structure of a declaration sequence, a functor `R` declared by
`right object R(X⃗) with ψ is α⃗ : E⃗ → E⃗' end object` is `Right[F⃗, G⃗]`. -/
theorem rightFunctor_eq {S S' : CSig} (ds₁ : DeclSeq CSig.empty S) (D : Decl S.Γ)
    (hD : D.Valid) (ds₂ : DeclSeq (S.extend D) S') (ξ : S'.Assignment C)
    (hξ : ξ.Models (ds₁.append (.cons D hD ds₂)).theory) (hr : D.side = .right) :
    rightFunctor (DeclSem.rightAt _ hD (ξ.reduct ds₂.hom) hr
        (models_declEqs ds₁ D hD ds₂ ξ hξ)) =
      ξ.fn (ds₂.hom.fsig.map (S.newSym D)) :=
  DeclSem.rightFunctor_eq _ hD _ hr _

end DeclSeq

end CPL
