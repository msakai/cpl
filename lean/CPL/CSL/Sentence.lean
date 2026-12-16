module

public import CPL.CSL.DenotationSubst

/-!
# CSL sentences and satisfaction (Hagino, Section 2.5)

A CSL sentence is a conditional equation `e₁ = e₁' ∧ … ∧ eₙ = eₙ' ⇒ e = e'` whose sides are typed
in a common morphism variable environment `ρ`, both sides of each equation with the same type. A
structure satisfies it if, for all objects `A` and assignments `ω`, the denotations of the
conclusion agree whenever those of every premise agree.

The sides of an equation are annotated expressions (`docs/deviations.md` D6): the paper writes
expressions and takes their most general annotations (Prop 2.4.8).

Main definitions:

* `TEq ρ`: typed equations `ρ ⊢ e = e' : K → L`; `TEq.Holds ξ A ω`.
* `CEq S`: typed conditional equations (Def 2.5.1).
* `CSig.Assignment.Satisfies`, `CStruct.Satisfies`: satisfaction (Def 2.5.2).
* `CSig.Assignment.Models`, `CStruct.Models`: satisfaction of every equation of a theory.
* `TEq.inst`: the instance `(e[K₁, …, Kₗ])[e₁'', …/f₁, …]` of an equation (as in Def 2.6.5 (6)).

Main results:

* `TEq.holds_inst`: an instance holds at `A`, `ω` iff the equation holds at `ξK₁(A), …` under the
  assignment `f ↦ ξe_f''`.
* `CSig.Assignment.Satisfies.inst`: satisfaction is closed under instances: if the premises of an
  instance hold, so does its conclusion.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁ v u

variable {C : Type u₁} [Category.{v₁} C] {S : CSig}

open AExp

/-- A typed equation `ρ ⊢ e = e' : K → L`: two annotated expressions with the same type. -/
structure TEq {V : Type} {l : ℕ} (ρ : Ctx S V l) where
  /-- The left-hand side `e`. -/
  lhs : AExp S V l
  /-- The right-hand side `e'`. -/
  rhs : AExp S V l
  /-- The common domain `K`. -/
  dom : FExp S.Γ l
  /-- The common codomain `L`. -/
  cod : FExp S.Γ l
  lhs_ty : HasType ρ lhs dom cod
  rhs_ty : HasType ρ rhs dom cod

namespace TEq

variable {V W : Type} {l m : ℕ} {ρ : Ctx S V l}

/-- `(ξe)_A = (ξe')_A` under `ω`. -/
def Holds (E : TEq ρ) (ξ : S.Assignment C) (A : Fin l → C) (ω : MorAssignment ξ ρ A) : Prop :=
  den ξ A ω E.lhs _ _ E.lhs_ty = den ξ A ω E.rhs _ _ E.rhs_ty

/-- The instance `(e[K₁, …, Kₗ])[σ] = (e'[K₁, …, Kₗ])[σ]` of `e = e'`, for closed functorial
expressions `Ms = K₁, …, Kₗ` and annotated expressions `σ(f) : ρ(f)[K₁, …, Kₗ]`. -/
def inst (E : TEq ρ) (Ms : Fin l → FExp S.Γ m) {ρ' : Ctx S W m} (σ : V → AExp S W m)
    (hσ : ∀ f, HasType ρ' (σ f) ((ρ f).1.subst Ms) ((ρ f).2.subst Ms)) : TEq ρ' where
  lhs := (E.lhs.subst Ms).bind σ
  rhs := (E.rhs.subst Ms).bind σ
  dom := E.dom.subst Ms
  cod := E.cod.subst Ms
  lhs_ty := (E.lhs_ty.subst Ms).bind hσ
  rhs_ty := (E.rhs_ty.subst Ms).bind hσ

/-- The assignment `f ↦ ξσ(f)` at `ξK₁(A), …, ξKₗ(A)`, induced by an instance. -/
def instAssignment (ξ : S.Assignment C) (Ms : Fin l → FExp S.Γ m) {ρ' : Ctx S W m}
    {σ : V → AExp S W m} (hσ : ∀ f, HasType ρ' (σ f) ((ρ f).1.subst Ms) ((ρ f).2.subst Ms))
    (A : Fin m → C) (ω : MorAssignment ξ ρ' A) :
    MorAssignment ξ ρ (fun i => (Ms i).obj ξ.fn A) :=
  fun f => eqToHom (FExp.obj_subst _ _ _ _).symm ≫ den ξ A ω (σ f) _ _ (hσ f) ≫
    eqToHom (FExp.obj_subst _ _ _ _)

/-- An instance of an equation holds at `A` under `ω` iff the equation holds at
`ξK₁(A), …, ξKₗ(A)` under `f ↦ ξσ(f)`. -/
theorem holds_inst (E : TEq ρ) (ξ : S.Assignment C) (Ms : Fin l → FExp S.Γ m)
    {ρ' : Ctx S W m} (σ : V → AExp S W m)
    (hσ : ∀ f, HasType ρ' (σ f) ((ρ f).1.subst Ms) ((ρ f).2.subst Ms))
    (A : Fin m → C) (ω : MorAssignment ξ ρ' A) :
    (E.inst Ms σ hσ).Holds ξ A ω ↔
      E.Holds ξ (fun i => (Ms i).obj ξ.fn A) (instAssignment ξ Ms hσ A ω) := by
  have hω : ∀ f, den ξ A ω (σ f) _ _ (hσ f) ≍ instAssignment ξ Ms hσ A ω f := fun f => by
    simp only [instAssignment, heq_eqToHom_comp_iff, heq_comp_eqToHom_iff, HEq.refl]
  have hl := den_subst ξ Ms A _ _ hω E.lhs_ty (E.lhs_ty.subst Ms)
  have hr := den_subst ξ Ms A _ _ hω E.rhs_ty (E.rhs_ty.subst Ms)
  simp only [Holds, inst]
  rw [den_bind ξ (ρ := ρ.subst Ms) hσ A ω (E.lhs_ty.subst Ms),
    den_bind ξ (ρ := ρ.subst Ms) hσ A ω (E.rhs_ty.subst Ms)]
  exact ⟨fun h => eq_of_heq (hl.symm.trans ((heq_of_eq h).trans hr)),
    fun h => eq_of_heq (hl.trans ((heq_of_eq h).trans hr.symm))⟩

end TEq

/-- Hagino, Def 2.5.1: a typed CSL conditional equation
`ρ ⊢ e₁ = e₁' : K₁ → L₁ ∧ … ∧ eₙ = eₙ' : Kₙ → Lₙ ⇒ e = e' : K → L`. -/
structure CEq (S : CSig) where
  /-- The number of variables of the annotations. -/
  l : ℕ
  /-- The morphism variables. -/
  V : Type
  /-- The morphism variable environment. -/
  ρ : Ctx S V l
  /-- The number of premises. -/
  n : ℕ
  /-- The premises `eᵢ = eᵢ'`. -/
  prem : Fin n → TEq ρ
  /-- The conclusion `e = e'`. -/
  concl : TEq ρ

/-- An unconditional equation `ρ ⊢ e = e' : K → L`. -/
def CEq.ofTEq {V : Type} {l : ℕ} {ρ : Ctx S V l} (E : TEq ρ) : CEq S :=
  ⟨l, V, ρ, 0, Fin.elim0, E⟩

/-- A CSL theory: a set of conditional equations. -/
abbrev CTheory (S : CSig) : Type 1 := Set (CEq S)

namespace CSig.Assignment

/-- Hagino, Def 2.5.2: `⟨C, ξ⟩ ⊨ e₁ = e₁' ∧ … ⇒ e = e'`: for all objects `A` and assignments
`ω`, either some premise fails or the conclusion holds. -/
def Satisfies (ξ : S.Assignment C) (φ : CEq S) : Prop :=
  ∀ (A : Fin φ.l → C) (ω : MorAssignment ξ φ.ρ A),
    (∀ i, (φ.prem i).Holds ξ A ω) → φ.concl.Holds ξ A ω

/-- `ξ` satisfies every equation of the theory `Θ`. -/
def Models (ξ : S.Assignment C) (Θ : CTheory S) : Prop :=
  ∀ φ ∈ Θ, ξ.Satisfies φ

/-- Satisfaction is closed under instances: if `⟨C, ξ⟩` satisfies `φ` and the instances of the
premises of `φ` hold at `A` under `ω`, so does the instance of its conclusion. This is the soundness
of rule (6) of Def 2.6.5. -/
theorem Satisfies.inst {ξ : S.Assignment C} {φ : CEq S} (hφ : ξ.Satisfies φ) {W : Type} {m : ℕ}
    (Ms : Fin φ.l → FExp S.Γ m) {ρ' : Ctx S W m} (σ : φ.V → AExp S W m)
    (hσ : ∀ f, HasType ρ' (σ f) ((φ.ρ f).1.subst Ms) ((φ.ρ f).2.subst Ms))
    (A : Fin m → C) (ω : MorAssignment ξ ρ' A)
    (hprem : ∀ i, ((φ.prem i).inst Ms σ hσ).Holds ξ A ω) :
    (φ.concl.inst Ms σ hσ).Holds ξ A ω :=
  (TEq.holds_inst _ _ _ _ _ _ _).mpr
    (hφ _ _ fun i => (TEq.holds_inst _ _ _ _ _ _ _).mp (hprem i))

end CSig.Assignment

namespace CStruct

/-- Hagino, Def 2.5.2: `⟨C, ξ⟩ ⊨ φ`. -/
def Satisfies (X : CStruct.{v, u} S) (φ : CEq S) : Prop := X.ξ.Satisfies φ

/-- `⟨C, ξ⟩` is a model of the theory `Θ`. -/
def Models (X : CStruct.{v, u} S) (Θ : CTheory S) : Prop := X.ξ.Models Θ

end CStruct

end CPL
