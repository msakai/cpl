module

public import CPL.CSL.Signature

/-!
# CSL expressions and their types (Hagino, Section 2.4)

Expressions denote morphisms. They are built from the identity, composition, natural
transformation symbols, factorizer symbols, functor symbols and morphism variables. An annotated
expression records, at each identity, natural transformation and factorizer, the closed functorial
expressions at which it is used.

Typing is extrinsic (`PLAN.md` §2.3-3): annotated expressions are raw syntax, and
`AExp.HasType ρ e K L` is the judgement `ρ ⊢ e : K → L` of Def 2.4.5, an inductive `Prop`. Every
annotated expression has at most one type, computed syntactically by `AExp.type`
(`AExp.HasType.eq_type`).

The annotations of an annotated expression are closed functorial expressions of a fixed number `l`
of variables, the index of `AExp S V l`. The typing rules force this in the paper too: all the
expressions in a typing derivation have the number of variables of its conclusion.

Main definitions:

* `Exp S V`: CSL expressions over the morphism variables `V` (Def 2.4.1).
* `AExp S V l`: annotated expressions (Def 2.4.1), `AExp.skeleton`.
* `FExp.MoreGeneral`, `FExp.Unifiable`, `AExp.MoreGeneral`: Def 2.4.2, 2.4.3, 2.4.6.
* `AExp.subst`: `e[K₁, …, Kₗ]`, substitution into the annotations (Def 2.4.6).
* `AExp.HasType`: the typing rules (Def 2.4.5).

Main results:

* `AExp.HasType.eq_type`, `AExp.HasType.unique`: types are unique.
* `AExp.HasType.subst`: Prop 2.4.7, typing is preserved by substitution into the annotations.
-/

@[expose] public section

namespace CPL

/-- `e : K →ᵛ L` (Def 2.4.5 (5)) is a morphism `K → L` for `v = +, ⊥, ⊤` and `L → K` for `v = −`:
`v.src K L` is its domain. -/
def Var.src {α : Type*} : Var → α → α → α
  | .neg, _, L => L
  | _, K, _ => K

/-- `e : K →ᵛ L` (Def 2.4.5 (5)) is a morphism `K → L` for `v = +, ⊥, ⊤` and `L → K` for `v = −`:
`v.tgt K L` is its codomain. -/
def Var.tgt {α : Type*} : Var → α → α → α
  | .neg, K, _ => K
  | _, _, L => L

theorem Var.src_map {α β : Type*} (f : α → β) (v : Var) (a b : α) :
    f (v.src a b) = v.src (f a) (f b) := by
  cases v <;> rfl

theorem Var.tgt_map {α β : Type*} (f : α → β) (v : Var) (a b : α) :
    f (v.tgt a b) = v.tgt (f a) (f b) := by
  cases v <;> rfl

@[simp] theorem Var.src_self {α : Type*} (v : Var) (a : α) : v.src a a = a := by
  cases v <;> rfl

@[simp] theorem Var.tgt_self {α : Type*} (v : Var) (a : α) : v.tgt a a = a := by
  cases v <;> rfl

@[simp] theorem Var.src_src_tgt {α : Type*} (v : Var) (a b : α) :
    v.src (v.src a b) (v.tgt a b) = a := by
  cases v <;> rfl

@[simp] theorem Var.tgt_src_tgt {α : Type*} (v : Var) (a b : α) :
    v.tgt (v.src a b) (v.tgt a b) = b := by
  cases v <;> rfl

namespace FExp

variable {Γ : FSig}

/-- Hagino, Def 2.4.2: `K` (of `n` variables) is more general than `K'` (of `m` variables) if
`K[K₁, …, Kₙ] ≡ K'` for some `K₁, …, Kₙ`. -/
def MoreGeneral {n m : ℕ} (K : FExp Γ n) (K' : FExp Γ m) : Prop :=
  ∃ Ks : Fin n → FExp Γ m, K.subst Ks = K'

/-- Hagino, Def 2.4.3: `K` and `L` are unifiable if both are more general than some `K'`. -/
def Unifiable {n m : ℕ} (K : FExp Γ n) (L : FExp Γ m) : Prop :=
  ∃ (l : ℕ) (K' : FExp Γ l), K.MoreGeneral K' ∧ L.MoreGeneral K'

end FExp

/-- Hagino, Def 2.4.1: the CSL expressions `Exp(Γ, Δ, Ψ)` over a set `V` of morphism variables,
`e ::= I | e₁ ∘ e₂ | α | ψ(e₁, …, eₘ) | F(e₁, …, eₙ) | f`. -/
inductive Exp (S : CSig) (V : Type) : Type
  /-- The identity `I`. -/
  | id : Exp S V
  /-- The composition `e₁ ∘ e₂`. -/
  | comp : Exp S V → Exp S V → Exp S V
  /-- A natural transformation symbol `α`. -/
  | nt {n : ℕ} : S.NT n → Exp S V
  /-- A factorizer `ψ(e₁, …, eₘ)`. -/
  | fac {n m : ℕ} : S.Fac n m → (Fin m → Exp S V) → Exp S V
  /-- A functor applied to morphisms, `F(e₁, …, eₖ)`. -/
  | fn {k : ℕ} {v : Fin k → Var} : S.Γ.Sym k v → (Fin k → Exp S V) → Exp S V
  /-- A morphism variable `f`. -/
  | var : V → Exp S V

/-- Hagino, Def 2.4.1: the annotated expressions `AExp(Γ, Δ, Ψ)` whose annotations are closed
functorial expressions of `l` variables,
`e ::= I[K] | e₁ ∘ e₂ | α[K₁, …, Kₙ] | ψ[K₁, …, Kₙ](e₁, …, eₘ) | F(e₁, …, eₖ) | f`. -/
inductive AExp (S : CSig) (V : Type) (l : ℕ) : Type
  /-- The identity `I[K]`. -/
  | id : FExp S.Γ l → AExp S V l
  /-- The composition `e₁ ∘ e₂`. -/
  | comp : AExp S V l → AExp S V l → AExp S V l
  /-- A natural transformation symbol at `K₁, …, Kₙ`, `α[K₁, …, Kₙ]`. -/
  | nt {n : ℕ} : S.NT n → (Fin n → FExp S.Γ l) → AExp S V l
  /-- A factorizer at `K₁, …, Kₙ`, `ψ[K₁, …, Kₙ](e₁, …, eₘ)`. -/
  | fac {n m : ℕ} : S.Fac n m → (Fin n → FExp S.Γ l) → (Fin m → AExp S V l) → AExp S V l
  /-- A functor applied to morphisms, `F(e₁, …, eₖ)`. -/
  | fn {k : ℕ} {v : Fin k → Var} : S.Γ.Sym k v → (Fin k → AExp S V l) → AExp S V l
  /-- A morphism variable `f`. -/
  | var : V → AExp S V l

namespace AExp

variable {S : CSig} {V : Type} {l m p : ℕ}

/-- The skeleton of an annotated expression: the expression obtained by forgetting all the
annotations (Hagino, after Def 2.4.1). -/
def skeleton : AExp S V l → Exp S V
  | id _ => .id
  | comp e₁ e₂ => .comp e₁.skeleton e₂.skeleton
  | nt α _ => .nt α
  | fac ψ _ es => .fac ψ (fun i => (es i).skeleton)
  | fn F es => .fn F (fun i => (es i).skeleton)
  | var f => .var f

/-- `e[K₁, …, Kₗ]`: compose every annotation of `e` with `K₁, …, Kₗ` (Hagino, Def 2.4.6), e.g.
`α[L₁, …, Lₙ][K₁, …, Kₗ] = α[L₁[K₁, …, Kₗ], …, Lₙ[K₁, …, Kₗ]]`. -/
def subst : AExp S V l → (Fin l → FExp S.Γ m) → AExp S V m
  | id K, Ms => id (K.subst Ms)
  | comp e₁ e₂, Ms => comp (e₁.subst Ms) (e₂.subst Ms)
  | nt α Ks, Ms => nt α (fun i => (Ks i).subst Ms)
  | fac ψ Ks es, Ms => fac ψ (fun i => (Ks i).subst Ms) (fun i => (es i).subst Ms)
  | fn F es, Ms => fn F (fun i => (es i).subst Ms)
  | var f, _ => var f

@[simp] theorem skeleton_subst (e : AExp S V l) (Ms : Fin l → FExp S.Γ m) :
    (e.subst Ms).skeleton = e.skeleton := by
  induction e with
  | id K => rfl
  | comp e₁ e₂ ih₁ ih₂ => simp only [subst, skeleton, ih₁, ih₂]
  | nt α Ks => rfl
  | fac ψ Ks es ih => simp only [subst, skeleton, ih]
  | fn F es ih => simp only [subst, skeleton, ih]
  | var f => rfl

@[simp] theorem subst_var (e : AExp S V l) : e.subst FExp.var = e := by
  induction e with
  | id K => simp only [subst, FExp.subst_var]
  | comp e₁ e₂ ih₁ ih₂ => simp only [subst, ih₁, ih₂]
  | nt α Ks => simp only [subst, FExp.subst_var]
  | fac ψ Ks es ih => simp only [subst, FExp.subst_var, ih]
  | fn F es ih => simp only [subst, ih]
  | var f => rfl

theorem subst_subst (e : AExp S V l) (Ms : Fin l → FExp S.Γ m) (Ns : Fin m → FExp S.Γ p) :
    (e.subst Ms).subst Ns = e.subst (fun i => (Ms i).subst Ns) := by
  induction e with
  | id K => simp only [subst, FExp.subst_subst]
  | comp e₁ e₂ ih₁ ih₂ => simp only [subst, ih₁, ih₂]
  | nt α Ks => simp only [subst, FExp.subst_subst]
  | fac ψ Ks es ih => simp only [subst, FExp.subst_subst, ih]
  | fn F es ih => simp only [subst, ih]
  | var f => rfl

/-- Hagino, Def 2.4.6: `e` is more general than `e'` if `e' ≡ e[K₁, …, Kₗ]` for some
`K₁, …, Kₗ`. -/
def MoreGeneral (e : AExp S V l) (e' : AExp S V m) : Prop :=
  ∃ Ms : Fin l → FExp S.Γ m, e.subst Ms = e'

/-- A typing context `ρ`: the type `K' → L'` of each morphism variable. -/
abbrev Ctx (S : CSig) (V : Type) (l : ℕ) : Type := V → FExp S.Γ l × FExp S.Γ l

/-- `ρ[K₁, …, Kₗ]`: `ρ[K₁, …, Kₗ](f) = K'[K₁, …, Kₗ] → L'[K₁, …, Kₗ]` when `ρ(f) = K' → L'`
(Hagino, Prop 2.4.7). -/
def Ctx.subst (ρ : Ctx S V l) (Ms : Fin l → FExp S.Γ m) : Ctx S V m :=
  fun f => ((ρ f).1.subst Ms, (ρ f).2.subst Ms)

/-- Hagino, Def 2.4.5: the typing judgement `ρ ⊢ e : K → L`. -/
inductive HasType (ρ : Ctx S V l) : AExp S V l → FExp S.Γ l → FExp S.Γ l → Prop
  /-- (1) `ρ ⊢ I[K] : K → K`. -/
  | id (K : FExp S.Γ l) : HasType ρ (.id K) K K
  /-- (2) From `ρ ⊢ e₁ : K' → L` and `ρ ⊢ e₂ : K → K'`, `ρ ⊢ e₁ ∘ e₂ : K → L`. -/
  | comp {e₁ e₂ : AExp S V l} {K K' L : FExp S.Γ l} :
      HasType ρ e₁ K' L → HasType ρ e₂ K K' → HasType ρ (.comp e₁ e₂) K L
  /-- (3) For `α : K →· L` of `n` variables, `ρ ⊢ α[K₁, …, Kₙ] : K[K₁, …, Kₙ] → L[K₁, …, Kₙ]`. -/
  | nt {n : ℕ} (α : S.NT n) (Ks : Fin n → FExp S.Γ l) :
      HasType ρ (.nt α Ks) ((S.ntDom α).subst Ks) ((S.ntCod α).subst Ks)
  /-- (4) For a factorizer `ψ` with premises `Kᵢ → Lᵢ` and conclusion `K → L`, from
  `ρ ⊢ eᵢ : Kᵢ[K'] → Lᵢ[K']`, `ρ ⊢ ψ[K'](e₁, …, eₘ) : K[K'] → L[K']`. -/
  | fac {n m : ℕ} (ψ : S.Fac n m) (Ks : Fin n → FExp S.Γ l) (es : Fin m → AExp S V l) :
      (∀ i, HasType ρ (es i) ((S.facPremDom ψ i).subst Ks) ((S.facPremCod ψ i).subst Ks)) →
      HasType ρ (.fac ψ Ks es) ((S.facDom ψ).subst Ks) ((S.facCod ψ).subst Ks)
  /-- (5) For `F` of varity `v₁ … vₖ`, from `ρ ⊢ eᵢ : Kᵢ →^{vᵢ} Lᵢ`,
  `ρ ⊢ F(e₁, …, eₖ) : F[K₁, …, Kₖ] → F[L₁, …, Lₖ]`. Here `eᵢ : Kᵢ →^{vᵢ} Lᵢ` is `eᵢ : Kᵢ → Lᵢ`
  for `vᵢ = +, ⊥`, `eᵢ : Lᵢ → Kᵢ` for `vᵢ = −`, and `eᵢ = I[Kᵢ]` with `Lᵢ = Kᵢ` for `vᵢ = ⊤`. -/
  | fn {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) (es : Fin k → AExp S V l)
      (Ks Ls : Fin k → FExp S.Γ l) :
      (∀ i, HasType ρ (es i) ((v i).src (Ks i) (Ls i)) ((v i).tgt (Ks i) (Ls i))) →
      (∀ i, v i = .fixed → es i = .id (Ks i)) →
      HasType ρ (.fn F es) (.app F Ks) (.app F Ls)
  /-- (6) `ρ ⊢ f : ρ(f)`. -/
  | var (f : V) : HasType ρ (.var f) (ρ f).1 (ρ f).2

/-- The type `K → L` of an annotated expression, computed syntactically. It is its type when it
has one (`HasType.eq_type`). -/
def type (ρ : Ctx S V l) : AExp S V l → FExp S.Γ l × FExp S.Γ l
  | id K => (K, K)
  | comp e₁ e₂ => ((type ρ e₂).1, (type ρ e₁).2)
  | nt α Ks => ((S.ntDom α).subst Ks, (S.ntCod α).subst Ks)
  | fac ψ Ks _ => ((S.facDom ψ).subst Ks, (S.facCod ψ).subst Ks)
  | @fn _ _ _ _ v F es =>
    (.app F (fun i => (v i).src (type ρ (es i)).1 (type ρ (es i)).2),
     .app F (fun i => (v i).tgt (type ρ (es i)).1 (type ρ (es i)).2))
  | var f => ρ f

namespace HasType

variable {ρ : Ctx S V l}

/-- The type of a typed annotated expression is the one computed by `AExp.type`. -/
theorem eq_type {e : AExp S V l} {K L : FExp S.Γ l} (h : HasType ρ e K L) :
    (K, L) = e.type ρ := by
  induction h with
  | id K => rfl
  | comp _ _ ih₁ ih₂ => simp only [type, ← ih₁, ← ih₂]
  | nt α Ks => rfl
  | fac ψ Ks es _ _ => rfl
  | fn F es Ks Ls _ _ ih =>
    simp only [type, ← ih, Var.src_src_tgt, Var.tgt_src_tgt]
  | var f => rfl

/-- An annotated expression has at most one type. -/
theorem unique {e : AExp S V l} {K L K' L' : FExp S.Γ l} (h : HasType ρ e K L)
    (h' : HasType ρ e K' L') : K = K' ∧ L = L' :=
  Prod.ext_iff.mp (h.eq_type.trans h'.eq_type.symm)

/-- Inversion for compositions: the middle type of `e₁ ∘ e₂` is the domain of `e₁`. -/
theorem comp_inv {e₁ e₂ : AExp S V l} {K L : FExp S.Γ l} (h : HasType ρ (.comp e₁ e₂) K L) :
    HasType ρ e₁ (e₁.type ρ).1 L ∧ HasType ρ e₂ K (e₁.type ρ).1 := by
  cases h with
  | comp h₁ h₂ =>
    have := congrArg Prod.fst h₁.eq_type
    simp only at this
    rw [← this]
    exact ⟨h₁, h₂⟩

/-- Hagino, Prop 2.4.7: if `ρ ⊢ e : K → L`, then
`ρ[K₁, …, Kₗ] ⊢ e[K₁, …, Kₗ] : K[K₁, …, Kₗ] → L[K₁, …, Kₗ]`. -/
theorem subst {e : AExp S V l} {K L : FExp S.Γ l} (h : HasType ρ e K L)
    (Ms : Fin l → FExp S.Γ m) : HasType (ρ.subst Ms) (e.subst Ms) (K.subst Ms) (L.subst Ms) := by
  induction h with
  | id K => exact .id _
  | comp _ _ ih₁ ih₂ => exact .comp ih₁ ih₂
  | nt α Ks =>
    rw [FExp.subst_subst, FExp.subst_subst]
    exact .nt α _
  | fac ψ Ks es _ ih =>
    rw [FExp.subst_subst, FExp.subst_subst]
    exact .fac ψ _ _ fun i => by simpa only [FExp.subst_subst] using ih i
  | fn F es Ks Ls _ hfix ih =>
    refine .fn F _ _ _ (fun i => ?_) (fun i hv => ?_)
    · rw [← Var.src_map (FExp.subst · Ms), ← Var.tgt_map (FExp.subst · Ms)]
      exact ih i
    · simp only [hfix i hv, AExp.subst]
  | var f => exact .var f

end HasType

end AExp

end CPL
