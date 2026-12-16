module

public import CPL.CSL.Unify
public import CPL.CSL.Denotation
public import Mathlib.Data.Fin.VecNotation
public import Mathlib.Tactic.FinCases

/-!
# Principal types of expressions (Hagino, Prop 2.4.8)

An expression `e ∈ Exp(Γ, Δ, Ψ)` has no annotations. A *typing* of `e` (`Exp.Typing e`) is an
annotated expression `a` with skeleton `e` together with a type `ρ ⊢ a : K → L` (Def 2.4.5), all
over closed functorial expressions of some number `l` of variables. Hagino's Prop 2.4.8 says that
if `e` has a typing, it has a most general one. We prove that it has a *principal* typing: one of
which every typing is an instance `t = t₀[M⃗]` (Def 2.4.6), with the context `ρ` included.

Hagino's proof is an algorithm by structural induction on `e`. Two points are implicit there and
explicit here (`docs/deviations.md` D20):

* The typing context `ρ` is inferred too: a morphism variable gets the type `X → Y` of two fresh
  variables, and when the typings of subexpressions are combined, the types of the morphism
  variables they share must be unified, together with the equations of the composition or the
  factorizer. The paper only says that `ρ` is "the result of combining" the contexts.
* Before they are combined, the typings of the subexpressions are put on disjoint variables
  (`Fin (l₁ + l₂)`).

The proof treats the arguments of a factorizer or a functor (and the two sides of a composition)
as a family, and builds a principal joint typing of a family (`Exp.FamTyping`) by induction on its
length (`Exp.exists_famPrincipal`), then solves the remaining equations with a most general unifier
(`FExp.exists_mgu`, Prop 2.4.4).

Main definitions:

* `Exp.vars`: the morphism variables of an expression.
* `Exp.Typing e`, `Exp.Typing.Instance`, `Exp.Typing.IsPrincipal`.

Main results:

* `AExp.HasType.congr_ctx`: a typing only depends on the context at the variables that occur.
* `Exp.exists_principal`: Hagino, Prop 2.4.8.
* `AExp.HasType.exists_mostGeneral`: the form of Prop 2.4.8 in the paper: a typed annotated
  expression has a most general typed annotated expression with the same skeleton.
-/

@[expose] public section

namespace CPL

open FExp

variable {S : CSig} {V : Type} {l m p : ℕ}

namespace FExp

/-! ### Helpers for substitutions through a most general unifier -/

theorem subst_comp_of {K : FExp S.Γ l} {σ : Fin p → FExp S.Γ p}
    {τ : Fin p → FExp S.Γ m} (hc : ∀ j, (σ j).subst τ = τ j) (g : Fin l → Fin p) :
    (K.subst fun i => σ (g i)).subst τ = K.subst fun i => τ (g i) := by
  rw [FExp.subst_subst]
  simp only [hc]

end FExp

namespace AExp

theorem Ctx.subst_subst (ρ : Ctx S V l) (Ms : Fin l → FExp S.Γ m) (Ns : Fin m → FExp S.Γ p) :
    Ctx.subst (Ctx.subst ρ Ms) Ns = Ctx.subst ρ (fun i => (Ms i).subst Ns) := by
  funext f
  simp only [Ctx.subst, FExp.subst_subst]

/-! ### Inversion lemmas -/

theorem skeleton_eq_id {a : AExp S V l} (h : a.skeleton = .id) : ∃ K, a = .id K := by
  cases a <;> simp_all [skeleton]

theorem skeleton_eq_comp {a : AExp S V l} {e₁ e₂ : Exp S V} (h : a.skeleton = .comp e₁ e₂) :
    ∃ a₁ a₂, a = .comp a₁ a₂ ∧ a₁.skeleton = e₁ ∧ a₂.skeleton = e₂ := by
  cases a <;> simp_all [skeleton]

theorem skeleton_eq_nt {n : ℕ} {α : S.NT n} {a : AExp S V l} (h : a.skeleton = .nt α) :
    ∃ Ks, a = .nt α Ks := by
  cases a with
  | nt α' Ks =>
    simp only [skeleton, Exp.nt.injEq] at h
    obtain ⟨rfl, h⟩ := h
    obtain rfl := eq_of_heq h
    exact ⟨Ks, rfl⟩
  | _ => simp [skeleton] at h

theorem skeleton_eq_fac {n m : ℕ} {ψ : S.Fac n m} {es : Fin m → Exp S V} {a : AExp S V l}
    (h : a.skeleton = .fac ψ es) :
    ∃ Ks as, a = .fac ψ Ks as ∧ ∀ i, (as i).skeleton = es i := by
  cases a with
  | fac ψ' Ks as =>
    simp only [skeleton, Exp.fac.injEq] at h
    obtain ⟨rfl, rfl, h₁, h₂⟩ := h
    obtain rfl := eq_of_heq h₁
    exact ⟨Ks, as, rfl, fun i => congrFun (eq_of_heq h₂) i⟩
  | _ => simp [skeleton] at h

theorem skeleton_eq_fn {k : ℕ} {v : Fin k → Var} {F : S.Γ.Sym k v} {es : Fin k → Exp S V}
    {a : AExp S V l} (h : a.skeleton = .fn F es) :
    ∃ as, a = .fn F as ∧ ∀ i, (as i).skeleton = es i := by
  cases a with
  | fn F' as =>
    simp only [skeleton, Exp.fn.injEq] at h
    obtain ⟨rfl, h₀, h₁, h₂⟩ := h
    obtain rfl := eq_of_heq h₀
    obtain rfl := eq_of_heq h₁
    exact ⟨as, rfl, fun i => congrFun (eq_of_heq h₂) i⟩
  | _ => simp [skeleton] at h

theorem skeleton_eq_var {f : V} {a : AExp S V l} (h : a.skeleton = .var f) : a = .var f := by
  cases a <;> simp_all [skeleton]

/-- Inversion for functors, with the arguments `Kᵢ`, `Lᵢ` of the type as in the typing rule. -/
theorem HasType.fn_inv_args {ρ : Ctx S V l} {k : ℕ} {v : Fin k → Var} {F : S.Γ.Sym k v}
    {es : Fin k → AExp S V l} {K L : FExp S.Γ l} (h : HasType ρ (.fn F es) K L) :
    ∃ Ks Ls, K = .app F Ks ∧ L = .app F Ls ∧
      (∀ i, HasType ρ (es i) ((v i).src (Ks i) (Ls i)) ((v i).tgt (Ks i) (Ls i))) ∧
      (∀ i, v i = .fixed → es i = .id (Ks i)) := by
  cases h with
  | fn _ _ Ks Ls h hfix => exact ⟨Ks, Ls, rfl, rfl, h, hfix⟩

theorem subst_comp_of {a : AExp S V l} {σ : Fin p → FExp S.Γ p}
    {τ : Fin p → FExp S.Γ m} (hc : ∀ j, (σ j).subst τ = τ j) (g : Fin l → Fin p) :
    (a.subst fun i => σ (g i)).subst τ = a.subst fun i => τ (g i) := by
  rw [AExp.subst_subst]
  simp only [hc]

theorem Ctx.subst_comp_of {ρ : Ctx S V l} {σ : Fin p → FExp S.Γ p}
    {τ : Fin p → FExp S.Γ m} (hc : ∀ j, (σ j).subst τ = τ j) (g : Fin l → Fin p) :
    Ctx.subst (Ctx.subst ρ fun i => σ (g i)) τ = Ctx.subst ρ fun i => τ (g i) := by
  rw [Ctx.subst_subst]
  simp only [hc]

end AExp

variable [DecidableEq V]

namespace Exp

/-- The morphism variables occurring in an expression. -/
def vars : Exp S V → Finset V
  | id => ∅
  | comp e₁ e₂ => e₁.vars ∪ e₂.vars
  | nt _ => ∅
  | fac _ es => Finset.univ.biUnion fun i => (es i).vars
  | fn _ es => Finset.univ.biUnion fun i => (es i).vars
  | var f => {f}

/-- The morphism variables occurring in a family of expressions. -/
def famVars {m : ℕ} (es : Fin m → Exp S V) : Finset V :=
  Finset.univ.biUnion fun i => (es i).vars

theorem mem_famVars {es : Fin m → Exp S V} {f : V} : f ∈ famVars es ↔ ∃ i, f ∈ (es i).vars := by
  simp [famVars]

theorem famVars_succ (es : Fin (m + 1) → Exp S V) :
    famVars es = (es 0).vars ∪ famVars (fun i => es i.succ) := by
  ext f
  simp only [mem_famVars, Finset.mem_union, Fin.exists_fin_succ]

theorem vars_comp (e₁ e₂ : Exp S V) : (comp e₁ e₂).vars = famVars ![e₁, e₂] := by
  ext f
  simp only [vars, Finset.mem_union, mem_famVars, Fin.exists_fin_two, Matrix.cons_val_zero,
    Matrix.cons_val_one]

end Exp


namespace AExp

/-- A typing only depends on the types of the morphism variables that occur. -/
theorem HasType.congr_ctx {ρ ρ' : Ctx S V l} {a : AExp S V l} {K L : FExp S.Γ l}
    (h : HasType ρ a K L) (hρ : ∀ f ∈ a.skeleton.vars, ρ f = ρ' f) : HasType ρ' a K L := by
  induction h with
  | id K => exact .id K
  | comp _ _ ih₁ ih₂ =>
    exact .comp (ih₁ fun f hf => hρ f (Finset.mem_union_left _ hf))
      (ih₂ fun f hf => hρ f (Finset.mem_union_right _ hf))
  | nt α Ks => exact .nt α Ks
  | fac ψ Ks es _ ih =>
    exact .fac ψ Ks es fun i => ih i fun f hf =>
      hρ f (Finset.mem_biUnion.2 ⟨i, Finset.mem_univ _, hf⟩)
  | fn F es Ks Ls _ hfix ih =>
    exact .fn F es Ks Ls (fun i => ih i fun f hf =>
      hρ f (Finset.mem_biUnion.2 ⟨i, Finset.mem_univ _, hf⟩)) hfix
  | var f =>
    rw [hρ f (Finset.mem_singleton_self f)]
    exact .var f

end AExp

namespace Exp

open AExp

/-- A typing of an expression `e`: an annotated expression `a` whose skeleton is `e`, with a type
`ρ ⊢ a : K → L` (Hagino, Def 2.4.5), over closed functorial expressions of `l` variables. -/
structure Typing (e : Exp S V) where
  /-- The number of type variables. -/
  l : ℕ
  /-- The types of the morphism variables. -/
  ρ : Ctx S V l
  /-- The annotated expression. -/
  a : AExp S V l
  /-- The domain. -/
  K : FExp S.Γ l
  /-- The codomain. -/
  L : FExp S.Γ l
  typed : a.HasType ρ K L
  skeleton : a.skeleton = e

/-- `t` is an instance of `t₀`: `t = t₀[M⃗]` for some `M⃗` (Hagino, Def 2.4.6), for the annotated
expression, its type, and the types of the morphism variables of `e`. -/
def Typing.Instance {e : Exp S V} (t₀ t : Typing e) : Prop :=
  ∃ Ms : Fin t₀.l → FExp S.Γ t.l, t₀.a.subst Ms = t.a ∧ t₀.K.subst Ms = t.K ∧
    t₀.L.subst Ms = t.L ∧ ∀ f ∈ e.vars, Ctx.subst t₀.ρ Ms f = t.ρ f

/-- A principal typing: every typing is an instance of it. -/
def Typing.IsPrincipal {e : Exp S V} (t₀ : Typing e) : Prop :=
  ∀ t : Typing e, t₀.Instance t

/-- A joint typing of a family of expressions: typings sharing their type variables and the types
of the morphism variables. -/
structure FamTyping {m : ℕ} (es : Fin m → Exp S V) where
  /-- The number of type variables. -/
  l : ℕ
  /-- The types of the morphism variables. -/
  ρ : Ctx S V l
  /-- The annotated expressions. -/
  a : Fin m → AExp S V l
  /-- The domains. -/
  K : Fin m → FExp S.Γ l
  /-- The codomains. -/
  L : Fin m → FExp S.Γ l
  typed : ∀ i, (a i).HasType ρ (K i) (L i)
  skeleton : ∀ i, (a i).skeleton = es i

/-- `t` is an instance of `t₀`. -/
def FamTyping.Instance {es : Fin m → Exp S V} (t₀ t : FamTyping es) : Prop :=
  ∃ Ms : Fin t₀.l → FExp S.Γ t.l,
    (∀ i, (t₀.a i).subst Ms = t.a i ∧ (t₀.K i).subst Ms = t.K i ∧ (t₀.L i).subst Ms = t.L i) ∧
    ∀ f ∈ famVars es, Ctx.subst t₀.ρ Ms f = t.ρ f

/-- The first member of a joint typing. -/
def FamTyping.head {es : Fin (m + 1) → Exp S V} (t : FamTyping es) : Typing (es 0) :=
  ⟨t.l, t.ρ, t.a 0, t.K 0, t.L 0, t.typed 0, t.skeleton 0⟩

/-- The other members of a joint typing. -/
def FamTyping.tail {es : Fin (m + 1) → Exp S V} (t : FamTyping es) :
    FamTyping (fun i => es i.succ) :=
  ⟨t.l, t.ρ, fun i => t.a i.succ, fun i => t.K i.succ, fun i => t.L i.succ,
    fun i => t.typed i.succ, fun i => t.skeleton i.succ⟩

/-- The statement of Prop 2.4.8 for one expression. -/
def HasPrincipal (e : Exp S V) : Prop :=
  Nonempty (Typing e) → ∃ t₀ : Typing e, t₀.IsPrincipal

/-! ### Families -/

/-- The joint typing of the empty family, on one type variable. -/
def FamTyping.empty (es : Fin 0 → Exp S V) : FamTyping es :=
  ⟨1, fun _ => (.var 0, .var 0), Fin.elim0, Fin.elim0, Fin.elim0, fun i => i.elim0,
    fun i => i.elim0⟩

/-- A family of expressions with principal typings has a principal joint typing (for joint
typings over a nonempty set of functorial expressions). -/
theorem exists_famPrincipal : ∀ {m : ℕ} (es : Fin m → Exp S V), (∀ i, (es i).HasPrincipal) →
    Nonempty (FamTyping es) →
    ∃ t₀ : FamTyping es, ∀ t : FamTyping es, Nonempty (FExp S.Γ t.l) → t₀.Instance t
  | 0, es, _, _ =>
    ⟨FamTyping.empty es, fun _ ⟨x⟩ => ⟨fun _ => x, fun i => i.elim0, by simp [famVars]⟩⟩
  | m + 1, es, hp, ⟨t⟩ => by
    obtain ⟨t₁, ht₁⟩ := hp 0 ⟨t.head⟩
    obtain ⟨t₂, ht₂⟩ := exists_famPrincipal (fun i => es i.succ) (fun i => hp i.succ)
      ⟨t.tail⟩
    -- put the two typings on disjoint variables and unify the types of shared variables
    let up₁ : Fin t₁.l → FExp S.Γ (t₁.l + t₂.l) := fun i => .var (Fin.castAdd t₂.l i)
    let up₂ : Fin t₂.l → FExp S.Γ (t₁.l + t₂.l) := fun j => .var (Fin.natAdd t₁.l j)
    let E : List (FExp S.Γ (t₁.l + t₂.l) × FExp S.Γ (t₁.l + t₂.l)) :=
      ((es 0).vars ∩ famVars fun i => es i.succ).toList.flatMap fun f =>
        [((t₁.ρ f).1.subst up₁, (t₂.ρ f).1.subst up₂),
          ((t₁.ρ f).2.subst up₁, (t₂.ρ f).2.subst up₂)]
    have hup₁ : ∀ {q} (τ : Fin (t₁.l + t₂.l) → FExp S.Γ q) (K : FExp S.Γ t₁.l),
        (K.subst up₁).subst τ = K.subst fun i => τ (Fin.castAdd t₂.l i) := fun τ K => by
      simp only [up₁, FExp.subst_subst, FExp.subst_var']
    have hup₂ : ∀ {q} (τ : Fin (t₁.l + t₂.l) → FExp S.Γ q) (K : FExp S.Γ t₂.l),
        (K.subst up₂).subst τ = K.subst fun j => τ (Fin.natAdd t₁.l j) := fun τ K => by
      simp only [up₂, FExp.subst_subst, FExp.subst_var']
    have hE : ∀ {q} (τ : Fin (t₁.l + t₂.l) → FExp S.Γ q), Unifies τ E ↔
        ∀ f ∈ (es 0).vars, f ∈ (famVars fun i => es i.succ) →
          Ctx.subst t₁.ρ (fun i => τ (Fin.castAdd t₂.l i)) f =
            Ctx.subst t₂.ρ (fun j => τ (Fin.natAdd t₁.l j)) f := by
      intro q τ
      simp only [Unifies, E, List.mem_flatMap, Finset.mem_toList, Finset.mem_inter,
        List.mem_cons, List.not_mem_nil, or_false, forall_exists_index, and_imp]
      constructor
      · intro h f hf₁ hf₂
        exact Prod.ext
          ((hup₁ τ _).symm.trans ((h _ f hf₁ hf₂ (Or.inl rfl)).trans (hup₂ τ _)))
          ((hup₁ τ _).symm.trans ((h _ f hf₁ hf₂ (Or.inr rfl)).trans (hup₂ τ _)))
      · rintro h _ f hf₁ hf₂ (rfl | rfl)
        · rw [hup₁, hup₂]; exact congrArg Prod.fst (h f hf₁ hf₂)
        · rw [hup₁, hup₂]; exact congrArg Prod.snd (h f hf₁ hf₂)
    -- every joint typing gives a unifier
    have hinst : ∀ t' : FamTyping es, Nonempty (FExp S.Γ t'.l) →
        ∃ (Ms₁ : Fin t₁.l → FExp S.Γ t'.l) (Ms₂ : Fin t₂.l → FExp S.Γ t'.l),
          t₁.a.subst Ms₁ = t'.a 0 ∧ t₁.K.subst Ms₁ = t'.K 0 ∧ t₁.L.subst Ms₁ = t'.L 0 ∧
          (∀ f ∈ (es 0).vars, Ctx.subst t₁.ρ Ms₁ f = t'.ρ f) ∧
          (∀ i, (t₂.a i).subst Ms₂ = t'.a i.succ ∧ (t₂.K i).subst Ms₂ = t'.K i.succ ∧
            (t₂.L i).subst Ms₂ = t'.L i.succ) ∧
          (∀ f ∈ famVars (fun i => es i.succ), Ctx.subst t₂.ρ Ms₂ f = t'.ρ f) ∧
          Unifies (Fin.append Ms₁ Ms₂) E := by
      intro t' ht'
      obtain ⟨Ms₁, h₁a, h₁K, h₁L, h₁ρ⟩ := ht₁ t'.head
      obtain ⟨Ms₂, h₂, h₂ρ⟩ := ht₂ t'.tail ht'
      refine ⟨Ms₁, Ms₂, h₁a, h₁K, h₁L, h₁ρ, h₂, h₂ρ, (hE _).2 fun f hf₁ hf₂ => ?_⟩
      exact (congrFun (congrArg (Ctx.subst t₁.ρ)
        (funext fun i => Fin.append_left Ms₁ Ms₂ i)) f).trans ((h₁ρ f hf₁).trans
          ((h₂ρ f hf₂).symm.trans (congrFun (congrArg (Ctx.subst t₂.ρ)
            (funext fun j => Fin.append_right Ms₁ Ms₂ j)) f).symm))
    obtain ⟨Ms₁, Ms₂, -, -, -, -, -, -, hu⟩ := hinst t ⟨t.K 0⟩
    obtain ⟨σ, hσ, hσ'⟩ := exists_mgu ⟨_, _, hu⟩
    let σ₁ : Fin t₁.l → FExp S.Γ (t₁.l + t₂.l) := fun i => σ (Fin.castAdd t₂.l i)
    let σ₂ : Fin t₂.l → FExp S.Γ (t₁.l + t₂.l) := fun j => σ (Fin.natAdd t₁.l j)
    have hσE := (hE σ).1 hσ
    let ρ₀ : Ctx S V (t₁.l + t₂.l) := fun f =>
      if f ∈ (es 0).vars then Ctx.subst t₁.ρ σ₁ f else Ctx.subst t₂.ρ σ₂ f
    have hρ₁ : ∀ f ∈ (es 0).vars, Ctx.subst t₁.ρ σ₁ f = ρ₀ f := fun f hf => by
      simp only [ρ₀, hf, ↓reduceIte]
    have hρ₂ : ∀ f ∈ famVars (fun i => es i.succ), Ctx.subst t₂.ρ σ₂ f = ρ₀ f := fun f hf => by
      by_cases hf' : f ∈ (es 0).vars
      · simp only [ρ₀, hf', ↓reduceIte]
        exact (hσE f hf' hf).symm
      · simp only [ρ₀, hf', ↓reduceIte]
    refine ⟨⟨t₁.l + t₂.l, ρ₀, Fin.cases (t₁.a.subst σ₁) fun i => (t₂.a i).subst σ₂,
      Fin.cases (t₁.K.subst σ₁) fun i => (t₂.K i).subst σ₂,
      Fin.cases (t₁.L.subst σ₁) fun i => (t₂.L i).subst σ₂, fun i => ?_, fun i => ?_⟩, ?_⟩
    · refine Fin.cases ?_ (fun i => ?_) i
      · refine (t₁.typed.subst σ₁).congr_ctx fun f hf => hρ₁ f ?_
        rwa [skeleton_subst, t₁.skeleton] at hf
      · refine ((t₂.typed i).subst σ₂).congr_ctx fun f hf => hρ₂ f ?_
        rw [skeleton_subst, t₂.skeleton] at hf
        exact mem_famVars.2 ⟨i, hf⟩
    · refine Fin.cases ?_ (fun i => ?_) i
      · simp only [Fin.cases_zero, skeleton_subst, t₁.skeleton]
      · simp only [Fin.cases_succ, skeleton_subst, t₂.skeleton]
    · intro t' ht'
      obtain ⟨Ms₁, Ms₂, h₁a, h₁K, h₁L, h₁ρ, h₂, h₂ρ, hu'⟩ := hinst t' ht'
      have hc := hσ' _ _ hu'
      have hc₁ : (fun i => Fin.append Ms₁ Ms₂ (Fin.castAdd t₂.l i)) = Ms₁ :=
        funext fun i => Fin.append_left _ _ i
      have hc₂ : (fun j => Fin.append Ms₁ Ms₂ (Fin.natAdd t₁.l j)) = Ms₂ :=
        funext fun j => Fin.append_right _ _ j
      refine ⟨Fin.append Ms₁ Ms₂, fun i => ?_, fun f hf => ?_⟩
      · refine Fin.cases ?_ (fun i => ?_) i
        · simp only [Fin.cases_zero]
          rw [AExp.subst_comp_of hc, FExp.subst_comp_of hc, FExp.subst_comp_of hc, hc₁]
          exact ⟨h₁a, h₁K, h₁L⟩
        · simp only [Fin.cases_succ]
          rw [AExp.subst_comp_of hc, FExp.subst_comp_of hc, FExp.subst_comp_of hc, hc₂]
          exact h₂ i
      · rw [famVars_succ, Finset.mem_union] at hf
        by_cases hf' : f ∈ (es 0).vars
        · simp only [Ctx.subst, ρ₀, hf', ↓reduceIte]
          have := congrFun (Ctx.subst_comp_of (ρ := t₁.ρ) hc (Fin.castAdd t₂.l)) f
          rw [hc₁] at this
          exact this.trans (h₁ρ f hf')
        · have hf₂ := hf.resolve_left hf'
          simp only [Ctx.subst, ρ₀, hf', ↓reduceIte]
          have := congrFun (Ctx.subst_comp_of (ρ := t₂.ρ) hc (Fin.natAdd t₁.l)) f
          rw [hc₂] at this
          exact this.trans (h₂ρ f hf₂)

/-! ### The cases of the structural induction -/

theorem hasPrincipal_id : (Exp.id : Exp S V).HasPrincipal := by
  intro _
  refine ⟨⟨1, fun _ => (.var 0, .var 0), .id (.var 0), .var 0, .var 0, .id _, rfl⟩, ?_⟩
  intro ⟨l, ρ, a, K, L, h, hs⟩
  obtain ⟨K', rfl⟩ := skeleton_eq_id hs
  have := h.eq_type
  simp only [type, Prod.mk.injEq] at this
  exact ⟨fun _ => K', rfl, this.1.symm, this.2.symm, by simp [vars]⟩

theorem hasPrincipal_nt {n : ℕ} (α : S.NT n) : (Exp.nt α : Exp S V).HasPrincipal := by
  intro _
  refine ⟨⟨n, fun _ => (S.ntDom α, S.ntDom α), .nt α .var, (S.ntDom α).subst .var,
    (S.ntCod α).subst .var, .nt α _, rfl⟩, ?_⟩
  intro ⟨l, ρ, a, K, L, h, hs⟩
  obtain ⟨Ks, rfl⟩ := skeleton_eq_nt hs
  obtain ⟨rfl, rfl⟩ := Prod.ext_iff.1 h.eq_type
  refine ⟨Ks, rfl, ?_, ?_, by simp [vars]⟩ <;> simp [type]

theorem hasPrincipal_var (f : V) : (Exp.var f : Exp S V).HasPrincipal := by
  intro _
  refine ⟨⟨2, fun _ => (.var 0, .var 1), .var f, .var 0, .var 1, .var f, rfl⟩, ?_⟩
  intro ⟨l, ρ, a, K, L, h, hs⟩
  obtain rfl := skeleton_eq_var hs
  obtain ⟨rfl, rfl⟩ := Prod.ext_iff.1 h.eq_type
  refine ⟨![(ρ f).1, (ρ f).2], rfl, rfl, rfl, fun g hg => ?_⟩
  rw [vars, Finset.mem_singleton] at hg
  subst hg
  rfl

/-- A pair of typings as a joint typing of `![e₁, e₂]`. -/
def FamTyping.pair {e₁ e₂ : Exp S V} {ρ : Ctx S V l} {a₁ a₂ : AExp S V l}
    {K₁ L₁ K₂ L₂ : FExp S.Γ l} (h₁ : a₁.HasType ρ K₁ L₁) (h₂ : a₂.HasType ρ K₂ L₂)
    (s₁ : a₁.skeleton = e₁) (s₂ : a₂.skeleton = e₂) : FamTyping ![e₁, e₂] :=
  ⟨l, ρ, ![a₁, a₂], ![K₁, K₂], ![L₁, L₂], fun i => Fin.cases h₁ (Fin.cases h₂ fun i => i.elim0) i,
    fun i => Fin.cases s₁ (Fin.cases s₂ fun i => i.elim0) i⟩

theorem hasPrincipal_comp {e₁ e₂ : Exp S V} (h₁ : e₁.HasPrincipal) (h₂ : e₂.HasPrincipal) :
    (comp e₁ e₂).HasPrincipal := by
  intro ⟨l, ρ, a, K, L, h, hs⟩
  obtain ⟨a₁, a₂, rfl, s₁, s₂⟩ := skeleton_eq_comp hs
  obtain ⟨ht₁, ht₂⟩ := h.comp_inv
  obtain ⟨t₂, ht⟩ := exists_famPrincipal ![e₁, e₂]
    (fun i => Fin.cases h₁ (Fin.cases h₂ fun i => i.elim0) i) ⟨FamTyping.pair ht₁ ht₂ s₁ s₂⟩
  let E : List (FExp S.Γ t₂.l × FExp S.Γ t₂.l) := [(t₂.K 0, t₂.L 1)]
  have hinst : ∀ {l' : ℕ} {ρ' : Ctx S V l'} {a₁' a₂' : AExp S V l'} {K' L' M' : FExp S.Γ l'}
      (h₁' : a₁'.HasType ρ' M' L') (h₂' : a₂'.HasType ρ' K' M') (s₁' : a₁'.skeleton = e₁)
      (s₂' : a₂'.skeleton = e₂), ∃ Ms : Fin t₂.l → FExp S.Γ l',
        (t₂.a 0).subst Ms = a₁' ∧ (t₂.a 1).subst Ms = a₂' ∧ (t₂.K 1).subst Ms = K' ∧
        (t₂.L 0).subst Ms = L' ∧ (∀ f ∈ famVars ![e₁, e₂], Ctx.subst t₂.ρ Ms f = ρ' f) ∧
        Unifies Ms E := by
    intro l' ρ' a₁' a₂' K' L' M' h₁' h₂' s₁' s₂'
    obtain ⟨Ms, hMs, hρ⟩ := ht (FamTyping.pair h₁' h₂' s₁' s₂') ⟨K'⟩
    exact ⟨Ms, (hMs 0).1, (hMs 1).1, (hMs 1).2.1, (hMs 0).2.2, hρ,
      unifies_cons.2 ⟨(hMs 0).2.1.trans (hMs 1).2.2.symm, fun _ h => absurd h List.not_mem_nil⟩⟩
  obtain ⟨Ms, -, -, -, -, -, hu⟩ := hinst ht₁ ht₂ s₁ s₂
  obtain ⟨σ, hσ, hσ'⟩ := exists_mgu ⟨_, _, hu⟩
  have hσ₀ : (t₂.K 0).subst σ = (t₂.L 1).subst σ := (unifies_cons.1 hσ).1
  refine ⟨⟨t₂.l, Ctx.subst t₂.ρ σ, .comp ((t₂.a 0).subst σ) ((t₂.a 1).subst σ),
    (t₂.K 1).subst σ, (t₂.L 0).subst σ, .comp ((t₂.typed 0).subst σ) ?_, ?_⟩, ?_⟩
  · have := (t₂.typed 1).subst σ
    rwa [← hσ₀] at this
  · simp only [AExp.skeleton, skeleton_subst, t₂.skeleton]
    rfl
  · intro ⟨l', ρ', a', K', L', h', hs'⟩
    obtain ⟨a₁', a₂', rfl, s₁', s₂'⟩ := skeleton_eq_comp hs'
    obtain ⟨ht₁', ht₂'⟩ := h'.comp_inv
    obtain ⟨Ms', ha₁, ha₂, hK, hL, hρ, hu'⟩ := hinst ht₁' ht₂' s₁' s₂'
    have hc := hσ' _ _ hu'
    have hcF : ∀ X : FExp S.Γ t₂.l, (X.subst σ).subst Ms' = X.subst Ms' := fun X => by
      rw [FExp.subst_subst]; simp only [hc]
    have hcA : ∀ X : AExp S V t₂.l, (X.subst σ).subst Ms' = X.subst Ms' := fun X => by
      rw [AExp.subst_subst]; simp only [hc]
    refine ⟨Ms', ?_, (hcF _).trans hK, (hcF _).trans hL, fun f hf => ?_⟩
    · simp only [AExp.subst, hcA, ha₁, ha₂]
    · rw [Ctx.subst_subst]
      simp only [hc]
      exact hρ f (vars_comp e₁ e₂ ▸ hf)

theorem hasPrincipal_fac {n m : ℕ} (ψ : S.Fac n m) {es : Fin m → Exp S V}
    (hes : ∀ i, (es i).HasPrincipal) : (fac ψ es).HasPrincipal := by
  intro ⟨l, ρ, a, K, L, h, hs⟩
  obtain ⟨Ks, as, rfl, hsk⟩ := skeleton_eq_fac hs
  obtain ⟨rfl, rfl, hprem⟩ := h.fac_inv
  obtain ⟨t₂, ht₂⟩ := exists_famPrincipal es hes ⟨⟨l, ρ, as, _, _, hprem, hsk⟩⟩
  -- the type variables of the arguments, then those of `ψ`
  let up : Fin t₂.l → FExp S.Γ (t₂.l + n) := fun i => .var (Fin.castAdd n i)
  let ks : Fin n → FExp S.Γ (t₂.l + n) := fun j => .var (Fin.natAdd t₂.l j)
  let E : List (FExp S.Γ (t₂.l + n) × FExp S.Γ (t₂.l + n)) :=
    List.ofFn (fun i => ((t₂.K i).subst up, (S.facPremDom ψ i).subst ks)) ++
      List.ofFn (fun i => ((t₂.L i).subst up, (S.facPremCod ψ i).subst ks))
  have hE : ∀ {q} (τ : Fin (t₂.l + n) → FExp S.Γ q), Unifies τ E ↔
      ∀ i, (t₂.K i).subst (fun i => τ (Fin.castAdd n i)) =
          (S.facPremDom ψ i).subst (fun j => τ (Fin.natAdd t₂.l j)) ∧
        (t₂.L i).subst (fun i => τ (Fin.castAdd n i)) =
          (S.facPremCod ψ i).subst (fun j => τ (Fin.natAdd t₂.l j)) := by
    intro q τ
    simp only [E, unifies_append, unifies_ofFn, up, ks, FExp.subst_subst, FExp.subst_var',
      forall_and]
  have hinst : ∀ {l' : ℕ} {ρ' : Ctx S V l'} {Ks' : Fin n → FExp S.Γ l'}
      {as' : Fin m → AExp S V l'}
      (hprem' : ∀ i, (as' i).HasType ρ' ((S.facPremDom ψ i).subst Ks')
        ((S.facPremCod ψ i).subst Ks')) (hsk' : ∀ i, (as' i).skeleton = es i),
      ∃ Ms : Fin t₂.l → FExp S.Γ l', (∀ i, (t₂.a i).subst Ms = as' i) ∧
        (∀ f ∈ famVars es, Ctx.subst t₂.ρ Ms f = ρ' f) ∧ Unifies (Fin.append Ms Ks') E := by
    intro l' ρ' Ks' as' hprem' hsk'
    obtain ⟨Ms, hMs, hρ⟩ := ht₂ ⟨l', ρ', as', _, _, hprem', hsk'⟩ ⟨(S.facDom ψ).subst Ks'⟩
    have e₁ : (fun i => Fin.append Ms Ks' (Fin.castAdd n i)) = Ms :=
      funext fun i => Fin.append_left _ _ i
    have e₂ : (fun j => Fin.append Ms Ks' (Fin.natAdd t₂.l j)) = Ks' :=
      funext fun j => Fin.append_right _ _ j
    refine ⟨Ms, fun i => (hMs i).1, hρ, (hE _).2 fun i => ?_⟩
    rw [e₁, e₂]
    exact ⟨(hMs i).2.1, (hMs i).2.2⟩
  obtain ⟨Ms, -, -, hu⟩ := hinst hprem hsk
  obtain ⟨σ, hσ, hσ'⟩ := exists_mgu ⟨_, _, hu⟩
  have hσE := (hE σ).1 hσ
  refine ⟨⟨t₂.l + n, Ctx.subst t₂.ρ (fun i => σ (Fin.castAdd n i)),
    .fac ψ (fun j => σ (Fin.natAdd t₂.l j)) (fun i => (t₂.a i).subst fun i => σ (Fin.castAdd n i)),
    (S.facDom ψ).subst (fun j => σ (Fin.natAdd t₂.l j)),
    (S.facCod ψ).subst (fun j => σ (Fin.natAdd t₂.l j)), .fac ψ _ _ fun i => ?_, ?_⟩, ?_⟩
  · have := (t₂.typed i).subst fun i => σ (Fin.castAdd n i)
    rwa [(hσE i).1, (hσE i).2] at this
  · simp only [AExp.skeleton, skeleton_subst, t₂.skeleton]
  · intro ⟨l', ρ', a', K', L', h', hs'⟩
    obtain ⟨Ks', as', rfl, hsk'⟩ := skeleton_eq_fac hs'
    obtain ⟨rfl, rfl, hprem'⟩ := h'.fac_inv
    obtain ⟨Ms', ha, hρ, hu'⟩ := hinst hprem' hsk'
    have hc := hσ' _ _ hu'
    have e₁ : (fun i => Fin.append Ms' Ks' (Fin.castAdd n i)) = Ms' :=
      funext fun i => Fin.append_left _ _ i
    have e₂ : (fun j => Fin.append Ms' Ks' (Fin.natAdd t₂.l j)) = Ks' :=
      funext fun j => Fin.append_right _ _ j
    refine ⟨Fin.append Ms' Ks', ?_, ?_, ?_, fun f hf => ?_⟩
    · simp only [AExp.subst, AExp.subst_comp_of hc, e₁, ha]
      congr 1
      funext j
      rw [hc, ← congrFun e₂ j]
    · rw [FExp.subst_comp_of hc, e₂]
    · rw [FExp.subst_comp_of hc, e₂]
    · rw [Ctx.subst_comp_of hc, e₁]
      exact hρ f hf

theorem hasPrincipal_fn {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) {es : Fin k → Exp S V}
    (hes : ∀ i, (es i).HasPrincipal) : (fn F es).HasPrincipal := by
  intro ⟨l, ρ, a, K, L, h, hs⟩
  obtain ⟨as, rfl, hsk⟩ := skeleton_eq_fn hs
  obtain ⟨Ks, Ls, rfl, rfl, hprem, hfix⟩ := h.fn_inv_args
  obtain ⟨t₂, ht₂⟩ := exists_famPrincipal es hes ⟨⟨l, ρ, as, _, _, hprem, hsk⟩⟩
  -- the arguments of fixed variance are identities
  have hid : ∀ i, v i = .fixed → t₂.a i = .id (t₂.K i) := by
    intro i hi
    have : (t₂.a i).skeleton = .id := by rw [t₂.skeleton, ← hsk i, hfix i hi]; rfl
    obtain ⟨K₀, hK₀⟩ := skeleton_eq_id this
    have ht := t₂.typed i
    rw [hK₀] at ht ⊢
    have := ht.eq_type
    simp only [type, Prod.mk.injEq] at this
    rw [this.1]
  refine ⟨⟨t₂.l, t₂.ρ, .fn F t₂.a, .app F fun i => (v i).src (t₂.K i) (t₂.L i),
    .app F fun i => (v i).tgt (t₂.K i) (t₂.L i),
    .fn F t₂.a _ _ (fun i => by simpa only [Var.src_src_tgt, Var.tgt_src_tgt] using t₂.typed i)
      (fun i hi => ?_), ?_⟩, ?_⟩
  · rw [hid i hi, hi]
    rfl
  · simp only [AExp.skeleton, t₂.skeleton]
  · intro ⟨l', ρ', a', K', L', h', hs'⟩
    obtain ⟨as', rfl, hsk'⟩ := skeleton_eq_fn hs'
    obtain ⟨Ks', Ls', rfl, rfl, hprem', -⟩ := h'.fn_inv_args
    obtain ⟨Ms, hMs, hρ⟩ := ht₂ ⟨l', ρ', as', _, _, hprem', hsk'⟩ ⟨.app F Ks'⟩
    refine ⟨Ms, ?_, ?_, ?_, hρ⟩
    · simp only [AExp.subst]
      congr 1
      funext i
      exact (hMs i).1
    · simp only [FExp.subst_app]
      congr 1
      funext i
      rw [Var.src_map (FExp.subst · Ms), (hMs i).2.1, (hMs i).2.2, Var.src_src_tgt]
    · simp only [FExp.subst_app]
      congr 1
      funext i
      rw [Var.tgt_map (FExp.subst · Ms), (hMs i).2.1, (hMs i).2.2, Var.tgt_src_tgt]

/-- Hagino, Prop 2.4.8: an expression that has a typing has a principal typing, of which every
typing (annotated expression with skeleton `e`, its type, and the types of the morphism variables
of `e`) is an instance. -/
theorem exists_principal (e : Exp S V) (h : Nonempty (Typing e)) :
    ∃ t₀ : Typing e, t₀.IsPrincipal := by
  revert h
  induction e with
  | id => exact hasPrincipal_id
  | comp e₁ e₂ ih₁ ih₂ => exact hasPrincipal_comp ih₁ ih₂
  | nt α => exact hasPrincipal_nt α
  | fac ψ es ih => exact hasPrincipal_fac ψ ih
  | fn F es ih => exact hasPrincipal_fn F ih
  | var f => exact hasPrincipal_var f

end Exp

namespace AExp

/-- Hagino, Prop 2.4.8, in the form of the paper: if an annotated expression `a` has a type, there
is a most general annotated expression with the skeleton of `a` that has a type. -/
theorem HasType.exists_mostGeneral {ρ : Ctx S V l} {a : AExp S V l} {K L : FExp S.Γ l}
    (h : a.HasType ρ K L) :
    ∃ (l₀ : ℕ) (ρ₀ : Ctx S V l₀) (a₀ : AExp S V l₀) (K₀ L₀ : FExp S.Γ l₀),
      a₀.HasType ρ₀ K₀ L₀ ∧ a₀.skeleton = a.skeleton ∧
      ∀ (l' : ℕ) (ρ' : Ctx S V l') (a' : AExp S V l') (K' L' : FExp S.Γ l'),
        a'.HasType ρ' K' L' → a'.skeleton = a.skeleton → a₀.MoreGeneral a' := by
  obtain ⟨t₀, ht₀⟩ := Exp.exists_principal a.skeleton ⟨⟨l, ρ, a, K, L, h, rfl⟩⟩
  refine ⟨t₀.l, t₀.ρ, t₀.a, t₀.K, t₀.L, t₀.typed, t₀.skeleton, fun l' ρ' a' K' L' h' hs' => ?_⟩
  obtain ⟨Ms, ha, -⟩ := ht₀ ⟨l', ρ', a', K', L', h', hs'⟩
  exact ⟨Ms, ha⟩

end AExp

end CPL
