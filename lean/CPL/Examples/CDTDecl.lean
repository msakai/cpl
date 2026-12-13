module

public import CPL.CDT.Theory

/-!
# Examples of CDT declarations (Hagino, Sections 3.2 and 3.3)

Declarations of `1`, `prod`, `exp`, `coprod`, `nat` and `list`, starting from the empty
signature, with their validity (Def 3.2.2) and the variances (∗)/(∗∗) of the declared functors
checked by `decide`. In particular `exp` gets the variance `−+`.
-/

@[expose] public section

namespace CPL.Examples.CDTDecl

open CPL Decl

/-- The empty signature. -/
abbrev S₀ : CSig := CSig.empty

/-- `right object 1 with ! end object`. -/
abbrev one : Decl S₀.Γ := ⟨.right, 0, 0, Fin.elim0, Fin.elim0⟩

abbrev S₁ : CSig := S₀.extend one

/-- `right object prod(X, Y) with pair is π₁ : prod → X; π₂ : prod → Y end object`. -/
abbrev prod : Decl S₁.Γ := ⟨.right, 2, 2, ![self, self], ![param 0, param 1]⟩

example : prod.Valid := by decide
example : prod.var = ![.pos, .pos] := by decide

abbrev S₂ : CSig := S₁.extend prod

/-- `prod(E₁, E₂)` over `S₂`. -/
abbrev prodE {n : ℕ} (E₁ E₂ : FExp S₂.Γ n) : FExp S₂.Γ n := .app (S₁.newSym prod) ![E₁, E₂]

/-- `1` over `S₂`. -/
abbrev oneE {n : ℕ} : FExp S₂.Γ n := .app (Γ := S₂.Γ) (ExtSym.old (S₀.newSym one)) ![]

/-- `right object exp(X, Y) with curry is eval : prod(exp, X) → Y end object`. -/
abbrev exp : Decl S₂.Γ := ⟨.right, 2, 1, ![prodE self (param 0)], ![param 1]⟩

example : exp.Valid := by decide
/-- `exp` is contravariant in its first and covariant in its second argument. -/
example : exp.var = ![.neg, .pos] := by decide

/-- `left object coprod(X, Y) with case is in₁ : X → coprod; in₂ : Y → coprod end object`. -/
abbrev coprod : Decl S₂.Γ := ⟨.left, 2, 2, ![param 0, param 1], ![self, self]⟩

example : coprod.Valid := by decide
example : coprod.var = ![.pos, .pos] := by decide

/-- `left object nat with pr is zero : 1 → nat; succ : nat → nat end object`. -/
abbrev nat : Decl S₂.Γ := ⟨.left, 0, 2, ![oneE, self], ![self, self]⟩

example : nat.Valid := by decide

/-- `left object list(X) with prl is nil : 1 → list; cons : prod(X, list) → list end object`. -/
abbrev list : Decl S₂.Γ := ⟨.left, 1, 2, ![oneE, prodE (param 0) self], ![self, self]⟩

example : list.Valid := by decide
example : list.var = ![.pos] := by decide

/-- A declaration violating the restriction: `F` contravariant in `exp(F, X)`. -/
abbrev bad : Decl (S₂.extend exp).Γ :=
  ⟨.left, 1, 1, ![.app (S₂.newSym exp) ![self, param 0]], ![self]⟩

example : ¬ bad.Valid := by decide

theorem S₂_noFree : S₂.Γ.NoFree := prod.extΓ_noFree (one.extΓ_noFree CSig.empty_noFree)

/-- Hagino, Example 3.4.2: `LEQ_{nat,1}` is `pr(f, g) ∘ zero = f ∘ 1` (the paper writes `f` for
`f ∘ 1`, where `1` is the functor `1` applied to no morphisms). -/
example : (DeclEq.leq S₂ nat S₂_noFree (by decide) rfl 0).concl.lhs =
    .comp (DeclEq.psiF S₂ nat) (DeclEq.alphaA S₂ nat 0) := rfl

/-- Hagino, Example 3.4.2: `LEQ_{nat,2}` is `pr(f, g) ∘ succ = g ∘ pr(f, g)`. -/
example : (DeclEq.leq S₂ nat S₂_noFree (by decide) rfl 1).concl =
    { lhs := .comp (DeclEq.psiF S₂ nat) (DeclEq.alphaA S₂ nat 1)
      rhs := .comp (.var (some 1)) (DeclEq.psiF S₂ nat)
      dom := _, cod := _, lhs_ty := (DeclEq.leq S₂ nat S₂_noFree (by decide) rfl 1).concl.lhs_ty
      rhs_ty := (DeclEq.leq S₂ nat S₂_noFree (by decide) rfl 1).concl.rhs_ty } := rfl

/-- The sequence `1`, `prod`, `exp` of declarations. -/
def seq : DeclSeq S₀ (S₂.extend exp) :=
  .cons one (by decide) (.cons prod (by decide) (.cons exp (by decide) (.nil _)))

/-- The theory of the sequence `1`, `prod`, `exp` (Def 3.4.3). -/
noncomputable example : CTheory (S₂.extend exp) := seq.theory

end CPL.Examples.CDTDecl
