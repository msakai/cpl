module

public import CPL.CDT.Theory

/-!
# The standard CDT declarations (Hagino, Figure 3.1)

The declarations of Figure 3.1 as one sequence from the empty signature:

```
right object 1 with !                                   end object
left  object 0 with !!                                  end object
right object prod(X, Y) with pair is pi1: prod → X; pi2: prod → Y      end object
left  object coprod(X, Y) with case is in1: X → coprod; in2: Y → coprod end object
right object exp(X, Y) with curry is eval: prod(exp, X) → Y            end object
left  object nat with pr is zero: 1 → nat; succ: nat → nat             end object
left  object list(X) with prl is nil: 1 → list; cons: prod(X, list) → list end object
right object inflist(X) with fold is head: inflist → X; tail: inflist → inflist end object
right object conat with copr is pred: conat → coprod(1, conat)          end object
right object dyn0(I, O) with univ0 is next0: prod(dyn0, I) → dyn0; output0: dyn0 → O end object
```

Each declaration is valid (Def 3.2.2), and `decide` checks the variances (∗)/(∗∗) of the declared
functors: `prod` and `coprod` are `++`, `exp` and `dyn0` are `−+`, `list` and `inflist` are `+`.
The whole sequence is `CDT.Library.seq`; its theory (Def 3.4.3) is `seq.theory`.
-/

@[expose] public section

namespace CPL.CDT.Library

open CPL Decl

/-- A symbol of `S` as a symbol of `S.extend D`. -/
abbrev up {S : CSig} {D : Decl S.Γ} {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) :
    (S.extend D).Γ.Sym k v :=
  ExtSym.old F

/-! ## `1` and `0` -/

abbrev S₀ : CSig := CSig.empty

/-- `right object 1 with ! end object`. -/
abbrev one : Decl S₀.Γ := ⟨.right, 0, 0, Fin.elim0, Fin.elim0⟩
abbrev S₁ : CSig := S₀.extend one

/-- `left object 0 with !! end object`. -/
abbrev zero : Decl S₁.Γ := ⟨.left, 0, 0, Fin.elim0, Fin.elim0⟩
abbrev S₂ : CSig := S₁.extend zero

/-! ## Products and coproducts -/

/-- `right object prod(X, Y) with pair is pi1: prod → X; pi2: prod → Y end object`. -/
abbrev prod : Decl S₂.Γ := ⟨.right, 2, 2, ![self, self], ![param 0, param 1]⟩
abbrev S₃ : CSig := S₂.extend prod

/-- `left object coprod(X, Y) with case is in1: X → coprod; in2: Y → coprod end object`. -/
abbrev coprod : Decl S₃.Γ := ⟨.left, 2, 2, ![param 0, param 1], ![self, self]⟩
abbrev S₄ : CSig := S₃.extend coprod

/-! ## Exponentials -/

/-- `prod(E₁, E₂)` over `S₄`. -/
abbrev prodE₄ {n : ℕ} (E₁ E₂ : FExp S₄.Γ n) : FExp S₄.Γ n :=
  .app (up (D := coprod) (S₂.newSym prod)) ![E₁, E₂]

/-- `right object exp(X, Y) with curry is eval: prod(exp, X) → Y end object`. -/
abbrev exp : Decl S₄.Γ := ⟨.right, 2, 1, ![prodE₄ self (param 0)], ![param 1]⟩
abbrev S₅ : CSig := S₄.extend exp

/-! ## Natural numbers and lists -/

/-- `1` over `S₅`. -/
abbrev oneE₅ {n : ℕ} : FExp S₅.Γ n :=
  .app (up (D := exp) (up (D := coprod) (up (D := prod) (up (D := zero) (S₀.newSym one))))) ![]

/-- `left object nat with pr is zero: 1 → nat; succ: nat → nat end object`. -/
abbrev nat : Decl S₅.Γ := ⟨.left, 0, 2, ![oneE₅, self], ![self, self]⟩
abbrev S₆ : CSig := S₅.extend nat

/-- `1` over `S₆`. -/
abbrev oneE₆ {n : ℕ} : FExp S₆.Γ n :=
  .app (up (D := nat) (up (D := exp) (up (D := coprod) (up (D := prod)
    (up (D := zero) (S₀.newSym one)))))) ![]

/-- `prod(E₁, E₂)` over `S₆`. -/
abbrev prodE₆ {n : ℕ} (E₁ E₂ : FExp S₆.Γ n) : FExp S₆.Γ n :=
  .app (up (D := nat) (up (D := exp) (up (D := coprod) (S₂.newSym prod)))) ![E₁, E₂]

/-- `left object list(X) with prl is nil: 1 → list; cons: prod(X, list) → list end object`. -/
abbrev list : Decl S₆.Γ := ⟨.left, 1, 2, ![oneE₆, prodE₆ (param 0) self], ![self, self]⟩
abbrev S₇ : CSig := S₆.extend list

/-! ## Infinite lists, co-natural numbers and automata -/

/-- `right object inflist(X) with fold is head: inflist → X; tail: inflist → inflist
end object`. -/
abbrev inflist : Decl S₇.Γ := ⟨.right, 1, 2, ![self, self], ![param 0, self]⟩
abbrev S₈ : CSig := S₇.extend inflist

/-- `coprod(1, E)` over `S₈`. -/
abbrev coprodOneE₈ {n : ℕ} (E : FExp S₈.Γ n) : FExp S₈.Γ n :=
  .app (up (D := inflist) (up (D := list) (up (D := nat) (up (D := exp)
    (S₃.newSym coprod)))))
    ![.app (up (D := inflist) (up (D := list) (up (D := nat) (up (D := exp)
      (up (D := coprod) (up (D := prod) (up (D := zero) (S₀.newSym one)))))))) ![], E]

/-- `right object conat with copr is pred: conat → coprod(1, conat) end object`. -/
abbrev conat : Decl S₈.Γ := ⟨.right, 0, 1, ![self], ![coprodOneE₈ self]⟩
abbrev S₉ : CSig := S₈.extend conat

/-- `prod(E₁, E₂)` over `S₉`. -/
abbrev prodE₉ {n : ℕ} (E₁ E₂ : FExp S₉.Γ n) : FExp S₉.Γ n :=
  .app (up (D := conat) (up (D := inflist) (up (D := list) (up (D := nat) (up (D := exp)
    (up (D := coprod) (S₂.newSym prod))))))) ![E₁, E₂]

/-- `right object dyn0(I, O) with univ0 is next0: prod(dyn0, I) → dyn0; output0: dyn0 → O
end object`. -/
abbrev dyn0 : Decl S₉.Γ := ⟨.right, 2, 2, ![prodE₉ self (param 0), self], ![self, param 1]⟩
abbrev S₁₀ : CSig := S₉.extend dyn0

/-! ## Validity and variances -/

theorem one_valid : one.Valid := by decide
theorem zero_valid : zero.Valid := by decide
theorem prod_valid : prod.Valid := by decide
theorem coprod_valid : coprod.Valid := by decide
theorem exp_valid : exp.Valid := by decide
theorem nat_valid : nat.Valid := by decide
theorem list_valid : list.Valid := by decide
theorem inflist_valid : inflist.Valid := by decide
theorem conat_valid : conat.Valid := by decide
theorem dyn0_valid : dyn0.Valid := by decide

/-- `prod` is covariant in both arguments. -/
theorem prod_var : prod.var = ![.pos, .pos] := by decide
/-- `coprod` is covariant in both arguments. -/
theorem coprod_var : coprod.var = ![.pos, .pos] := by decide
/-- `exp` is contravariant in its first and covariant in its second argument. -/
theorem exp_var : exp.var = ![.neg, .pos] := by decide
/-- `list` is covariant. -/
theorem list_var : list.var = ![.pos] := by decide
/-- `inflist` is covariant. -/
theorem inflist_var : inflist.var = ![.pos] := by decide
/-- `dyn0` is contravariant in the inputs and covariant in the outputs. -/
theorem dyn0_var : dyn0.var = ![.neg, .pos] := by decide

/-- Hagino, Figure 3.1: the standard declarations as one sequence from the empty signature. -/
def seq : DeclSeq CSig.empty S₁₀ :=
  .cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <|
  .cons coprod coprod_valid <| .cons exp exp_valid <| .cons nat nat_valid <|
  .cons list list_valid <| .cons inflist inflist_valid <| .cons conat conat_valid <|
  .cons dyn0 dyn0_valid <| .nil _

/-- The theory of the standard declarations (Def 3.4.3). -/
noncomputable abbrev theory : CTheory S₁₀ := seq.theory

end CPL.CDT.Library
