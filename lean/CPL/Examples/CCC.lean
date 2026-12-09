module

public import CPL.CSL.Exp
public import Mathlib.Data.Fin.VecNotation
public import Mathlib.Tactic.FinCases

/-!
# The CSL signature of cartesian closed categories (Hagino, Example 2.2.2)

* The signature of Example 2.2.2 (Figure 2.1).
* The most general annotated expression of `ev ∘ pair(f, π₂)` and its type (Example 2.4.11).
-/

@[expose] public section

namespace CPL.Examples.CCC

/-- The functor symbols `1`, `prod(+, +)`, `exp(−, +)`. -/
inductive FS : (k : ℕ) → (Fin k → Var) → Type
  | one : FS 0 ![]
  | prod : FS 2 ![.pos, .pos]
  | exp : FS 2 ![.neg, .pos]

/-- The functor symbols of Example 2.2.2. -/
def Γ : FSig := ⟨FS⟩

/-- `1`. -/
def oneE {n : ℕ} : FExp Γ n := .app (Γ := Γ) FS.one ![]

/-- `prod(E₁, E₂)`. -/
def prodE {n : ℕ} (E₁ E₂ : FExp Γ n) : FExp Γ n := .app (Γ := Γ) FS.prod ![E₁, E₂]

/-- `exp(E₁, E₂)`. -/
def expE {n : ℕ} (E₁ E₂ : FExp Γ n) : FExp Γ n := .app (Γ := Γ) FS.exp ![E₁, E₂]

/-- The natural transformation symbols `π₁, π₂ : prod(X, Y) →· X, Y` and
`ev : prod(exp(X, Y), X) →· Y`. -/
inductive NT : ℕ → Type
  | fst : NT 2
  | snd : NT 2
  | ev : NT 2

/-- The factorizer symbols `!`, `pair`, `curry`. -/
inductive Fac : ℕ → ℕ → Type
  /-- `! : X → 1` (variable `X`, no premises). -/
  | bang : Fac 1 0
  /-- From `f : Z → X` and `g : Z → Y`, `pair(f, g) : Z → prod(X, Y)` (variables `X, Y, Z`). -/
  | pair : Fac 3 2
  /-- From `h : prod(Z, X) → Y`, `curry(h) : Z → exp(X, Y)` (variables `X, Y, Z`). -/
  | curry : Fac 3 1

/-- The variables `X, Y, Z`. -/
abbrev X {n : ℕ} : FExp Γ (n + 1) := .var 0
/-- The variables `X, Y, Z`. -/
abbrev Y {n : ℕ} : FExp Γ (n + 2) := .var 1
/-- The variables `X, Y, Z`. -/
abbrev Z {n : ℕ} : FExp Γ (n + 3) := .var 2

/-- Domains of the natural transformation symbols. -/
def ntDom : {n : ℕ} → NT n → FExp Γ n
  | _, .fst => prodE X Y
  | _, .snd => prodE X Y
  | _, .ev => prodE (expE X Y) X

/-- Codomains of the natural transformation symbols. -/
def ntCod : {n : ℕ} → NT n → FExp Γ n
  | _, .fst => X
  | _, .snd => Y
  | _, .ev => Y

/-- Domains of the premises of the factorizer symbols. -/
def facPremDom : {n m : ℕ} → Fac n m → Fin m → FExp Γ n
  | _, _, .bang, i => Fin.elim0 i
  | _, _, .pair, _ => Z
  | _, _, .curry, _ => prodE Z X

/-- Codomains of the premises of the factorizer symbols. -/
def facPremCod : {n m : ℕ} → Fac n m → Fin m → FExp Γ n
  | _, _, .bang, i => Fin.elim0 i
  | _, _, .pair, i => .var i.castSucc
  | _, _, .curry, _ => Y

/-- Domains of the conclusions of the factorizer symbols. -/
def facDom : {n m : ℕ} → Fac n m → FExp Γ n
  | _, _, .bang => X
  | _, _, .pair => Z
  | _, _, .curry => Z

/-- Codomains of the conclusions of the factorizer symbols. -/
def facCod : {n m : ℕ} → Fac n m → FExp Γ n
  | _, _, .bang => oneE
  | _, _, .pair => prodE X Y
  | _, _, .curry => expE X Y

/-- Hagino, Example 2.2.2 (Figure 2.1): the CSL signature for cartesian closed categories. -/
def sig : CSig := ⟨Γ, NT, ntDom, ntCod, Fac, facPremDom, facPremCod, facDom, facCod⟩

/-! ### Example 2.4.11 -/

open AExp

/-- The morphism variable `f`. -/
inductive MV | f

/-- `ρ₅`: `f : prod[Π³₁, Π³₂] → exp[Π³₂, Π³₃]`. -/
def ρ : Ctx sig MV 3 := fun _ => (prodE X Y, expE Y Z)

/-- `ev[Π³₂, Π³₃] ∘ pair[exp[Π³₂, Π³₃], Π³₂, prod[Π³₁, Π³₂]](f, π₂[Π³₁, Π³₂])`. -/
def e : AExp sig MV 3 :=
  .comp (.nt (S := sig) NT.ev ![Y, Z])
    (.fac (S := sig) Fac.pair ![expE Y Z, Y, prodE X Y]
      ![.var .f, .nt (S := sig) NT.snd ![X, Y]])

theorem prodE_subst {n m : ℕ} (E₁ E₂ : FExp Γ n) (Ms : Fin n → FExp Γ m) :
    (prodE E₁ E₂).subst Ms = prodE (E₁.subst Ms) (E₂.subst Ms) := by
  exact congrArg (FExp.app (Γ := Γ) FS.prod) (funext fun i => by fin_cases i <;> rfl)

theorem expE_subst {n m : ℕ} (E₁ E₂ : FExp Γ n) (Ms : Fin n → FExp Γ m) :
    (expE E₁ E₂).subst Ms = expE (E₁.subst Ms) (E₂.subst Ms) := by
  exact congrArg (FExp.app (Γ := Γ) FS.exp) (funext fun i => by fin_cases i <;> rfl)

/-- Hagino, Example 2.4.11: `ρ₅ ⊢ ev[…] ∘ pair[…](f, π₂[…]) : prod[Π³₁, Π³₂] → Π³₃`. -/
theorem e_hasType : HasType ρ e (prodE X Y) Z := by
  have hev := HasType.nt (ρ := ρ) (S := sig) NT.ev ![Y, Z]
  have hsnd := HasType.nt (ρ := ρ) (S := sig) NT.snd ![X, Y]
  have hpair := HasType.fac (ρ := ρ) (S := sig) Fac.pair ![expE Y Z, Y, prodE X Y]
    ![.var .f, .nt (S := sig) NT.snd ![X, Y]] (fun i => by
      fin_cases i
      · exact HasType.var MV.f
      · dsimp only [sig, ntDom, ntCod, facPremDom, facPremCod] at hsnd ⊢
        simpa [prodE_subst] using hsnd)
  dsimp only [sig, ntDom, ntCod, facDom, facCod] at hev hpair
  simp only [prodE_subst, expE_subst, FExp.subst_var', Matrix.cons_val_zero,
    Matrix.cons_val_one, Matrix.cons_val_two, Matrix.head_cons, Matrix.tail_cons] at hev hpair
  exact .comp hev hpair

end CPL.Examples.CCC
