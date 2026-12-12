module

public import CPL.CSL.Denotation
public import Mathlib.Data.Fin.VecNotation
public import Mathlib.Tactic.FinCases

/-!
# The CSL signature of cartesian closed categories (Hagino, Example 2.2.2)

* The signature of Example 2.2.2 (Figure 2.1).
* The most general annotated expression of `ev ∘ pair(f, π₂)`, its type and its denotation
  (Example 2.4.11).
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
abbrev sig : CSig := ⟨Γ, NT, ntDom, ntCod, Fac, facPremDom, facPremCod, facDom, facCod⟩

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

/-! ### The denotation of `ev ∘ pair(f, π₂)` (Example 2.4.11) -/

open CategoryTheory

/-- `ξ(prod(E₁, E₂))(A) = ξprod(ξE₁(A), ξE₂(A))`. -/
theorem obj_prodE {D : Type} [Category D] (ζ : Γ.Assignment D) {n : ℕ} (E₁ E₂ : FExp Γ n)
    (A : Fin n → D) :
    (prodE E₁ E₂).obj ζ A =
      (ζ FS.prod).obj (fun k => VarCat.ofC _ (![E₁.obj ζ A, E₂.obj ζ A] k)) :=
  (FExp.obj_app _ _ _ _).trans
    (congrArg (ζ FS.prod).obj (funext fun k => by fin_cases k <;> rfl))

/-- `ξ(exp(E₁, E₂))(A) = ξexp(ξE₁(A), ξE₂(A))`. -/
theorem obj_expE {D : Type} [Category D] (ζ : Γ.Assignment D) {n : ℕ} (E₁ E₂ : FExp Γ n)
    (A : Fin n → D) :
    (expE E₁ E₂).obj ζ A =
      (ζ FS.exp).obj (fun k => VarCat.ofC _ (![E₁.obj ζ A, E₂.obj ζ A] k)) :=
  (FExp.obj_app _ _ _ _).trans
    (congrArg (ζ FS.exp).obj (funext fun k => by fin_cases k <;> rfl))

/-- Proves the equalities of objects for the `eqToHom`s in `e_den`. -/
macro "ccc_obj" : tactic => `(tactic| first
  | rfl
  | simp [sig, ntDom, ntCod, facPremDom, facPremCod, facDom, facCod, ρ, prodE_subst, expE_subst,
      FExp.obj_subst, obj_prodE, obj_expE])

variable {C : Type} [Category C] (ξ : sig.Assignment C) (A : Fin 3 → C) (ω : MorAssignment ξ ρ A)

/-- Hagino, Example 2.4.11: for objects `A, B, C` (here `A 0, A 1, A 2`) and
`ω(f, A, B, C) : ξprod(A, B) → ξexp(B, C)`, the denotation of `ev ∘ pair(f, π₂)` is
`ξev_{B,C} ∘ ξpair_{ξexp(B,C), B, ξprod(A,B)}(ω(f, A, B, C), ξπ₂_{A,B})`, up to the `eqToHom`s
between the objects `ξK(A)` computed in different ways. -/
theorem e_den : den ξ A ω e _ _ e_hasType =
    eqToHom (by ccc_obj) ≫
      ξ.fac (n := 3) (m := 2) Fac.pair ![(expE Y Z).obj ξ.fn A, A 1, (prodE X Y).obj ξ.fn A]
        (fun i => match i with
          | 0 => eqToHom (by ccc_obj) ≫ ω .f ≫ eqToHom (by ccc_obj)
          | 1 => eqToHom (by ccc_obj) ≫ ξ.nt (n := 2) NT.snd ![A 0, A 1] ≫ eqToHom (by ccc_obj)) ≫
      eqToHom (by ccc_obj) ≫ ξ.nt (n := 2) NT.ev ![A 1, A 2] ≫ eqToHom (by ccc_obj) := by
  simp only [e, den]
  have h₁ : (fun j => FExp.obj ξ.fn (![(Y : FExp Γ 3), Z] j) A) = ![A 1, A 2] :=
    funext fun j => by fin_cases j <;> simp
  have h₂ : (fun j => FExp.obj ξ.fn (![expE (Y : FExp Γ 3) Z, Y, prodE X Y] j) A) =
      ![FExp.obj ξ.fn (expE Y Z) A, A 1, FExp.obj ξ.fn (prodE X Y) A] :=
    funext fun j => by fin_cases j <;> simp
  rw [ξ.nt_congr NT.ev h₁, ξ.fac_congr Fac.pair h₂]
  simp only [Category.assoc, eqToHom_trans, eqToHom_trans_assoc]
  congr 2
  refine congrArg (ξ.fac _ _) (funext fun i => ?_)
  fin_cases i
  · simp only [Fin.zero_eta, Matrix.cons_val_zero, den]
    simp
  · have h₃ : (fun j => FExp.obj ξ.fn (![(X : FExp Γ 3), Y] j) A) = ![A 0, A 1] :=
      funext fun j => by fin_cases j <;> simp
    simp only [Fin.mk_one, Matrix.cons_val_one, Matrix.cons_val_zero, den]
    rw [ξ.nt_congr NT.snd h₃]
    simp
end CPL.Examples.CCC
