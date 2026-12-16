module

public import CPL.CSL.Sentence
public import CPL.Examples.CCC

/-!
# The CSL theory of cartesian closed categories (Hagino, Example 2.5.3)

* Annotated expressions for the symbols of the CCC signature, with their typing rules.
* The eleven equations of Example 2.5.3, as typed equations between their most general
  annotations. Equations 9 and 11 are corrected (`docs/deviations.md` D7).
* The naturality of `π₁`, derived from equations 4 and 7 in every model, as the paper sketches.
-/

@[expose] public section

namespace CPL.Examples.CCC

open AExp CategoryTheory

/-- The fourth variable `W`. -/
abbrev W {n : ℕ} : FExp Γ (n + 4) := .var 3

variable {V : Type} {l : ℕ}

/-! ### Annotated expressions for the symbols, and their types -/

/-- `π₁[A, B] : prod(A, B) → A`. -/
abbrev fstA (A B : FExp Γ l) : AExp sig V l := .nt (S := sig) NT.fst ![A, B]
/-- `π₂[A, B] : prod(A, B) → B`. -/
abbrev sndA (A B : FExp Γ l) : AExp sig V l := .nt (S := sig) NT.snd ![A, B]
/-- `ev[A, B] : prod(exp(A, B), A) → B`. -/
abbrev evA (A B : FExp Γ l) : AExp sig V l := .nt (S := sig) NT.ev ![A, B]
/-- `![A] : A → 1`. -/
abbrev bangA (A : FExp Γ l) : AExp sig V l := .fac (S := sig) Fac.bang ![A] Fin.elim0
/-- `pair[A, B, C](e₁, e₂) : C → prod(A, B)`. -/
abbrev pairA (A B C : FExp Γ l) (e₁ e₂ : AExp sig V l) : AExp sig V l :=
  .fac (S := sig) Fac.pair ![A, B, C] ![e₁, e₂]
/-- `curry[A, B, C](e) : C → exp(A, B)`. -/
abbrev curryA (A B C : FExp Γ l) (e : AExp sig V l) : AExp sig V l :=
  .fac (S := sig) Fac.curry ![A, B, C] ![e]
/-- `1 : 1 → 1`, the functor `1` applied to no morphisms. -/
abbrev oneA : AExp sig V l := .fn (S := sig) FS.one ![]
/-- `prod(e₁, e₂)`. -/
abbrev prodA (e₁ e₂ : AExp sig V l) : AExp sig V l := .fn (S := sig) FS.prod ![e₁, e₂]
/-- `exp(e₁, e₂)`. -/
abbrev expA (e₁ e₂ : AExp sig V l) : AExp sig V l := .fn (S := sig) FS.exp ![e₁, e₂]

variable {ρ : Ctx sig V l}

/-- Normalizes the substitutions in the types of the symbols. -/
theorem oneE_subst {n m : ℕ} (Ms : Fin n → FExp Γ m) : (oneE : FExp Γ n).subst Ms = oneE :=
  congrArg (FExp.app (Γ := Γ) FS.one) (funext fun i => i.elim0)

syntax "ccc_ty" (Lean.Parser.Tactic.location)? : tactic

macro_rules
  | `(tactic| ccc_ty $[$loc]?) => `(tactic|
    simp only [sig, ntDom, ntCod, facPremDom, facPremCod, facDom, facCod, prodE_subst,
      expE_subst, oneE_subst, FExp.subst_var', Matrix.cons_val_zero, Matrix.cons_val_one,
      Matrix.cons_val_two, Matrix.head_cons, Matrix.tail_cons, Fin.castSucc_zero,
      Fin.castSucc_one] $[$loc]?)

theorem fstA_ty (A B : FExp Γ l) : HasType ρ (fstA A B) (prodE A B) A := by
  have h := HasType.nt (ρ := ρ) (S := sig) NT.fst ![A, B]
  ccc_ty at h
  exact h

theorem sndA_ty (A B : FExp Γ l) : HasType ρ (sndA A B) (prodE A B) B := by
  have h := HasType.nt (ρ := ρ) (S := sig) NT.snd ![A, B]
  ccc_ty at h
  exact h

theorem evA_ty (A B : FExp Γ l) : HasType ρ (evA A B) (prodE (expE A B) A) B := by
  have h := HasType.nt (ρ := ρ) (S := sig) NT.ev ![A, B]
  ccc_ty at h
  exact h

theorem bangA_ty (A : FExp Γ l) : HasType ρ (bangA A) A oneE := by
  have h := HasType.fac (ρ := ρ) (S := sig) Fac.bang ![A] Fin.elim0 (fun i => i.elim0)
  ccc_ty at h
  exact h

theorem pairA_ty {A B C : FExp Γ l} {e₁ e₂ : AExp sig V l} (h₁ : HasType ρ e₁ C A)
    (h₂ : HasType ρ e₂ C B) : HasType ρ (pairA A B C e₁ e₂) C (prodE A B) := by
  have h := HasType.fac (ρ := ρ) (S := sig) Fac.pair ![A, B, C] ![e₁, e₂] (fun i => by
    fin_cases i
    · exact h₁
    · exact h₂)
  ccc_ty at h
  exact h

theorem curryA_ty {A B C : FExp Γ l} {e : AExp sig V l} (h₁ : HasType ρ e (prodE C A) B) :
    HasType ρ (curryA A B C e) C (expE A B) := by
  have h := HasType.fac (ρ := ρ) (S := sig) Fac.curry ![A, B, C] ![e] (fun i => by
    fin_cases i
    ccc_ty
    exact h₁)
  ccc_ty at h
  exact h

theorem oneA_ty : HasType ρ oneA oneE oneE :=
  HasType.fn (S := sig) FS.one ![] ![] ![] (fun i => i.elim0) (fun i => i.elim0)

theorem prodA_ty {A B A' B' : FExp Γ l} {e₁ e₂ : AExp sig V l} (h₁ : HasType ρ e₁ A A')
    (h₂ : HasType ρ e₂ B B') : HasType ρ (prodA e₁ e₂) (prodE A B) (prodE A' B') :=
  HasType.fn (S := sig) FS.prod ![e₁, e₂] ![A, B] ![A', B']
    (fun i => by fin_cases i; exacts [h₁, h₂])
    (fun i hv => by fin_cases i <;> cases hv)

/-- `exp(e₁, e₂) : exp(A, B) → exp(A', B')` for `e₁ : A' → A` (contravariant) and
`e₂ : B → B'`. -/
theorem expA_ty {A B A' B' : FExp Γ l} {e₁ e₂ : AExp sig V l} (h₁ : HasType ρ e₁ A' A)
    (h₂ : HasType ρ e₂ B B') : HasType ρ (expA e₁ e₂) (expE A B) (expE A' B') :=
  HasType.fn (S := sig) FS.exp ![e₁, e₂] ![A, B] ![A', B']
    (fun i => by fin_cases i; exacts [h₁, h₂])
    (fun i hv => by fin_cases i <;> cases hv)

theorem idA_ty (K : FExp Γ l) : HasType ρ (.id (S := sig) K) K K := HasType.id (ρ := ρ) K

theorem var_ty (f : V) : HasType ρ (.var f) (ρ f).1 (ρ f).2 := .var f

/-! ### The equations of Example 2.5.3 -/

/-- 1. `f = !` for `f : X → 1`. -/
def eq1 : TEq (S := sig) (V := Fin 1) (l := 1) ![(X, oneE)] :=
  ⟨.var 0, bangA X, X, oneE, var_ty 0, bangA_ty X⟩

/-- 2. `1 = I`. -/
def eq2 : TEq (S := sig) (V := Empty) (l := 0) Empty.elim :=
  ⟨oneA, .id oneE, oneE, oneE, oneA_ty, idA_ty _⟩

/-- 3. `pair(π₁, π₂) = I`. -/
def eq3 : TEq (S := sig) (V := Empty) (l := 2) Empty.elim :=
  ⟨pairA X Y (prodE X Y) (fstA X Y) (sndA X Y), .id (prodE X Y), prodE X Y, prodE X Y,
    pairA_ty (fstA_ty X Y) (sndA_ty X Y), idA_ty _⟩

/-- 4. `π₁ ∘ pair(f, g) = f` for `f : Z → X`, `g : Z → Y`. -/
def eq4 : TEq (S := sig) (V := Fin 2) (l := 3) ![(Z, X), (Z, Y)] :=
  ⟨.comp (fstA X Y) (pairA X Y Z (.var 0) (.var 1)), .var 0, Z, X,
    .comp (fstA_ty X Y) (pairA_ty (var_ty 0) (var_ty 1)), var_ty 0⟩

/-- 5. `π₂ ∘ pair(f, g) = g` for `f : Z → X`, `g : Z → Y`. -/
def eq5 : TEq (S := sig) (V := Fin 2) (l := 3) ![(Z, X), (Z, Y)] :=
  ⟨.comp (sndA X Y) (pairA X Y Z (.var 0) (.var 1)), .var 1, Z, Y,
    .comp (sndA_ty X Y) (pairA_ty (var_ty 0) (var_ty 1)), var_ty 1⟩

/-- 6. `pair(f, g) ∘ h = pair(f ∘ h, g ∘ h)` for `f : Z → X`, `g : Z → Y`, `h : W → Z`. -/
def eq6 : TEq (S := sig) (V := Fin 3) (l := 4) ![(Z, X), (Z, Y), (W, Z)] :=
  ⟨.comp (pairA X Y Z (.var 0) (.var 1)) (.var 2),
    pairA X Y W (.comp (.var 0) (.var 2)) (.comp (.var 1) (.var 2)), W, prodE X Y,
    .comp (pairA_ty (var_ty 0) (var_ty 1)) (var_ty 2),
    pairA_ty (.comp (var_ty 0) (var_ty 2)) (.comp (var_ty 1) (var_ty 2))⟩

/-- 7. `prod(f, g) = pair(f ∘ π₁, g ∘ π₂)` for `f : X → Z`, `g : Y → W`. -/
def eq7 : TEq (S := sig) (V := Fin 2) (l := 4) ![(X, Z), (Y, W)] :=
  ⟨prodA (.var 0) (.var 1),
    pairA Z W (prodE X Y) (.comp (.var 0) (fstA X Y)) (.comp (.var 1) (sndA X Y)),
    prodE X Y, prodE Z W, prodA_ty (var_ty 0) (var_ty 1),
    pairA_ty (.comp (var_ty 0) (fstA_ty X Y)) (.comp (var_ty 1) (sndA_ty X Y))⟩

/-- 8. `curry(ev) = I`. -/
def eq8 : TEq (S := sig) (V := Empty) (l := 2) Empty.elim :=
  ⟨curryA X Y (expE X Y) (evA X Y), .id (expE X Y), expE X Y, expE X Y,
    curryA_ty (evA_ty X Y), idA_ty _⟩

/-- 9. `ev ∘ prod(curry(f), I) = f` for `f : prod(Z, X) → Y` (corrected, D7). -/
def eq9 : TEq (S := sig) (V := Fin 1) (l := 3) ![(prodE Z X, Y)] :=
  ⟨.comp (evA X Y) (prodA (curryA X Y Z (.var 0)) (.id X)), .var 0, prodE Z X, Y,
    .comp (evA_ty X Y) (prodA_ty (curryA_ty (var_ty 0)) (idA_ty X)), var_ty 0⟩

/-- 10. `curry(f) ∘ g = curry(f ∘ prod(g, I))` for `f : prod(Z, X) → Y`, `g : W → Z`. -/
def eq10 : TEq (S := sig) (V := Fin 2) (l := 4) ![(prodE Z X, Y), (W, Z)] :=
  ⟨.comp (curryA X Y Z (.var 0)) (.var 1),
    curryA X Y W (.comp (.var 0) (prodA (.var 1) (.id X))), W, expE X Y,
    .comp (curryA_ty (var_ty 0)) (var_ty 1),
    curryA_ty (.comp (var_ty 0) (prodA_ty (var_ty 1) (idA_ty X)))⟩

/-- 11. `exp(f, g) = curry(g ∘ ev ∘ prod(I, f))` for `f : Z → X`, `g : Y → W` (corrected, D7). -/
def eq11 : TEq (S := sig) (V := Fin 2) (l := 4) ![(Z, X), (Y, W)] :=
  ⟨expA (.var 0) (.var 1),
    curryA Z W (expE X Y) (.comp (.var 1) (.comp (evA X Y) (prodA (.id (expE X Y)) (.var 0)))),
    expE X Y, expE Z W, expA_ty (var_ty 0) (var_ty 1),
    curryA_ty (.comp (var_ty 1) (.comp (evA_ty X Y) (prodA_ty (idA_ty _) (var_ty 0))))⟩

/-- Hagino, Example 2.5.3: the CSL theory of cartesian closed categories. -/
def theory : CTheory sig :=
  {.ofTEq eq1, .ofTEq eq2, .ofTEq eq3, .ofTEq eq4, .ofTEq eq5, .ofTEq eq6, .ofTEq eq7,
    .ofTEq eq8, .ofTEq eq9, .ofTEq eq10, .ofTEq eq11}

/-! ### Naturality of `π₁` (Example 2.5.3) -/

/-- The naturality of `π₁`: `π₁ ∘ prod(f, g) = f ∘ π₁` for `f : X → Z`, `g : Y → W`. -/
def fstNat : TEq (S := sig) (V := Fin 2) (l := 4) ![(X, Z), (Y, W)] :=
  ⟨.comp (fstA Z W) (prodA (.var 0) (.var 1)), .comp (.var 0) (fstA X Y), prodE X Y, Z,
    .comp (fstA_ty Z W) (prodA_ty (var_ty 0) (var_ty 1)), .comp (var_ty 0) (fstA_ty X Y)⟩

/-- The instance `X, Y, Z ↦ Z, W, prod(X, Y)` of equation 4 used for `fstNat_holds`. -/
abbrev natMs : Fin 3 → FExp Γ 4 := ![Z, W, prodE X Y]

/-- The instance `f, g ↦ f ∘ π₁, g ∘ π₂` of equation 4 used for `fstNat_holds`. -/
abbrev natσ : Fin 2 → AExp sig (Fin 2) 4 := ![.comp (.var 0) (fstA X Y), .comp (.var 1) (sndA X Y)]

/-- Hagino, Example 2.5.3: the naturality of `π₁` holds in every model of the theory, by
`π₁ ∘ prod(f, g) = π₁ ∘ pair(f ∘ π₁, g ∘ π₂) = f ∘ π₁` (equations 7 and 4). -/
theorem fstNat_holds {C : Type} [Category C] (ξ : sig.Assignment C) (hξ : ξ.Models theory)
    (A : Fin 4 → C) (ω : MorAssignment ξ ![(X, Z), (Y, W)] A) : fstNat.Holds ξ A ω := by
  have h7 : eq7.Holds ξ A ω := hξ (.ofTEq eq7) (by simp [theory]) A ω (fun i => i.elim0)
  have hσ : ∀ f, HasType ![(X, Z), (Y, W)] (natσ f) (((CEq.ofTEq eq4).ρ f).1.subst natMs)
      (((CEq.ofTEq eq4).ρ f).2.subst natMs) := fun f => by
    fin_cases f
    · exact .comp (var_ty 0) (fstA_ty X Y)
    · exact .comp (var_ty 1) (sndA_ty X Y)
  have h4 := (hξ (.ofTEq eq4) (by simp [theory])).inst (φ := .ofTEq eq4) natMs natσ hσ A ω
    (fun i => i.elim0)
  have hl : (eq4.inst natMs natσ hσ).lhs =
      .comp (fstA Z W) (pairA Z W (prodE X Y) (natσ 0) (natσ 1)) := by
    simp only [TEq.inst, eq4, AExp.subst, AExp.bind]
    congr 1
    · exact congrArg (AExp.nt _) (funext fun i => by fin_cases i <;> rfl)
    · exact congrArg₂ (AExp.fac _) (funext fun i => by fin_cases i <;> rfl)
        (funext fun i => by fin_cases i <;> rfl)
  unfold TEq.Holds at h4 h7 ⊢
  change den ξ A ω (.comp (fstA Z W) (prodA (.var 0) (.var 1))) _ _
    (.comp (fstA_ty Z W) (prodA_ty (var_ty 0) (var_ty 1))) = _
  rw [den_comp ξ A ω (fstA_ty Z W) (prodA_ty (var_ty 0) (var_ty 1))]
  erw [h7]
  refine (den_comp ξ A ω (fstA_ty Z W) eq7.rhs_ty).symm.trans ?_
  exact (den_eq_of_eq ξ A ω hl.symm _ _).trans h4

end CPL.Examples.CCC
