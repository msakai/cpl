module

public import CPL.CSL.MapExp
public import CPL.CSL.Rename
public import CPL.CSL.DenotationSubst
public import CPL.Prog.Computable

/-!
# Syntactic lemmas on `E[e⃗]`

`FExp.mapE` (`E[e₁/X₁, …, eₙ/Xₙ]`) commutes with renaming along a signature morphism, with
substitution of the annotations and with substitution of the morphism variables. A substitution
inside `E` can be pushed into the arguments (`FExp.subst_mapE`), and `E[e⃗]` only depends on the
arguments of the variables occurring in `E` (`FExp.mapE_congr`). These are the facts needed to
recognize the right-hand sides of the reduction rules (Def 4.1.7) as instances of the equations of
a declaration (Def 3.4.1).
-/

@[expose] public section

namespace CPL

open AExp

namespace FExp

variable {S S' : CSig} {V W : Type} {n p l m : ℕ}

/-! ### Occurrences and varities -/

/-- A variable that does not occur has varity `⊥`. -/
theorem varity_eq_free_of_not_occurs {Γ : FSig} :
    (E : FExp Γ n) → {x : Fin n} → ¬ E.Occurs x → E.varity x = .free
  | var i, x, h => by
    simp only [varity_var]
    exact Pi.single_eq_of_ne (Ne.symm h) _
  | @app _ _ _ v F Es, x, h => by
    show (∑ j, v j * (Matrix.of fun k => (Es k).varity) j x) = Var.free
    refine Finset.sum_eq_zero fun j _ => ?_
    rw [Matrix.of_apply, varity_eq_free_of_not_occurs (Es j) fun hj => h ⟨j, hj⟩]
    exact mul_zero _

/-- In the absence of free-variant functor symbols, a variable that occurs does not have
varity `⊥`. -/
theorem varity_ne_free_of_occurs {Γ : FSig} (hΓ : Γ.NoFree) :
    (E : FExp Γ n) → {x : Fin n} → E.Occurs x → E.varity x ≠ .free
  | var i, x, h => by
    cases h
    simp only [varity_var, Pi.single_eq_same]
    decide
  | @app _ _ _ v F Es, x, ⟨j, hj⟩ => by
    have hle : v j * (Es j).varity x ≤ (app F Es).varity x :=
      Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j x
    have hne := varity_ne_free_of_occurs hΓ (Es j) hj
    have hF := hΓ F j
    revert hle hne hF
    generalize v j = a; generalize (Es j).varity x = b; generalize (app F Es).varity x = c
    revert a b c; decide

theorem occurs_iff_varity_ne_free {Γ : FSig} (hΓ : Γ.NoFree) (E : FExp Γ n) (x : Fin n) :
    E.Occurs x ↔ E.varity x ≠ .free :=
  ⟨varity_ne_free_of_occurs hΓ E, fun h => by_contra fun h' => h (varity_eq_free_of_not_occurs E h')⟩

/-- A substitution only matters at the variables that occur. -/
theorem subst_congr_of_occurs {Γ : FSig} :
    (E : FExp Γ n) → {K L : Fin n → FExp Γ l} → (∀ i, E.Occurs i → K i = L i) →
    E.subst K = E.subst L
  | var i, _, _, h => h i rfl
  | app F Es, _, _, h => by
    simp only [subst_app]
    exact congrArg (app F) (funext fun j => subst_congr_of_occurs (Es j) fun i hi => h i ⟨j, hi⟩)

theorem occurs_rename {Γ Γ' : FSig} (σ : Γ.Hom Γ') :
    (E : FExp Γ n) → (x : Fin n) → ((E.rename σ).Occurs x ↔ E.Occurs x)
  | var _, _ => Iff.rfl
  | app _ Es, x => exists_congr fun j => occurs_rename σ (Es j) x

theorem occurs_subst {Γ : FSig} :
    (E : FExp Γ n) → (K : Fin n → FExp Γ l) → (x : Fin l) →
    ((E.subst K).Occurs x ↔ ∃ i, E.Occurs i ∧ (K i).Occurs x)
  | var i, K, x => ⟨fun h => ⟨i, rfl, h⟩, fun ⟨_, hi, h⟩ => by cases hi; exact h⟩
  | app _ Es, K, x => by
    simp only [subst_app]
    change (∃ j, ((Es j).subst K).Occurs x) ↔ _
    simp only [occurs_subst (Es _) K x]
    exact ⟨fun ⟨j, i, hi, h⟩ => ⟨i, ⟨j, hi⟩, h⟩, fun ⟨i, ⟨j, hi⟩, h⟩ => ⟨j, i, hi, h⟩⟩

/-! ### `E[e⃗]` and renaming, substitution -/

/-- Renaming commutes with `E[e⃗]`. -/
theorem mapE_rename (σ : S ⟶ S') (K : Fin n → FExp S.Γ l) (es : Fin n → AExp S V l) :
    (E : FExp S.Γ n) →
    (E.mapE K es).rename σ =
      (E.rename σ.fsig).mapE (fun i => (K i).rename σ.fsig) (fun i => (es i).rename σ)
  | var _ => rfl
  | app F Es => by
    simp only [mapE, rename_app, AExp.rename]
    refine congrArg (AExp.fn _) (funext fun j => ?_)
    split
    · simp only [AExp.rename, rename_subst]
    · exact mapE_rename σ K es (Es j)

/-- Substituting the annotations commutes with `E[e⃗]`. -/
theorem mapE_subst (K : Fin n → FExp S.Γ l) (es : Fin n → AExp S V l) (Ms : Fin l → FExp S.Γ m) :
    (E : FExp S.Γ n) →
    (E.mapE K es).subst Ms = E.mapE (fun i => (K i).subst Ms) (fun i => (es i).subst Ms)
  | var _ => rfl
  | app F Es => by
    simp only [mapE, AExp.subst]
    refine congrArg (AExp.fn _) (funext fun j => ?_)
    split
    · simp only [AExp.subst, subst_subst]
    · exact mapE_subst K es Ms (Es j)

/-- Substituting the morphism variables commutes with `E[e⃗]`. -/
theorem mapE_bind (K : Fin n → FExp S.Γ l) (es : Fin n → AExp S V l) (σ : V → AExp S W l) :
    (E : FExp S.Γ n) → (E.mapE K es).bind σ = E.mapE K (fun i => (es i).bind σ)
  | var _ => rfl
  | app F Es => by
    simp only [mapE, AExp.bind]
    refine congrArg (AExp.fn _) (funext fun j => ?_)
    split
    · rfl
    · exact mapE_bind K es σ (Es j)

/-- `E[G⃗][e⃗] = E[G⃗[e⃗]]`. -/
theorem subst_mapE (K : Fin p → FExp S.Γ l) (es : Fin p → AExp S V l) :
    (E : FExp S.Γ n) → (Gs : Fin n → FExp S.Γ p) →
    (E.subst Gs).mapE K es = E.mapE (fun i => (Gs i).subst K) (fun i => (Gs i).mapE K es)
  | var _, _ => rfl
  | app F Es, Gs => by
    simp only [subst_app, mapE]
    refine congrArg (AExp.fn _) (funext fun j => ?_)
    split
    · rw [subst_subst]
    · exact subst_mapE K es (Es j) Gs

/-- `E[e⃗]` only depends on the arguments of the variables occurring in `E`, and on the objects
of those that have fixed variance. -/
theorem mapE_congr (hΓ : S.Γ.NoFree) :
    (E : FExp S.Γ n) → {K K' : Fin n → FExp S.Γ l} → {es es' : Fin n → AExp S V l} →
    (∀ i, E.Occurs i → es i = es' i ∧ (E.varity i = .fixed → K i = K' i)) →
    E.mapE K es = E.mapE K' es'
  | var i, _, _, _, _, h => (h i rfl).1
  | @app _ _ _ v F Es, K, K', es, es', h => by
    simp only [mapE]
    refine congrArg (AExp.fn F) (funext fun j => ?_)
    by_cases hj : v j = .fixed
    · simp only [hj, ↓reduceIte]
      refine congrArg AExp.id (subst_congr_of_occurs (Es j) fun i hi => (h i ⟨j, hi⟩).2 ?_)
      have hle : v j * (Es j).varity i ≤ (app F Es).varity i :=
        Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i
      have hne := varity_ne_free_of_occurs hΓ (Es j) hi
      rw [hj] at hle
      revert hle hne
      generalize (Es j).varity i = b; generalize (app F Es).varity i = c
      revert b c; decide
    · simp only [hj, ↓reduceIte]
      refine mapE_congr hΓ (Es j) fun i hi => ⟨(h i ⟨j, hi⟩).1, fun hf => (h i ⟨j, hi⟩).2 ?_⟩
      have hle : v j * (Es j).varity i ≤ (app F Es).varity i :=
        Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i
      have hF := hΓ F j
      rw [hf] at hle
      revert hle hF hj
      generalize v j = a; generalize (app F Es).varity i = c
      revert a c; decide

end FExp

end CPL
