module

public import CPL.CSL.Exp
public import CPL.CSL.MixedFunctor

/-!
# Functorial expressions applied to morphism expressions

For a functorial expression `E` of `n` variables and expressions `e₁, …, eₙ`, `E.mapE K es` is the
expression `E[e₁/X₁, …, eₙ/Xₙ]` that Hagino uses in the equations of Section 3.4 (LEQ, LFEQ, …):
`E` with each functor symbol `F` read as the expression `F(…)`. If `eᵢ : Kᵢ → Lᵢ` in the direction
given by the variance of `Xᵢ` in `E`, then `E[e⃗] : E[K⃗] → E[L⃗]` (`FExp.mapE_hasType`).

Two details are needed to make this typable:

* At an argument of fixed variance the typing rule for `F(…)` demands a literal identity, so
  `mapE` puts `I[Eⱼ[K⃗]]` there instead of recursing. This has the same denotation, since all
  variables below have fixed variance and are mapped to identities.
* An argument of free variance would need its subexpression typed in some direction, which the
  variances do not determine. We assume that no functor symbol has a free-variant argument
  (`FSig.NoFree`); then a variable has variance `⊥` in `E` exactly when it does not occur in `E`.
-/

@[expose] public section

namespace CPL

@[simp] theorem Var.pos_mul (a : Var) : Var.pos * a = a := by cases a <;> rfl

@[simp] theorem Var.mul_pos (a : Var) : a * Var.pos = a := by cases a <;> rfl

theorem Var.src_mul_neg {α : Type*} {u : Var} (hu : u = .pos ∨ u = .neg) (a b : α) :
    (u * .neg).src a b = u.tgt a b ∧ (u * .neg).tgt a b = u.src a b := by
  rcases hu with rfl | rfl <;> exact ⟨rfl, rfl⟩

namespace FExp

variable {S : CSig} {V : Type} {n l : ℕ}

/-- `E[e₁/X₁, …, eₙ/Xₙ]`, with `I[Eⱼ[K⃗]]` at arguments of fixed variance. -/
def mapE (K : Fin n → FExp S.Γ l) (es : Fin n → AExp S V l) : FExp S.Γ n → AExp S V l
  | var i => es i
  | @app _ _ _ v F Es =>
    .fn F (fun j => if v j = .fixed then .id ((Es j).subst K) else mapE K es (Es j))

theorem mapE_var (K : Fin n → FExp S.Γ l) (es : Fin n → AExp S V l) (i : Fin n) :
    (var i).mapE K es = es i :=
  rfl

/-- A variable of variance `⊥` (i.e., one that does not occur, in the absence of free-variant
functor symbols) can be substituted by anything. -/
theorem subst_congr_of_varity {Γ : FSig} (hΓ : Γ.NoFree) (E : FExp Γ n)
    {K L : Fin n → FExp Γ l} (h : ∀ i, E.varity i ≠ .free → K i = L i) :
    E.subst K = E.subst L := by
  induction E with
  | var i => exact h i (by simp [varity_var])
  | @app k v F Es ih =>
    simp only [subst_app]
    congr 1
    funext j
    refine ih j fun i hi => h i fun hfree => ?_
    have hle := Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i
    simp only [varity_app] at hfree
    rw [hfree, Matrix.of_apply] at hle
    have key : ∀ a b : Var, a ≠ .free → b ≠ .free → ¬ a * b ≤ .free := by decide
    exact key _ _ (hΓ F j) hi hle

/-- The hypothesis on the arguments of `mapE` at one variable, for the direction `u` and the
variance `w` of the variable: nothing if `w = ⊥`; an identity with `Kᵢ = Lᵢ` if `w = ⊤`;
`eᵢ : Kᵢ →^{u•w} Lᵢ` if `w = ±`. -/
def ArgOK (ρ : AExp.Ctx S V l) (u w : Var) (e : AExp S V l) (K L : FExp S.Γ l) : Prop :=
  w = .free ∨ (w = .fixed ∧ K = L ∧ e = .id K) ∨
    ((w = .pos ∨ w = .neg) ∧ AExp.HasType ρ e ((u * w).src K L) ((u * w).tgt K L))

theorem ArgOK.step {ρ : AExp.Ctx S V l} {u v w w' : Var} {e : AExp S V l} {K L : FExp S.Γ l}
    (hv : v = .pos ∨ v = .neg) (hle : v * w' ≤ w) (h : ArgOK ρ u w e K L) :
    ArgOK ρ (u * v) w' e K L := by
  rcases h with hw | ⟨hw, hK, he⟩ | ⟨hw, ht⟩
  · subst hw
    left
    revert hv hle; generalize v = a; generalize w' = b; revert a b; decide
  · subst hw hK he
    by_cases hf : w' = .free
    · exact .inl hf
    by_cases hx : w' = .fixed
    · exact .inr (.inl ⟨hx, rfl, rfl⟩)
    · refine .inr (.inr ⟨?_, ?_⟩)
      · revert hf hx; generalize w' = b; revert b; decide
      · rw [Var.src_self, Var.tgt_self]; exact .id _
  · by_cases hf : w' = .free
    · exact .inl hf
    have hw' : (w' = .pos ∨ w' = .neg) ∧ v * w' = w := by
      revert hv hle hw hf; generalize v = a; generalize w' = b; generalize w = c
      revert a b c; decide
    refine .inr (.inr ⟨hw'.1, ?_⟩)
    rw [mul_assoc, hw'.2]
    exact ht

theorem _root_.CPL.Var.src_src_tgt_mul {α : Type*} {u v : Var} (hu : u = .pos ∨ u = .neg)
    (hv : v = .pos ∨ v = .neg) (a b : α) :
    v.src (u.src a b) (u.tgt a b) = (u * v).src a b ∧
      v.tgt (u.src a b) (u.tgt a b) = (u * v).tgt a b := by
  rcases hu with rfl | rfl <;> rcases hv with rfl | rfl <;> exact ⟨rfl, rfl⟩

/-- Typing of `E[e⃗]`: if each `eᵢ` satisfies `ArgOK` for the direction `u = ±` and the variance
of `Xᵢ` in `E`, then `E[e⃗] : E[K⃗] →^u E[L⃗]`. -/
theorem mapE_hasType (hΓ : S.Γ.NoFree) {ρ : AExp.Ctx S V l} (E : FExp S.Γ n)
    {K L : Fin n → FExp S.Γ l} {es : Fin n → AExp S V l} {u : Var} (hu : u = .pos ∨ u = .neg)
    (h : ∀ i, ArgOK ρ u (E.varity i) (es i) (K i) (L i)) :
    AExp.HasType ρ (E.mapE K es) (u.src (E.subst K) (E.subst L))
      (u.tgt (E.subst K) (E.subst L)) := by
  induction E generalizing u with
  | var i =>
    rcases h i with hw | ⟨hw, -⟩ | ⟨-, ht⟩
    · simp [varity_var] at hw
    · simp [varity_var] at hw
    · simp only [varity_var, Pi.single_eq_same, mul_one] at ht
      exact ht
  | @app k v F Es ih =>
    have hsrc : u.src (app F fun j => (Es j).subst K) (app F fun j => (Es j).subst L) =
        app F (fun j => u.src ((Es j).subst K) ((Es j).subst L)) := by
      rcases hu with rfl | rfl <;> rfl
    have htgt : u.tgt (app F fun j => (Es j).subst K) (app F fun j => (Es j).subst L) =
        app F (fun j => u.tgt ((Es j).subst K) ((Es j).subst L)) := by
      rcases hu with rfl | rfl <;> rfl
    simp only [subst_app, mapE]
    rw [hsrc, htgt]
    -- the arguments below a fixed position are mapped to equal expressions
    have hfixed : ∀ j, v j = .fixed → (Es j).subst K = (Es j).subst L := fun j hj =>
      subst_congr_of_varity hΓ (Es j) fun i hi => by
        have hle := Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i
        rw [hj, Matrix.of_apply] at hle
        simp only [varity_app] at h
        have key : ∀ b c : Var, b ≠ .free → Var.fixed * b ≤ c → c = .fixed := by decide
        have hc := key _ _ hi hle
        rcases h i with hw | ⟨-, hK, -⟩ | ⟨hw, -⟩
        · rw [hc] at hw; cases hw
        · exact hK
        · rw [hc] at hw; rcases hw with hw | hw <;> cases hw
    refine .fn F _ _ _ (fun j => ?_) (fun j hj => ?_)
    · by_cases hj : v j = .fixed
      · simp only [hj, ↓reduceIte, hfixed j hj, Var.src_self, Var.tgt_self]
        exact .id _
      · simp only [hj, ↓reduceIte]
        have hv : v j = .pos ∨ v j = .neg := by
          have := hΓ F j
          revert hj this; generalize v j = a; revert a; decide
        have huv : u * v j = .pos ∨ u * v j = .neg := by
          revert hu hv; generalize u = a; generalize v j = b; revert a b; decide
        rw [(Var.src_src_tgt_mul hu hv _ _).1, (Var.src_src_tgt_mul hu hv _ _).2]
        exact ih j huv fun i => (h i).step hv (by
          simpa only [varity_app, Matrix.of_apply] using
            Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i)
    · simp only [hj, ↓reduceIte, hfixed j hj, Var.src_self]

end FExp

end CPL
