module

public import CPL.Prog.FNormBasic
public import CPL.Prog.NormExp

/-!
# The properties of `Ẽ` for functorial expressions, for FULL

The statements and proofs of CPL/Prog/NormExp.lean, for FULL reductions and unconditioned
canonical elements.

If every functor symbol of a functorial expression `E` has the properties of `DeclSeq.FGoodAt`,
then so has `Ẽ`:

* `DeclSeq.fsem_varRel`: `Ẽ` is monotonic in the covariant variables of `E` and anti-monotonic in
  the contravariant ones;
* `DeclSeq.fmapE_calc`: Prop 4.3.9 for `E`, i.e. `E[e⃗]` is calculable with respect to
  `Ẽ(C⃗) → Ẽ(C⃗')` when each `eᵢ` is (in the direction given by the variance of `Xᵢ`);
* `DeclSeq.fsem_decomp`: if `E` is productive in `x`, an element of `Ẽ(C⃗)` belongs to
  `Ẽ(C⃗[{s}/x])` for some `s ∈ C_x`;
* `DeclSeq.fdestGood`: if `E` is productive in `x`, the elements of `Ẽ(C⃗[{ψR(e⃗) ∘ c}/x])` are
  taken apart by `⇝⇝`.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-! ### The properties for an arbitrary symbol -/

section FGoodSym

variable {k : ℕ} {v : Fin k → Var} {F : S'.Γ.Sym k v}

theorem FGoodSym.mono (hF : ds.FGoodSym T F) (Ks : Fin k → GFExp S')
    (Cs Cs' : Fin k → Set (GExp S')) (h : ∀ p, VarRel (v p) (Cs p) (Cs' p)) :
    ds.fsymI T F Ks Cs ⊆ ds.fsymI T F Ks Cs' :=
  sym_cases (Q := fun k v F => ∀ (Ks : Fin k → GFExp S') (Cs Cs' : Fin k → Set (GExp S')),
    (∀ p, VarRel (v p) (Cs p) (Cs' p)) → ds.fsymI T F Ks Cs ⊆ ds.fsymI T F Ks Cs')
    (fun _ hG => hG.1) hF Ks Cs Cs' h

theorem FGoodSym.funct (hF : ds.FGoodSym T F) (es : Fin k → GExp S') (As Bs : Fin k → GFExp S')
    (Cs Cs' : Fin k → Set (GExp S'))
    (ht : HasType (Ctx.empty S' 0) (.fn F es) (.app F As) (.app F Bs))
    (h : ∀ p, ds.FArgCalc T (v p) (es p) (Cs p) (Cs' p)) :
    ds.FCalc T (.fn F es) (ds.fsymI T F As Cs) (ds.fsymI T F Bs Cs') :=
  sym_cases (Q := fun k v F => ∀ (es : Fin k → GExp S') (As Bs : Fin k → GFExp S')
    (Cs Cs' : Fin k → Set (GExp S')),
    HasType (Ctx.empty S' 0) (.fn F es) (.app F As) (.app F Bs) →
    (∀ p, ds.FArgCalc T (v p) (es p) (Cs p) (Cs' p)) →
    ds.FCalc T (.fn F es) (ds.fsymI T F As Cs) (ds.fsymI T F Bs Cs'))
    (fun _ hG => hG.2.1) hF es As Bs Cs Cs' ht h

theorem FGoodSym.decomp (hF : ds.FGoodSym T F) {q : Fin k} (hq : ds.productive F q = true)
    (Ks : Fin k → GFExp S') (Cs : Fin k → Set (GExp S')) :
    ∀ c₀ ∈ ds.fsymI T F Ks Cs, ∃ s ∈ Cs q, c₀ ∈ ds.fsymI T F Ks (Function.update Cs q {s}) :=
  sym_cases (Q := fun k _ F => ∀ q, ds.productive F q = true →
    ∀ (Ks : Fin k → GFExp S') (Cs : Fin k → Set (GExp S')),
    ∀ c₀ ∈ ds.fsymI T F Ks Cs, ∃ s ∈ Cs q, c₀ ∈ ds.fsymI T F Ks (Function.update Cs q {s}))
    (fun _ hG => hG.2.2.1) hF q hq Ks Cs

theorem FGoodSym.dest (hF : ds.FGoodSym T F) {q : Fin k} (hq : ds.productive F q = true) {m : ℕ}
    (x : Fin m) (Es : Fin k → FExp S'.Γ m) (hp : (Es q).Productive ds.productive x)
    (hd : ds.FDestGood T (Es q) x) (ho : ∀ j, j ≠ q → ¬ (Es j).Occurs x) :
    ds.FDestGood T (.app F Es) x :=
  sym_cases (Q := fun k _ F => ∀ q, ds.productive F q = true →
    ∀ {m : ℕ} (x : Fin m) (Es : Fin k → FExp S'.Γ m),
      (Es q).Productive ds.productive x → ds.FDestGood T (Es q) x →
      (∀ j, j ≠ q → ¬ (Es j).Occurs x) → ds.FDestGood T (.app F Es) x)
    (fun _ hG => hG.2.2.2) hF q hq x Es hp hd ho

end FGoodSym

/-! ### Monotonicity -/

/-- `Ẽ` is monotonic or anti-monotonic in each variable according to its variance in `E`. -/
theorem fsem_varRel {n : ℕ} (E : FExp S'.Γ n) (hE : ds.FAllGood T E) (u : Var)
    (Ks : Fin n → GFExp S') {Cs Cs' : Fin n → Set (GExp S')}
    (h : ∀ x, VarRel (u * E.varity x) (Cs x) (Cs' x)) :
    VarRel u (ds.fsem T E Ks Cs) (ds.fsem T E Ks Cs') := by
  have hΓ := ds.noFree CSig.empty_noFree
  induction E generalizing u with
  | var x =>
    have := h x
    simp only [FExp.varity_var, Pi.single_eq_same, Var.one_def, Var.mul_pos] at this
    exact this
  | @app k v F Es ih =>
    obtain ⟨hF, hEs⟩ := hE
    cases u with
    | free => trivial
    | fixed =>
      refine fsem_congr_sets _ Ks fun x hx => (h x).eq_of_fixed_mul ?_
      exact FExp.varity_ne_free_of_occurs hΓ _ hx
    | pos =>
      show ds.fsem T _ Ks Cs ⊆ ds.fsem T _ Ks Cs'
      rw [fsem_app, fsem_app]
      refine hF.mono _ _ _ fun p => ih p (hEs p) (v p) fun x => ?_
      exact VarRel.mono (by simpa using le_varity_app F Es p x) (h x)
    | neg =>
      show ds.fsem T _ Ks Cs' ⊆ ds.fsem T _ Ks Cs
      rw [fsem_app, fsem_app]
      refine hF.mono _ _ _ fun p => VarRel.neg_mul.1 (ih p (hEs p) (.neg * v p) fun x => ?_)
      rw [mul_assoc]
      exact VarRel.mono (Var.mul_le_mul_left' (le_varity_app F Es p x) _) (h x)

/-- `Ẽ` is monotonic in a covariant (or absent) variable. -/
theorem fsem_mono_var {n : ℕ} (E : FExp S'.Γ n) (hE : ds.FAllGood T E) {x : Fin n}
    (hx : E.varity x = .pos ∨ E.varity x = .free) (Ks : Fin n → GFExp S')
    (Cs : Fin n → Set (GExp S')) {A B : Set (GExp S')} (hAB : A ⊆ B) :
    ds.fsem T E Ks (Function.update Cs x A) ⊆ ds.fsem T E Ks (Function.update Cs x B) := by
  refine fsem_varRel E hE .pos Ks fun y => ?_
  by_cases hy : y = x
  · subst hy
    simp only [Function.update_self, Var.pos_mul]
    rcases hx with hx | hx <;> rw [hx]
    exacts [hAB, trivial]
  · simp only [Function.update_of_ne hy]
    exact VarRel.refl _ _

/-! ### Prop 4.3.9 for functorial expressions -/

/-- Hagino, Prop 4.3.9, for a functorial expression: `E[e⃗]` is calculable with respect to
`Ẽ(C⃗) → Ẽ(C⃗')` in the direction `u`, when each `eₓ` is calculable in the direction `u • vₓ`
given by the variance `vₓ` of `x` in `E` (and is typed as `mapE` needs). -/
theorem fmapE_calc {n : ℕ} (E : FExp S'.Γ n) (hE : ds.FAllGood T E) {K L : Fin n → GFExp S'}
    {Cs Cs' : Fin n → Set (GExp S')} {es : Fin n → GExp S'} {u : Var}
    (hu : u = .pos ∨ u = .neg)
    (hty : ∀ x, FExp.ArgOK (Ctx.empty S' 0) u (E.varity x) (es x) (K x) (L x))
    (hc : ∀ x, ds.FArgCalc T (u * E.varity x) (es x) (Cs x) (Cs' x)) :
    ds.FCalc T (E.mapE K es) (ds.fsem T E (u.src K L) (u.src Cs Cs'))
      (ds.fsem T E (u.tgt K L) (u.tgt Cs Cs')) := by
  have hΓ := ds.noFree CSig.empty_noFree
  have hsrc : ∀ {α : Type} (A B : Fin n → α) (x : Fin n), u.src A B x = u.src (A x) (B x) := by
    intro α A B x; rcases hu with rfl | rfl <;> rfl
  have htgt : ∀ {α : Type} (A B : Fin n → α) (x : Fin n), u.tgt A B x = u.tgt (A x) (B x) := by
    intro α A B x; rcases hu with rfl | rfl <;> rfl
  induction E generalizing u with
  | var x =>
    have := hc x
    simp only [FExp.varity_var, Pi.single_eq_same, Var.one_def, Var.mul_pos] at this
    simp only [fsem_var, hsrc, htgt]
    exact FArgCalc.calc_src_tgt hu this
  | @app k v F Es ih =>
    obtain ⟨hF, hEs⟩ := hE
    have ht := FExp.mapE_hasType hΓ (.app F Es) hu hty
    have happ : ∀ A B : Fin n → GFExp S',
        u.src ((FExp.app F Es).subst A) ((FExp.app F Es).subst B) =
          .app F (fun j => (Es j).subst (u.src A B)) ∧
        u.tgt ((FExp.app F Es).subst A) ((FExp.app F Es).subst B) =
          .app F (fun j => (Es j).subst (u.tgt A B)) := by
      intro A B; rcases hu with rfl | rfl <;> exact ⟨rfl, rfl⟩
    rw [(happ K L).1, (happ K L).2] at ht
    rw [fsem_app, fsem_app]
    refine hF.funct _ _ _ _ _ ht fun j => ?_
    by_cases hj : v j = .fixed
    · -- a fixed argument: an identity between equal sets
      simp only [hj, ↓reduceIte]
      have hfix : ∀ x, (Es j).Occurs x → (FExp.app F Es).varity x = .fixed := fun x hx => by
        have hle := le_varity_app F Es j x
        rw [hj] at hle
        have hne := FExp.varity_ne_free_of_occurs hΓ _ hx
        have key : ∀ a b : Var, a ≠ .free → Var.fixed * a ≤ b → b = .fixed := by decide
        exact key _ _ hne hle
      have heq : ds.fsem T (Es j) (u.src K L) (u.src Cs Cs') =
          ds.fsem T (Es j) (u.tgt K L) (u.tgt Cs Cs') := by
        refine fsem_congr _ fun x hx => ?_
        have hfx := hfix x hx
        have hKL : K x = L x := by
          rcases hty x with h | ⟨-, h, -⟩ | ⟨h, -⟩
          · rw [hfx] at h; cases h
          · exact h
          · rw [hfx] at h; rcases h with h | h <;> cases h
        have hCC : Cs x = Cs' x := by
          have := hc x
          rw [hfx] at this
          have hu' : u * Var.fixed = .fixed := by rcases hu with rfl | rfl <;> rfl
          rw [hu'] at this
          exact this.1
        simp only [hsrc, htgt, hKL, hCC, Var.src_self, Var.tgt_self, and_self]
      rw [heq]
      -- the identity is at `(Es j)[u.src K L]`, and the two substitutions agree
      have hK : (Es j).subst K = (Es j).subst (u.tgt K L) := by
        refine FExp.subst_congr_of_occurs _ fun x hx => ?_
        have hfx := hfix x hx
        have hKL : K x = L x := by
          rcases hty x with h | ⟨-, h, -⟩ | ⟨h, -⟩
          · rw [hfx] at h; cases h
          · exact h
          · rw [hfx] at h; rcases h with h | h <;> cases h
        rw [htgt, hKL, Var.tgt_self]
      rw [hK]
      exact ⟨rfl, FCalc.id _ _⟩
    · have hv : v j = .pos ∨ v j = .neg := by
        have := hΓ F j
        revert hj this; generalize v j = a; revert a; decide
      have huv : u * v j = .pos ∨ u * v j = .neg := by
        revert hu hv; generalize u = a; generalize v j = b; revert a b; decide
      simp only [hj, ↓reduceIte]
      have ih' := ih j (hEs j) huv
        (fun x => (hty x).step hv (le_varity_app F Es j x))
        (fun x => by
          rw [mul_assoc]
          exact (hc x).mono (Var.mul_le_mul_left' (le_varity_app F Es j x) _))
        (fun A B x => by rcases huv with h | h <;> rw [h] <;> rfl)
        (fun A B x => by rcases huv with h | h <;> rw [h] <;> rfl)
      rcases hv with hv | hv
      · rw [hv, Var.mul_pos] at ih'
        rw [hv]
        exact ih'
      · rw [hv]
        have hs := fun {α : Type} (A B : α) => Var.src_mul_neg (u := u) hu A B
        rw [hv, (hs K L).1, (hs K L).2, (hs Cs Cs').1, (hs Cs Cs').2] at ih'
        exact ih'

/-! ### Taking apart productive expressions -/

/-- If `E` is productive in `x`, an element of `Ẽ(C⃗)` has a single `x`-component. -/
theorem fsem_decomp {n : ℕ} (E : FExp S'.Γ n) (hE : ds.FAllGood T E) {x : Fin n}
    (hp : E.Productive ds.productive x) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    ∀ c₀ ∈ ds.fsem T E Ks Cs, ∃ s ∈ Cs x, c₀ ∈ ds.fsem T E Ks (Function.update Cs x {s}) := by
  induction E with
  | var y =>
    cases hp
    intro c₀ hc₀
    exact ⟨c₀, hc₀, by simp⟩
  | @app k v F Es ih =>
    obtain ⟨hF, hEs⟩ := hE
    obtain ⟨q, hpq, hq, hother⟩ := hp
    intro c₀ hc₀
    rw [fsem_app] at hc₀
    obtain ⟨s', hs', hc₀'⟩ := hF.decomp hpq _ _ c₀ hc₀
    obtain ⟨s, hs, hs'⟩ := ih q (hEs q) hq s' hs'
    refine ⟨s, hs, ?_⟩
    rw [fsem_app]
    refine hF.mono _ _ _ (fun j => ?_) hc₀'
    by_cases hj : j = q
    · subst hj
      have hvq : v j = .pos :=
        productive_sound ds F j hpq
      rw [Function.update_self, hvq]
      exact Set.singleton_subset_iff.2 hs'
    · rw [Function.update_of_ne hj, fsem_congr_sets (Es j) Ks (Cs' := Function.update Cs x {s})
        fun y hy => by
          have : y ≠ x := fun h => hother j hj (h ▸ hy)
          rw [Function.update_of_ne this]]
      exact VarRel.refl _ _

theorem fdestGood_var {m : ℕ} (x : Fin m) : ds.FDestGood T (.var x) x := by
  intro i _ KsR esR c Ks Cs _ c₀ hc₀
  simp only [fsem_var, Function.update_self, Set.mem_singleton_iff] at hc₀ ⊢
  subst hc₀
  have : (FExp.var x : FExp S'.Γ m).subst (closeAt Ks x) = .var 0 := by
    simp [closeAt]
  rw [this]
  exact ⟨c, .var i KsR esR c, rfl⟩

/-- `FDestGood` is preserved by substitution into a productive expression. -/
theorem fdestGood_subst {n m : ℕ} (E : FExp S'.Γ n) (hE : ds.FAllGood T E) {y : Fin n}
    (hp : E.Productive ds.productive y) {Fs : Fin n → FExp S'.Γ m} {x : Fin m}
    (hFp : (Fs y).Productive ds.productive x) (hF : ds.FDestGood T (Fs y) x)
    (hz : ∀ z, z ≠ y → E.Occurs z → ¬ (Fs z).Occurs x) : ds.FDestGood T (E.subst Fs) x := by
  induction E with
  | var y' =>
    cases hp
    exact hF
  | @app k v G Gs ih =>
    obtain ⟨hG, hGs⟩ := hE
    obtain ⟨q, hpq, hq, hother⟩ := hp
    refine hG.dest hpq x _ (hq.subst hFp fun z hzy hzo => hz z hzy ⟨q, hzo⟩)
      (ih q (hGs q) hq fun z hzy hzo => hz z hzy ⟨q, hzo⟩) fun j hj hjo => ?_
    obtain ⟨z, hzj, hzx⟩ := (FExp.occurs_subst (Gs j) Fs x).1 hjo
    by_cases hzy : z = y
    · subst hzy; exact hother j hj hzj
    · exact hz z hzy ⟨j, hzj⟩ hzx

/-- A productive expression satisfies `FDestGood`. -/
theorem fdestGood {m : ℕ} (E : FExp S'.Γ m) (hE : ds.FAllGood T E) {x : Fin m}
    (hp : E.Productive ds.productive x) : ds.FDestGood T E x := by
  have := fdestGood_subst E hE hp (Fs := FExp.var) (x := x) rfl (fdestGood_var x)
    fun z hzy _ h => hzy h
  rwa [FExp.subst_var] at this

end DeclSeq

end CPL
