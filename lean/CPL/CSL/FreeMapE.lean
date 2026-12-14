module

public import CPL.CSL.FreeCat
public import CPL.CSL.MapExp

/-!
# `E[e⃗]` in the free category

In the free category of a theory (Section 2.6), `E[e⃗]` (`FExp.mapE`) is a functor in the
arguments `e⃗`:

* `FExp.mapE_rel`: it respects `≡` (congruence);
* `FExp.mapE_id_rel`: `E[I⃗] ≡ I`;
* `FExp.mapE_comp_rel`: `E[e⃗' ∘ e⃗] ≡ E[e⃗'] ∘ E[e⃗]` (in the direction of the variance).

The equations of the CDT theories (Def 3.4.1) are stated with `E[e⃗]`, and these laws are used in
Hagino's computations with them (e.g. Prop 4.1.4).
-/

@[expose] public section

namespace CPL

open AExp FreeCat

theorem Var.neg_mul_src {α : Type*} {v : Var} (hv : v = .pos ∨ v = .neg) (a b : α) :
    (Var.neg * v).src a b = v.src b a ∧ (Var.neg * v).tgt a b = v.tgt b a := by
  rcases hv with rfl | rfl <;> exact ⟨rfl, rfl⟩

namespace AExp

variable {S : CSig} {V : Type} {l : ℕ}

theorem vcomp_neg_mul {v : Var} (hv : v = .pos ∨ v = .neg) (e' e : AExp S V l) :
    AExp.vcomp (Var.neg * v) e' e = AExp.vcomp v e e' := by
  rcases hv with rfl | rfl <;> rfl

theorem vcomp_pos_mul (v : Var) (e' e : AExp S V l) :
    AExp.vcomp (Var.pos * v) e' e = AExp.vcomp v e' e := by
  rw [Var.pos_mul]

end AExp

namespace FreeCat

variable {S : CSig} {Θ : CTheory S}

/-- `e ≡ e'` at some type. Since the type of an expression is unique, this is an equivalence
relation and a congruence without stating the types (`Eqv.trans`, `Eqv.comp`). -/
def Eqv (Θ : CTheory S) (e e' : GExp S) : Prop := ∃ K L, Rel Θ K L e e'

theorem Rel.eqv {K L : GFExp S} {e e' : GExp S} (r : Rel Θ K L e e') : Eqv Θ e e' := ⟨K, L, r⟩

namespace Eqv

theorem refl {e : GExp S} {K L : GFExp S} (h : HasType (Ctx.empty S 0) e K L) : Eqv Θ e e :=
  ⟨K, L, .refl h⟩

theorem symm {e e' : GExp S} (r : Eqv Θ e e') : Eqv Θ e' e :=
  let ⟨K, L, r⟩ := r
  ⟨K, L, r.symm⟩

/-- `≡` at the type of the left-hand side. -/
theorem rel {e e' : GExp S} {K L : GFExp S} (r : Eqv Θ e e')
    (h : HasType (Ctx.empty S 0) e K L) : Rel Θ K L e e' := by
  obtain ⟨K', L', r⟩ := r
  obtain ⟨rfl, rfl⟩ := r.typed.1.unique h
  exact r

/-- `≡` at the type of the right-hand side. -/
theorem rel' {e e' : GExp S} {K L : GFExp S} (r : Eqv Θ e e')
    (h : HasType (Ctx.empty S 0) e' K L) : Rel Θ K L e e' := by
  obtain ⟨K', L', r⟩ := r
  obtain ⟨rfl, rfl⟩ := r.typed.2.unique h
  exact r

theorem trans {e e' e'' : GExp S} (r : Eqv Θ e e') (r' : Eqv Θ e' e'') : Eqv Θ e e'' := by
  obtain ⟨K, L, r⟩ := r
  exact ⟨K, L, r.trans (r'.rel r.typed.2)⟩

theorem typed {e e' : GExp S} (r : Eqv Θ e e') :
    ∃ K L, HasType (Ctx.empty S 0) e K L ∧ HasType (Ctx.empty S 0) e' K L :=
  let ⟨K, L, r⟩ := r
  ⟨K, L, r.typed⟩

theorem comp {a a' b b' : GExp S} (ra : Eqv Θ a a') (rb : Eqv Θ b b') {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.comp a b) K L) : Eqv Θ (.comp a b) (.comp a' b') := by
  obtain ⟨ha, hb⟩ := h.comp_inv
  exact ⟨K, L, .comp (ra.rel ha) (rb.rel hb)⟩

theorem comp_left {a a' b : GExp S} (ra : Eqv Θ a a') {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.comp a b) K L) : Eqv Θ (.comp a b) (.comp a' b) :=
  ra.comp (.refl h.comp_inv.2) h

theorem comp_right {a b b' : GExp S} (rb : Eqv Θ b b') {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.comp a b) K L) : Eqv Θ (.comp a b) (.comp a b') :=
  (Eqv.refl h.comp_inv.1).comp rb h

theorem assoc {a b c : GExp S} {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.comp (.comp a b) c) K L) :
    Eqv Θ (.comp (.comp a b) c) (.comp a (.comp b c)) := by
  obtain ⟨hab, hc⟩ := h.comp_inv
  obtain ⟨ha, hb⟩ := hab.comp_inv
  exact ⟨K, L, .assoc ha hb hc⟩

theorem assoc' {a b c : GExp S} {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.comp a (.comp b c)) K L) :
    Eqv Θ (.comp a (.comp b c)) (.comp (.comp a b) c) := by
  obtain ⟨ha, hbc⟩ := h.comp_inv
  obtain ⟨hb, hc⟩ := hbc.comp_inv
  exact ⟨K, L, (Rel.assoc ha hb hc).symm⟩

theorem id_comp {e : GExp S} {K L : GFExp S} (h : HasType (Ctx.empty S 0) e K L) :
    Eqv Θ (.comp (.id L) e) e :=
  ⟨K, L, .id_comp h⟩

theorem comp_id {e : GExp S} {K L : GFExp S} (h : HasType (Ctx.empty S 0) e K L) :
    Eqv Θ (.comp e (.id K)) e :=
  ⟨K, L, .comp_id h⟩

theorem fac {n m : ℕ} {ψ : S.Fac n m} {Ks : Fin n → GFExp S} {es es' : Fin m → GExp S}
    (r : ∀ k, Eqv Θ (es k) (es' k)) {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.fac ψ Ks es) K L) : Eqv Θ (.fac ψ Ks es) (.fac ψ Ks es') := by
  refine ⟨_, _, Rel.fac ψ Ks fun k => (r k).rel ?_⟩
  cases h with
  | fac _ _ _ hes => exact hes k

/-- If `a ≡ I`, then `a ∘ b ≡ b`. -/
theorem comp_of_id_left {a b : GExp S} {M : GFExp S} (ra : Eqv Θ a (.id M)) {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.comp a b) K L) : Eqv Θ (.comp a b) b := by
  refine (ra.comp_left h).trans (id_comp (K := K) (L := M) ?_)
  obtain ⟨ha, hb⟩ := h.comp_inv
  obtain ⟨K', L', r⟩ := ra
  obtain ⟨h₁, -⟩ := r.typed.1.unique ha
  have hid := r.typed.2
  obtain ⟨rfl, -⟩ := HasType.unique (.id M) hid
  subst h₁
  exact hb

/-- If `b ≡ I`, then `a ∘ b ≡ a`. -/
theorem comp_of_id_right {a b : GExp S} {M : GFExp S} (rb : Eqv Θ b (.id M)) {K L : GFExp S}
    (h : HasType (Ctx.empty S 0) (.comp a b) K L) : Eqv Θ (.comp a b) a := by
  refine (rb.comp_right h).trans (comp_id (K := M) (L := L) ?_)
  obtain ⟨ha, hb⟩ := h.comp_inv
  obtain ⟨K', L', r⟩ := rb
  obtain ⟨-, h₂⟩ := r.typed.1.unique hb
  have hid := r.typed.2
  obtain ⟨-, rfl⟩ := HasType.unique (.id M) hid
  subst h₂
  exact ha

end Eqv

end FreeCat

namespace FExp

variable {S : CSig} {Θ : CTheory S} {n : ℕ}

/-! ### Congruence -/

/-- The hypothesis of `mapE_rel` at one variable of variance `w`, in direction `u`: nothing if
`w = ⊥`; `e ≡ e' : K → K` if `w = ⊤`; `e ≡ e' : K →^{u•w} L` if `w = ±`. -/
def ArgRel (Θ : CTheory S) (u w : Var) (e e' : GExp S) (K L : GFExp S) : Prop :=
  w = .free ∨ (w = .fixed ∧ K = L ∧ Rel Θ K L e e') ∨
    ((w = .pos ∨ w = .neg) ∧ Rel Θ ((u * w).src K L) ((u * w).tgt K L) e e')

theorem ArgRel.step {u v w w' : Var} {e e' : GExp S} {K L : GFExp S}
    (hv : v = .pos ∨ v = .neg) (hle : v * w' ≤ w) (h : ArgRel Θ u w e e' K L) :
    ArgRel Θ (u * v) w' e e' K L := by
  rcases h with hw | ⟨hw, hK, hr⟩ | ⟨hw, hr⟩
  · subst hw
    left
    revert hv hle; generalize v = a; generalize w' = b; revert a b; decide
  · subst hw hK
    by_cases hf : w' = .free
    · exact .inl hf
    by_cases hx : w' = .fixed
    · exact .inr (.inl ⟨hx, rfl, hr⟩)
    · refine .inr (.inr ⟨?_, ?_⟩)
      · revert hf hx; generalize w' = b; revert b; decide
      · rw [Var.src_self, Var.tgt_self]; exact hr
  · by_cases hf : w' = .free
    · exact .inl hf
    have hw' : (w' = .pos ∨ w' = .neg) ∧ v * w' = w := by
      revert hv hle hw hf; generalize v = a; generalize w' = b; generalize w = c
      revert a b c; decide
    refine .inr (.inr ⟨hw'.1, ?_⟩)
    rw [mul_assoc, hw'.2]
    exact hr

/-- Below an argument of fixed variance, every variable that occurs has fixed variance. -/
theorem varity_fixed_of_le {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v)
    (Es : Fin k → FExp S.Γ n) {j : Fin k} (hj : v j = .fixed) {i : Fin n}
    (hi : (Es j).varity i ≠ .free) : (app F Es).varity i = .fixed := by
  have hle : v j * (Es j).varity i ≤ (app F Es).varity i :=
    Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i
  rw [hj] at hle
  revert hle hi
  generalize (Es j).varity i = b; generalize (app F Es).varity i = c
  revert b c; decide

theorem le_varity_app {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) (Es : Fin k → FExp S.Γ n)
    (j : Fin k) (i : Fin n) : v j * (Es j).varity i ≤ (app F Es).varity i :=
  Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i

theorem src_tgt_app {u : Var} (hu : u = .pos ∨ u = .neg) {k : ℕ} {v : Fin k → Var}
    (F : S.Γ.Sym k v) (A B : Fin k → GFExp S) :
    u.src (app F A) (app F B) = app F (fun j => u.src (A j) (B j)) ∧
      u.tgt (app F A) (app F B) = app F (fun j => u.tgt (A j) (B j)) := by
  rcases hu with rfl | rfl <;> exact ⟨rfl, rfl⟩

theorem ne_fixed_pos_neg (hΓ : S.Γ.NoFree) {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v)
    {j : Fin k} (hj : ¬ v j = .fixed) : v j = .pos ∨ v j = .neg := by
  have := hΓ F j
  revert hj this; generalize v j = a; revert a; decide

theorem mul_pos_neg {u v : Var} (hu : u = .pos ∨ u = .neg) (hv : v = .pos ∨ v = .neg) :
    u * v = .pos ∨ u * v = .neg := by
  rcases hu with rfl | rfl <;> rcases hv with rfl | rfl <;> decide

/-- `E[e⃗]` respects `≡`. -/
theorem mapE_rel (hΓ : S.Γ.NoFree) (E : FExp S.Γ n) {K L : Fin n → GFExp S}
    {es es' : Fin n → GExp S} {u : Var} (hu : u = .pos ∨ u = .neg)
    (h : ∀ i, ArgRel Θ u (E.varity i) (es i) (es' i) (K i) (L i)) :
    Rel Θ (u.src (E.subst K) (E.subst L)) (u.tgt (E.subst K) (E.subst L))
      (E.mapE K es) (E.mapE K es') := by
  induction E generalizing u with
  | var i =>
    rcases h i with hw | ⟨hw, -⟩ | ⟨-, hr⟩
    · simp [varity_var] at hw
    · simp [varity_var] at hw
    · simp only [varity_var, Pi.single_eq_same, mul_one] at hr
      exact hr
  | @app k v F Es ih =>
    have hfixed : ∀ j, v j = .fixed → (Es j).subst K = (Es j).subst L := fun j hj =>
      subst_congr_of_varity hΓ (Es j) fun i hi => by
        have hc := varity_fixed_of_le F Es hj hi
        rcases h i with hw | ⟨-, hK, -⟩ | ⟨hw, -⟩
        · rw [hc] at hw; cases hw
        · exact hK
        · rw [hc] at hw; rcases hw with hw | hw <;> cases hw
    simp only [subst_app, mapE]
    rw [(src_tgt_app hu F _ _).1, (src_tgt_app hu F _ _).2]
    refine .fn F (fun j => ?_) (fun j hj => ?_) (fun j hj => ?_)
    · by_cases hj : v j = .fixed
      · simp only [hj, ↓reduceIte, hfixed j hj, Var.src_self, Var.tgt_self]
        exact .refl (.id _)
      · simp only [hj, ↓reduceIte]
        have hv := ne_fixed_pos_neg hΓ F hj
        rw [(Var.src_src_tgt_mul hu hv _ _).1, (Var.src_src_tgt_mul hu hv _ _).2]
        exact ih j (mul_pos_neg hu hv) fun i => (h i).step hv (le_varity_app F Es j i)
    · simp only [hj, ↓reduceIte, hfixed j hj, Var.src_self]
    · simp only [hj, ↓reduceIte, hfixed j hj, Var.src_self]

/-- `E[I⃗] ≡ I`. -/
theorem mapE_id_rel (E : FExp S.Γ n) (K : Fin n → GFExp S) :
    Rel Θ (E.subst K) (E.subst K) (E.mapE K fun i => .id (K i)) (.id (E.subst K)) := by
  induction E with
  | var i => exact .refl (.id _)
  | @app k v F Es ih =>
    simp only [subst_app, mapE]
    refine .trans (.fn F (Ks := fun j => (Es j).subst K) (Ls := fun j => (Es j).subst K)
      (es' := fun j => .id ((Es j).subst K)) (fun j => ?_) (fun j hj => ?_) (fun _ _ => rfl))
      (.fn_id F _)
    · rw [Var.src_self, Var.tgt_self]
      by_cases hj : v j = .fixed
      · simp only [hj, ↓reduceIte]
        exact .refl (.id _)
      · simp only [hj, ↓reduceIte]
        exact ih j
    · simp only [hj, ↓reduceIte]

/-! ### Composition -/

/-- The hypothesis of `mapE_comp_rel` at one variable of variance `w`, in direction `u`: nothing
if `w = ⊥`; identities if `w = ⊤`; `e : K →^{u•w} L`, `e' : L →^{u•w} M` and `e'' ≡ e' ∘ e` (in
`C^{u•w}`) if `w = ±`. -/
def ArgComp (Θ : CTheory S) (u w : Var) (e e' e'' : GExp S) (K L M : GFExp S) : Prop :=
  w = .free ∨ (w = .fixed ∧ K = L ∧ L = M ∧ e = .id K ∧ e' = .id K ∧ e'' = .id K) ∨
    ((w = .pos ∨ w = .neg) ∧ HasType (Ctx.empty S 0) e ((u * w).src K L) ((u * w).tgt K L) ∧
      HasType (Ctx.empty S 0) e' ((u * w).src L M) ((u * w).tgt L M) ∧
      Rel Θ ((u * w).src K M) ((u * w).tgt K M) e'' (AExp.vcomp (u * w) e' e))

theorem ArgComp.left {u w : Var} {e e' e'' : GExp S} {K L M : GFExp S}
    (h : ArgComp Θ u w e e' e'' K L M) : ArgOK (Ctx.empty S 0) u w e K L := by
  rcases h with hw | ⟨hw, hK, -, he, -⟩ | ⟨hw, ht, -⟩
  · exact .inl hw
  · exact .inr (.inl ⟨hw, hK, he⟩)
  · exact .inr (.inr ⟨hw, ht⟩)

theorem ArgComp.right {u w : Var} {e e' e'' : GExp S} {K L M : GFExp S}
    (h : ArgComp Θ u w e e' e'' K L M) : ArgOK (Ctx.empty S 0) u w e' L M := by
  rcases h with hw | ⟨hw, hK, hL, -, he', -⟩ | ⟨hw, -, ht', -⟩
  · exact .inl hw
  · subst hK; exact .inr (.inl ⟨hw, hL, he'⟩)
  · exact .inr (.inr ⟨hw, ht'⟩)

theorem vcomp_id_rel {x : Var} (hx : x = .pos ∨ x = .neg) (K : GFExp S) :
    Rel Θ K K (.id K) (AExp.vcomp x (.id K) (.id K)) := by
  rcases hx with rfl | rfl <;> exact .symm (.id_comp (.id K))

theorem ArgComp.id {u w : Var} (hu : u = .pos ∨ u = .neg) (K : GFExp S) :
    ArgComp Θ u w (.id K) (.id K) (.id K) K K K := by
  by_cases hf : w = .free
  · exact .inl hf
  by_cases hx : w = .fixed
  · exact .inr (.inl ⟨hx, rfl, rfl, rfl, rfl, rfl⟩)
  have hw : w = .pos ∨ w = .neg := by
    revert hf hx; generalize w = b; revert b; decide
  refine .inr (.inr ⟨hw, ?_, ?_, ?_⟩) <;> rw [Var.src_self, Var.tgt_self]
  · exact .id K
  · exact .id K
  · exact vcomp_id_rel (mul_pos_neg hu hw) K

theorem ArgComp.step {u v w w' : Var} (hu : u = .pos ∨ u = .neg) {e e' e'' : GExp S}
    {K L M : GFExp S} (hv : v = .pos ∨ v = .neg) (hle : v * w' ≤ w)
    (h : ArgComp Θ u w e e' e'' K L M) : ArgComp Θ (u * v) w' e e' e'' K L M := by
  rcases h with hw | ⟨hw, hK, hL, he, he', he''⟩ | ⟨hw, ht, ht', hr⟩
  · subst hw
    left
    revert hv hle; generalize v = a; generalize w' = b; revert a b; decide
  · subst hw hK hL he he' he''
    by_cases hf : w' = .free
    · exact .inl hf
    by_cases hx : w' = .fixed
    · exact .inr (.inl ⟨hx, rfl, rfl, rfl, rfl, rfl⟩)
    · have hw' : w' = .pos ∨ w' = .neg := by
        revert hf hx; generalize w' = b; revert b; decide
      refine .inr (.inr ⟨hw', ?_, ?_, ?_⟩)
      · rw [Var.src_self, Var.tgt_self]; exact .id _
      · rw [Var.src_self, Var.tgt_self]; exact .id _
      · rw [Var.src_self, Var.tgt_self]
        exact vcomp_id_rel (mul_pos_neg (mul_pos_neg hu hv) hw') _
  · by_cases hf : w' = .free
    · exact .inl hf
    have hw' : (w' = .pos ∨ w' = .neg) ∧ v * w' = w := by
      revert hv hle hw hf; generalize v = a; generalize w' = b; generalize w = c
      revert a b c; decide
    refine .inr (.inr ⟨hw'.1, ?_⟩)
    rw [mul_assoc, hw'.2]
    exact ⟨ht, ht', hr⟩

/-- `E[e⃗'' ] ≡ E[e⃗'] ∘ E[e⃗]` (in direction `u`) when `e''ᵢ ≡ e'ᵢ ∘ eᵢ`. -/
theorem mapE_comp_rel (hΓ : S.Γ.NoFree) (E : FExp S.Γ n) {K L M : Fin n → GFExp S}
    {es es' es'' : Fin n → GExp S} {u : Var} (hu : u = .pos ∨ u = .neg)
    (h : ∀ i, ArgComp Θ u (E.varity i) (es i) (es' i) (es'' i) (K i) (L i) (M i)) :
    Rel Θ (u.src (E.subst K) (E.subst M)) (u.tgt (E.subst K) (E.subst M))
      (E.mapE K es'') (AExp.vcomp u (E.mapE L es') (E.mapE K es)) := by
  induction E generalizing u with
  | var i =>
    rcases h i with hw | ⟨hw, -⟩ | ⟨-, -, -, hr⟩
    · simp [varity_var] at hw
    · simp [varity_var] at hw
    · simp only [varity_var, Pi.single_eq_same, mul_one] at hr
      exact hr
  | @app k v F Es ih =>
    have hc : ∀ j, v j = .fixed → ∀ i, (Es j).varity i ≠ .free → K i = L i ∧ L i = M i :=
      fun j hj i hi => by
        have hc := varity_fixed_of_le F Es hj hi
        rcases h i with hw | ⟨-, hK, hL, -⟩ | ⟨hw, -⟩
        · rw [hc] at hw; cases hw
        · exact ⟨hK, hL⟩
        · rw [hc] at hw; rcases hw with hw | hw <;> cases hw
    have hKL : ∀ j, v j = .fixed → (Es j).subst K = (Es j).subst L := fun j hj =>
      subst_congr_of_varity hΓ (Es j) fun i hi => (hc j hj i hi).1
    have hLM : ∀ j, v j = .fixed → (Es j).subst L = (Es j).subst M := fun j hj =>
      subst_congr_of_varity hΓ (Es j) fun i hi => (hc j hj i hi).2
    -- the typings of the arguments
    have ty : ∀ j, ¬ v j = .fixed →
        HasType (Ctx.empty S 0) ((Es j).mapE K es) ((u * v j).src ((Es j).subst K) ((Es j).subst L))
          ((u * v j).tgt ((Es j).subst K) ((Es j).subst L)) ∧
        HasType (Ctx.empty S 0) ((Es j).mapE L es')
          ((u * v j).src ((Es j).subst L) ((Es j).subst M))
          ((u * v j).tgt ((Es j).subst L) ((Es j).subst M)) := fun j hj => by
      have hv := ne_fixed_pos_neg hΓ F hj
      exact ⟨mapE_hasType hΓ (Es j) (mul_pos_neg hu hv)
          fun i => ((h i).step hu hv (le_varity_app F Es j i)).left,
        mapE_hasType hΓ (Es j) (mul_pos_neg hu hv)
          fun i => ((h i).step hu hv (le_varity_app F Es j i)).right⟩
    have ihj : ∀ j, ¬ v j = .fixed →
        Rel Θ ((u * v j).src ((Es j).subst K) ((Es j).subst M))
          ((u * v j).tgt ((Es j).subst K) ((Es j).subst M))
          ((Es j).mapE K es'') (AExp.vcomp (u * v j) ((Es j).mapE L es') ((Es j).mapE K es)) :=
      fun j hj => ih j (mul_pos_neg hu (ne_fixed_pos_neg hΓ F hj))
        fun i => (h i).step hu (ne_fixed_pos_neg hΓ F hj) (le_varity_app F Es j i)
    simp only [subst_app, mapE]
    rcases hu with rfl | rfl <;> dsimp only [Var.src, Var.tgt]
    · refine .trans (.fn F (fun j => ?_) (fun j hj => ?_) (fun j hj => ?_))
        (.symm (.fn_comp F (Ks := fun j => (Es j).subst K) (Ls := fun j => (Es j).subst L)
          (Ms := fun j => (Es j).subst M) (fun j => ?_) (fun j hj => ?_) (fun j => ?_)
          (fun j hj => ?_)))
      · by_cases hj : v j = .fixed
        · simp only [hj, ↓reduceIte, AExp.vcomp, ← hKL j hj, ← hLM j hj, Var.src_self,
            Var.tgt_self]
          exact .refl (.id _)
        · simp only [hj, ↓reduceIte]
          simpa only [Var.pos_mul, Var.src_self] using ihj j hj
      · simp only [hj, ↓reduceIte]
      · simp only [hj, ↓reduceIte, AExp.vcomp]
      · by_cases hj : v j = .fixed
        · simp only [hj, ↓reduceIte, ← hKL j hj, Var.src_self, Var.tgt_self]
          exact .id _
        · simp only [hj, ↓reduceIte]
          simpa only [Var.pos_mul] using (ty j hj).1
      · simp only [hj, ↓reduceIte]
      · by_cases hj : v j = .fixed
        · simp only [hj, ↓reduceIte, ← hLM j hj, Var.src_self, Var.tgt_self]
          exact .id _
        · simp only [hj, ↓reduceIte]
          simpa only [Var.pos_mul] using (ty j hj).2
      · simp only [hj, ↓reduceIte, hLM j hj]
    · refine .trans (.fn F (fun j => ?_) (fun j hj => ?_) (fun j hj => ?_))
        (.symm (.fn_comp F (Ks := fun j => (Es j).subst M) (Ls := fun j => (Es j).subst L)
          (Ms := fun j => (Es j).subst K) (fun j => ?_) (fun j hj => ?_) (fun j => ?_)
          (fun j hj => ?_)))
      · by_cases hj : v j = .fixed
        · simp only [hj, ↓reduceIte, AExp.vcomp, ← hKL j hj, ← hLM j hj, Var.src_self,
            Var.tgt_self]
          exact .refl (.id _)
        · simp only [hj, ↓reduceIte]
          have hv := ne_fixed_pos_neg hΓ F hj
          have := ihj j hj
          rw [(Var.neg_mul_src hv _ _).1, (Var.neg_mul_src hv _ _).2,
            AExp.vcomp_neg_mul hv] at this
          exact this
      · simp only [hj, ↓reduceIte, ← hKL j hj, ← hLM j hj]
      · simp only [hj, ↓reduceIte, AExp.vcomp, hLM j hj]
      · by_cases hj : v j = .fixed
        · simp only [hj, ↓reduceIte, ← hLM j hj, Var.src_self, Var.tgt_self]
          exact .id _
        · simp only [hj, ↓reduceIte]
          have hv := ne_fixed_pos_neg hΓ F hj
          have := (ty j hj).2
          rw [(Var.neg_mul_src hv _ _).1, (Var.neg_mul_src hv _ _).2] at this
          exact this
      · simp only [hj, ↓reduceIte, ← hLM j hj]
      · by_cases hj : v j = .fixed
        · simp only [hj, ↓reduceIte, ← hKL j hj, Var.src_self, Var.tgt_self]
          exact .id _
        · simp only [hj, ↓reduceIte]
          have hv := ne_fixed_pos_neg hΓ F hj
          have := (ty j hj).1
          rw [(Var.neg_mul_src hv _ _).1, (Var.neg_mul_src hv _ _).2] at this
          exact this
      · simp only [hj, ↓reduceIte, ← hKL j hj]

end FExp

end CPL
