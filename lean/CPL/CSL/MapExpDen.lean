module

public import CPL.CSL.MapExp
public import CPL.CSL.MixedFunctorLaws
public import CPL.CSL.DenotationSubst

/-!
# The denotation of `E[e⃗]`

`FExp.den_mapE`: in a structure `⟨C, ξ⟩`, the denotation of `E[e₁/X₁, …, eₙ/Xₙ]` is the
mixed variant functor `ξE` applied to the morphisms `(ξe₁)_A, …, (ξeₙ)_A`, each seen as a morphism
of `C^{vᵢ}` for the variance `vᵢ` of `Xᵢ` in `E`. This connects the equations of Section 3.4,
written with `E[e⃗]`, to the functors `ξλ(L, X⃗).Eᵢ` of Prop 3.4.4.

The two sides have types that agree only propositionally, so the statement is a `HEq`.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-! ### Small `HEq` lemmas on `C^v`, one variance at a time -/

namespace VarCat

theorem toC_map_heq (v : Var) (h : 1 ≤ v) (hv : v = .pos) {X Y : VarCat C v} (f : X ⟶ Y) :
    (toC v h).map f ≍ f := by
  subst hv; rfl

theorem ofHom_heq_self (v : Var) (hv : v = .pos ∨ v = .neg) {X Y : C}
    (f : v.src X Y ⟶ v.tgt X Y) (h : v = .fixed → X = Y) : ofHom v f h ≍ f := by
  rcases hv with rfl | rfl <;> rfl

theorem hom_heq_of_fixed (v : Var) (hv : v = .fixed) {X Y X' Y' : VarCat C v} (f : X ⟶ Y)
    (g : X' ⟶ Y') (hX : X = X') (hY : Y = Y') : f ≍ g := by
  subst hv hX hY
  exact heq_of_eq (fixed_hom_ext f g)

theorem embed_map_heq_self (a b : Var) (h : a ≤ b) (hab : a = b) {X Y : VarCat C b}
    (f : X ⟶ Y) : (embed a b h).map f ≍ f := by
  subst hab
  cases a <;> rfl

/-- The image of a morphism of `C^⊤` in `C^±` is an identity. -/
theorem embed_fixed_map_heq (a : Var) (ha : a = .pos ∨ a = .neg) (h : a ≤ .fixed) {X Y : C}
    (f : ofC (C := C) .fixed X ⟶ ofC .fixed Y) : (embed a .fixed h).map f ≍ 𝟙 X := by
  have hXY : X = Y := fixed_eq f
  subst hXY
  rcases ha with rfl | rfl
  · exact heq_of_eq (eqToHom_refl (C := C) X rfl)
  · exact heq_of_eq (eqToHom_refl (C := C) X rfl)

theorem negMap_heq_self (v : Var) (hv : v = .pos ∨ v = .neg) {X Y : VarCat C v} (f : X ⟶ Y) :
    negMap v f ≍ f := by
  rcases hv with rfl | rfl <;> rfl

end VarCat

namespace MixedFunctor

variable {n : ℕ}

theorem argFunctor_map_pos {V : Fin n → Var} (G : MixedFunctor C V) (u : Var) (hu : u = .pos)
    (w : Fin n → Var) (h : ∀ j, u * V j ≤ w j) (h' : V ≤ w) {X Y : ∀ j, VarCat C (w j)}
    (t : X ⟶ Y) : (argFunctor G u w h).map t ≍ G.map ((coerceF V w h').map t) := by
  subst hu; rfl

theorem argFunctor_map_neg {V : Fin n → Var} (G : MixedFunctor C V) (u : Var) (hu : u = .neg)
    (w : Fin n → Var) (h : ∀ j, u * V j ≤ w j) (h' : V ≤ fun j => .neg * w j)
    {X Y : ∀ j, VarCat C (w j)} (t : X ⟶ Y) :
    (argFunctor G u w h).map t ≍
      G.map ((coerceF V (fun j => .neg * w j) h').map (fun j => VarCat.negMap (w j) (t j))) := by
  subst hu; rfl

end MixedFunctor

namespace AExp

variable {S : CSig} {V : Type} {l : ℕ} (ξ : S.Assignment C) {ρ : Ctx S V l} (A : Fin l → C)
  (ω : MorAssignment ξ ρ A)

/-- The denotation does not depend on the typing (types are unique). -/
theorem den_heq {e : AExp S V l} {K L K' L' : FExp S.Γ l} (h : HasType ρ e K L)
    (h' : HasType ρ e K' L') : den ξ A ω e K L h ≍ den ξ A ω e K' L' h' := by
  obtain ⟨rfl, rfl⟩ := h.unique h'
  rfl

/-- The denotation of an identity is an identity. -/
theorem den_id_heq {K K' L : FExp S.Γ l} (h : HasType ρ (.id K') K L) :
    den ξ A ω (.id K') K L h ≍ 𝟙 (K.obj ξ.fn A) := by
  obtain ⟨h₁, h₂⟩ := h.unique (.id K')
  subst h₁ h₂
  exact heq_of_eq (den_id ξ A ω _)

theorem _root_.CPL.eqToHom_comp_comp_eqToHom_heq {a b c d : C} (p : a = b) (f : b ⟶ c)
    (q : c = d) : eqToHom p ≫ f ≫ eqToHom q ≍ f := by
  subst p q; simp

theorem _root_.CPL.id_heq_id {a b : C} (h : a = b) : 𝟙 a ≍ 𝟙 b := by
  subst h; rfl

theorem den_heq_of_eq {e e' : AExp S V l} (he : e = e') {K L K' L' : FExp S.Γ l}
    (h : HasType ρ e K L) (h' : HasType ρ e' K' L') :
    den ξ A ω e K L h ≍ den ξ A ω e' K' L' h' := by
  subst he
  exact den_heq ξ A ω h h'

end AExp

namespace VarCat

/-- The image under `e_{a,⊤}` of a morphism of `C^⊤` between objects coming from `C`. -/
theorem embed_fixed_map_heq' (a b : Var) (ha : a = .pos ∨ a = .neg) (hb : b = .fixed)
    (h : a ≤ b) {x y : C} {X Y : VarCat C b} (hX : X = ofC b x) (hY : Y = ofC b y)
    (f : X ⟶ Y) : (embed a b h).map f ≍ 𝟙 x := by
  subst hb hX hY
  exact embed_fixed_map_heq (C := C) a ha h f

end VarCat

namespace FExp

open MixedFunctor AExp

variable {S : CSig} {V : Type} {n l : ℕ} (ξ : S.Assignment C) {ρ : Ctx S V l} (A : Fin l → C)
  (ω : MorAssignment ξ ρ A)

theorem obj_src (E : FExp S.Γ n) (K L : Fin n → FExp S.Γ l) {u : Var} (hu : u = .pos ∨ u = .neg) :
    (u.src (E.subst K) (E.subst L)).obj ξ.fn A =
      E.obj ξ.fn (fun k => (u.src (K k) (L k)).obj ξ.fn A) := by
  rcases hu with rfl | rfl <;> exact obj_subst _ _ _ _

theorem obj_tgt (E : FExp S.Γ n) (K L : Fin n → FExp S.Γ l) {u : Var} (hu : u = .pos ∨ u = .neg) :
    (u.tgt (E.subst K) (E.subst L)).obj ξ.fn A =
      E.obj ξ.fn (fun k => (u.tgt (K k) (L k)).obj ξ.fn A) := by
  rcases hu with rfl | rfl <;> exact obj_subst _ _ _ _

/-- The denotation of `E[e⃗]` is `ξE` applied to the denotations of the `eᵢ`: if the `i`-th
component of `t` is `(ξeᵢ)_A` whenever `Xᵢ` has variance `±` in `E` (the other components are
determined by their endpoints), then `(ξE[e⃗])_A ≍ ξE(t)`. -/
theorem den_mapE (hΓ : S.Γ.NoFree) (E : FExp S.Γ n) {K L : Fin n → FExp S.Γ l}
    {es : Fin n → AExp S V l} {u : Var} (hu : u = .pos ∨ u = .neg)
    (h : ∀ i, ArgOK ρ u (E.varity i) (es i) (K i) (L i))
    {X Y : ∀ k, VarCat C (E.varity k)}
    (hX : X = fun k => VarCat.ofC _ ((u.src (K k) (L k)).obj ξ.fn A))
    (hY : Y = fun k => VarCat.ofC _ ((u.tgt (K k) (L k)).obj ξ.fn A))
    (t : X ⟶ Y)
    (ht : ∀ k, (E.varity k = .pos ∨ E.varity k = .neg) →
      ∀ hes : HasType ρ (es k) ((u * E.varity k).src (K k) (L k))
        ((u * E.varity k).tgt (K k) (L k)),
        t k ≍ den ξ A ω (es k) _ _ hes) :
    den ξ A ω (E.mapE K es) _ _ (mapE_hasType hΓ E hu h) ≍ (E.interp ξ.fn).map t := by
  induction E generalizing u with
  | var i =>
    have hw : (var i : FExp S.Γ n).varity i = .pos := by simp [varity_var, Var.one_def]
    have hes : HasType ρ (es i) ((u * (var i : FExp S.Γ n).varity i).src (K i) (L i))
        ((u * (var i : FExp S.Γ n).varity i).tgt (K i) (L i)) := by
      rcases h i with hw' | ⟨hw', -⟩ | ⟨-, ht'⟩
      · rw [hw] at hw'; cases hw'
      · rw [hw] at hw'; cases hw'
      · exact ht'
    exact (den_heq ξ A ω _ hes).trans ((ht i (.inl hw) hes).symm.trans
      (VarCat.toC_map_heq _ _ hw (t i)).symm)
  | @app k v F Es ih =>
    -- facts on the variances, as in `mapE_hasType`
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
    have hv : ∀ j, v j ≠ .fixed → v j = .pos ∨ v j = .neg := fun j hj => by
      have := hΓ F j
      revert hj this; generalize v j = a; revert a; decide
    have huv : ∀ j, v j ≠ .fixed → u * v j = .pos ∨ u * v j = .neg := fun j hj => by
      have := hv j hj
      revert hu this; generalize u = a; generalize v j = b; revert a b; decide
    have hle : ∀ j i, v j * (Es j).varity i ≤ (app F Es).varity i := fun j i => by
      simpa only [varity_app, Matrix.of_apply] using
        Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i
    have hargs : ∀ j, v j ≠ .fixed → ∀ i, ArgOK ρ (u * v j) ((Es j).varity i) (es i) (K i) (L i) :=
      fun j hj i => (h i).step (hv j hj) (hle j i)
    -- the typing of `F(…)` used by `den_fn`
    have hs : ∀ j, HasType ρ (if v j = .fixed then .id ((Es j).subst K) else (Es j).mapE K es)
        ((v j).src (u.src ((Es j).subst K) ((Es j).subst L))
          (u.tgt ((Es j).subst K) ((Es j).subst L)))
        ((v j).tgt (u.src ((Es j).subst K) ((Es j).subst L))
          (u.tgt ((Es j).subst K) ((Es j).subst L))) := fun j => by
      by_cases hj : v j = .fixed
      · simp only [hj, ↓reduceIte, hfixed j hj, Var.src_self, Var.tgt_self]
        exact .id _
      · simp only [hj, ↓reduceIte]
        rw [(Var.src_src_tgt_mul hu (hv j hj) _ _).1, (Var.src_src_tgt_mul hu (hv j hj) _ _).2]
        exact mapE_hasType hΓ (Es j) (huv j hj) (hargs j hj)
    have hfix' : ∀ j, v j = .fixed → (if v j = .fixed then .id ((Es j).subst K)
        else (Es j).mapE K es) = AExp.id (u.src ((Es j).subst K) ((Es j).subst L)) := fun j hj => by
      simp only [hj, ↓reduceIte, hfixed j hj, Var.src_self]
    have hT := HasType.fn F _ _ _ hs hfix'
    refine (den_heq ξ A ω _ hT).trans ?_
    rw [den_fn ξ A ω F _ _ _ hs hfix']
    simp only [denFn]
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    subst hX hY
    -- objects
    have hobjX : ∀ j, VarCat.ofC (v j)
        ((u.src ((Es j).subst K) ((Es j).subst L)).obj ξ.fn A) =
        (argFunctor ((Es j).interp ξ.fn) (v j) ((app F Es).varity) fun i =>
          (Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i).trans le_rfl).obj
          (fun k => VarCat.ofC _ ((u.src (K k) (L k)).obj ξ.fn A)) := fun j => by
      exact (congrArg (VarCat.ofC (v j)) (obj_src ξ A _ _ _ hu)).trans
        (argFunctor_obj_ofC _ _ _ _ (fun k => (u.src (K k) (L k)).obj ξ.fn A)).symm
    have hobjY : ∀ j, VarCat.ofC (v j)
        ((u.tgt ((Es j).subst K) ((Es j).subst L)).obj ξ.fn A) =
        (argFunctor ((Es j).interp ξ.fn) (v j) ((app F Es).varity) fun i =>
          (Var.le_vecMul v (Matrix.of fun k => (Es k).varity) j i).trans le_rfl).obj
          (fun k => VarCat.ofC _ ((u.tgt (K k) (L k)).obj ξ.fn A)) := fun j => by
      exact (congrArg (VarCat.ofC (v j)) (obj_tgt ξ A _ _ _ hu)).trans
        (argFunctor_obj_ofC _ _ _ _ (fun k => (u.tgt (K k) (L k)).obj ξ.fn A)).symm
    refine Functor.map_heq_of_heq (ξ.fn F) (funext hobjX) (funext hobjY)
      (pi_hom_heq hobjX hobjY fun j => ?_)
    by_cases hj : v j = .fixed
    · exact VarCat.hom_heq_of_fixed (v j) hj _ _ (hobjX j) (hobjY j)
    have hes : (if v j = .fixed then AExp.id ((Es j).subst K) else (Es j).mapE K es) =
        (Es j).mapE K es := by simp [hj]
    refine HEq.trans (VarCat.ofHom_heq_self (v j) (hv j hj) _ _) ?_
    refine HEq.trans (eqToHom_comp_comp_eqToHom_heq _ _ _) ?_
    refine HEq.trans (den_heq_of_eq ξ A ω hes _
      (mapE_hasType hΓ (Es j) (huv j hj) (hargs j hj))) ?_
    have key1 : ∀ a b : Var, (a = .pos ∨ a = .neg) → (b = .pos ∨ b = .neg) → ¬ a * b ≤ .free := by
      decide
    have key2 : ∀ a b c : Var, (a = .pos ∨ a = .neg) → (b = .pos ∨ b = .neg) →
        (c = .pos ∨ c = .neg) → a * b ≤ c → c = a * b := by decide
    -- the identity case, shared by both variances
    have hidcase : ∀ i (hes' : HasType ρ (es i) ((u * v j * (Es j).varity i).src (K i) (L i))
        ((u * v j * (Es j).varity i).tgt (K i) (L i))), K i = L i → es i = .id (K i) →
        ∀ x, x = (u.src (K i) (L i)).obj ξ.fn A → 𝟙 x ≍ den ξ A ω (es i) _ _ hes' := by
      intro i hes' hK hid x hx
      have hes'' : HasType ρ (.id (K i)) ((u * v j * (Es j).varity i).src (K i) (L i))
          ((u * v j * (Es j).varity i).tgt (K i) (L i)) := hid ▸ hes'
      refine HEq.trans ?_ (den_heq_of_eq ξ A ω hid.symm hes'' hes')
      refine HEq.trans (id_heq_id (C := C) ?_) (den_id_heq ξ A ω hes'').symm
      rw [hx, hK, Var.src_self, Var.src_self]
    rcases hv j hj with hp | hn
    · have hVw : (Es j).varity ≤ (app F Es).varity := fun i => by
        simpa [hp] using hle j i
      refine (ih j (huv j hj) (hargs j hj) ?_ ?_ ((coerceF _ _ hVw).map t) ?_).trans
        (argFunctor_map_pos _ _ hp _ _ hVw t).symm
      · funext i
        change VarCat.embedObj _ _ _ (VarCat.ofC _ _) = _
        rw [VarCat.embedObj_ofC, hp, Var.mul_pos]
      · funext i
        change VarCat.embedObj _ _ _ (VarCat.ofC _ _) = _
        rw [VarCat.embedObj_ofC, hp, Var.mul_pos]
      · intro i hi hes'
        change (VarCat.embed _ _ _).map (t i) ≍ _
        have hle' := hle j i
        rw [hp, Var.pos_mul] at hle'
        rcases h i with hw | ⟨hw, hK, hid⟩ | ⟨hw, ht'⟩
        · exact absurd (hw ▸ hle') (by simpa using key1 .pos _ (.inl rfl) hi)
        · exact (VarCat.embed_fixed_map_heq' _ _ hi hw _ rfl rfl (t i)).trans
            (hidcase i hes' hK hid _ rfl)
        · have hVi : (Es j).varity i = (app F Es).varity i := by
            have := key2 .pos _ _ (.inl rfl) hi hw (by simpa using hle')
            simpa using this.symm
          refine (VarCat.embed_map_heq_self _ _ _ hVi (t i)).trans
            ((ht i hw ht').trans (den_heq ξ A ω _ _))
    · have hVw : (Es j).varity ≤ fun i => .neg * (app F Es).varity i := fun i =>
        Var.le_neg_mul_of_neg_mul_le (by simpa [hn] using hle j i)
      refine (ih j (huv j hj) (hargs j hj) ?_ ?_
        ((coerceF _ _ hVw).map (fun i => VarCat.negMap _ (t i))) ?_).trans
        (argFunctor_map_neg _ _ hn _ _ hVw t).symm
      · funext i
        change VarCat.embedObj _ _ _ (VarCat.negObj _ (VarCat.ofC _ _)) = _
        rw [VarCat.negObj_ofC, VarCat.embedObj_ofC, hn, (Var.src_mul_neg hu _ _).1]
      · funext i
        change VarCat.embedObj _ _ _ (VarCat.negObj _ (VarCat.ofC _ _)) = _
        rw [VarCat.negObj_ofC, VarCat.embedObj_ofC, hn, (Var.src_mul_neg hu _ _).2]
      · intro i hi hes'
        change (VarCat.embed _ _ _).map (VarCat.negMap _ (t i)) ≍ _
        have hle' := hle j i
        rw [hn] at hle'
        rcases h i with hw | ⟨hw, hK, hid⟩ | ⟨hw, ht'⟩
        · exact absurd (hw ▸ hle') (key1 .neg _ (.inr rfl) hi)
        · exact (VarCat.embed_fixed_map_heq' _ _ hi (by rw [hw]; rfl) _
            (VarCat.negObj_ofC _ _) (VarCat.negObj_ofC _ _) _).trans
            (hidcase i hes' hK hid _ (by rw [hK, Var.src_self, Var.tgt_self]))
        · have hVi : (Es j).varity i = .neg * (app F Es).varity i := by
            have := key2 .neg _ _ (.inr rfl) hi hw hle'
            rw [this]
            revert hi; generalize (Es j).varity i = b; revert b; decide
          refine (VarCat.embed_map_heq_self _ _ _ hVi _).trans
            ((VarCat.negMap_heq_self _ hw (t i)).trans ((ht i hw ht').trans (den_heq ξ A ω _ _)))

end FExp

end CPL
