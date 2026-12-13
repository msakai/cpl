module

public import CPL.CDT.SemanticsInitial

/-!
# The semantics of a CDT declaration in a model (Hagino, Prop 3.4.4)

Let `⟨C, ξ⟩` be a structure of the signature extended by a declaration `D` that satisfies the
equations of `D` (Def 3.4.1). Then the declared functor is `Left[F⃗, G⃗]` (resp. `Right[F⃗, G⃗]`)
as a functor `P → C` (`DeclSem.leftFunctor_eq`, `DeclSem.rightFunctor_eq`), for the families of
initial (final) dialgebras `DeclSem.leftAt`, `DeclSem.rightAt` of `SemanticsInitial.lean`. The
action on morphisms comes from `LFEQ` (`RFEQ`): `ξψ(Eᵢ'[I, h⃗] ∘ αᵢ ∘ Eᵢ[I, h⃗])` denotes the
mediating morphism that defines `Left(f⃗)` in Prop 3.1.4.
-/

@[expose] public section

namespace CPL

open CategoryTheory Opposite FExp AExp
open scoped CategoryTheory.Prod

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

namespace DeclSem

variable {S : CSig} {D : Decl S.Γ} (hS : S.Γ.NoFree) (hD : D.Valid)
  (ξ : (S.extend D).Assignment C)

/-! ## The functorial part (`LFEQ`, `RFEQ`) -/

section Functorial

/-- The objects `A₁, …, Aₙ, B₁, …, Bₙ` of `LFEQ`/`RFEQ`. -/
abbrev objsAB (a b : Fin D.n → C) : Fin (D.n + D.n) → C := Fin.append a b

theorem objA_obj (a b : Fin D.n → C) (j : Fin D.n) :
    (DeclEq.objA S D j).obj ξ.fn (objsAB a b) = a j := by
  rw [obj_var]
  exact Fin.append_left a b j

theorem objB_obj (a b : Fin D.n → C) (j : Fin D.n) (h : D.extVar j = .fixed → a j = b j) :
    (DeclEq.objB S D j).obj ξ.fn (objsAB a b) = b j := by
  by_cases hj : D.extVar j = .fixed
  · simp only [DeclEq.objB, hj, ↓reduceIte]
    rw [objA_obj, h hj]
  · simp only [DeclEq.objB, hj, ↓reduceIte]
    rw [obj_var]
    exact Fin.append_right a b j

theorem fixed_eq_of {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (j : Fin D.n) :
    D.extVar j = .fixed → a j = b j := fun hj => VarCat.eq_of_hom_fixed _ hj (f j)

/-- The morphism variable assignment `hⱼ ↦ fⱼ` at `A⃗, B⃗`. -/
def omegaH {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) :
    MorAssignment ξ (DeclEq.ρ₂ S D) (objsAB a b) := fun j =>
  eqToHom ((Var.src_map (FExp.obj ξ.fn · (objsAB a b)) _ _ _).trans (by
      rw [objA_obj, objB_obj ξ a b j (fixed_eq_of f j)])) ≫
    VarCat.toHom' (D.extVar j) (D.extVar_ne_free j) (f j) ≫
    eqToHom (((Var.tgt_map (FExp.obj ξ.fn · (objsAB a b)) _ _ _).trans (by
      rw [objA_obj, objB_obj ξ a b j (fixed_eq_of f j)])).symm)

theorem den_hArg_heq {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (j : Fin D.n)
    (hj : D.extVar j ≠ .fixed) {K L : FExp (S.extend D).Γ (D.n + D.n)}
    (h : HasType (DeclEq.ρ₂ S D) (DeclEq.hArg S D j) K L) :
    den ξ _ (omegaH ξ f) (DeclEq.hArg S D j) K L h ≍ f j := by
  have he : DeclEq.hArg S D j = .var j := by simp [DeclEq.hArg, hj]
  refine (den_heq_of_eq ξ _ _ he h (HasType.var (ρ := DeclEq.ρ₂ S D) j)).trans ?_
  rw [den_var]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine VarCat.toHom'_heq _ _ ?_ _
  have := D.extVar_ne_free j
  revert hj this; generalize D.extVar j = v; revert v; decide

/-- `(ξL(h₁, …, hₙ))_{A⃗, B⃗} = ξL(f⃗)` under `hⱼ ↦ fⱼ`. -/
theorem den_fnH_heq {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) :
    den ξ _ (omegaH ξ f) (DeclEq.fnH S D) _ _ (DeclEq.fnH_hasType S D) ≍
      (ξ.fn (S.newSym D)).map f := by
  have hfix : ∀ j, D.extVar j = .fixed → DeclEq.hArg S D j = .id (DeclEq.objA S D j) :=
    fun j hj => by simp [DeclEq.hArg, hj]
  refine (den_heq ξ _ _ _ (HasType.fn (S.newSym D) _ _ _ (DeclEq.hArg_hasType S D) hfix)).trans ?_
  rw [den_fn ξ _ _ _ _ _ _ (DeclEq.hArg_hasType S D) hfix]
  simp only [denFn]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  have hX : ∀ j, VarCat.ofC (D.extVar j) ((DeclEq.objA S D j).obj ξ.fn (objsAB a b)) =
      ofCs a j := fun j => by rw [objA_obj]
  have hY : ∀ j, VarCat.ofC (D.extVar j) ((DeclEq.objB S D j).obj ξ.fn (objsAB a b)) =
      ofCs b j := fun j => by rw [objB_obj ξ a b j (fixed_eq_of f j)]
  refine Functor.map_heq_of_heq _ (funext hX) (funext hY) (pi_hom_heq hX hY fun j => ?_)
  by_cases hj : D.extVar j = .fixed
  · exact VarCat.hom_heq_of_fixed _ hj _ _ (hX j) (hY j)
  · have hv : D.extVar j = .pos ∨ D.extVar j = .neg := by
      have := D.extVar_ne_free j
      revert hj this; generalize D.extVar j = v; revert v; decide
    exact (VarCat.ofHom_heq_self _ hv _ _).trans ((eqToHom_comp_comp_eqToHom_heq _ _ _).trans
      (den_hArg_heq ξ f j hj _))

theorem KA_obj (left : Bool) (a b : Fin D.n → C) (h : ∀ j, D.extVar j = .fixed → a j = b j)
    (k : Fin (D.n + 1)) :
    (DeclEq.KA S D left k).obj ξ.fn (objsAB a b) =
      (Fin.cons (Lobj ξ (if left then b else a)) a : Fin (D.n + 1) → C) k := by
  refine Fin.cases ?_ (fun j => ?_) k
  · change (FExp.app (S.newSym D) _).obj ξ.fn _ = _
    rw [obj_app]
    congr 1
    funext j
    cases left
    · simp only [Bool.false_eq_true, ↓reduceIte]
      rw [objA_obj]
    · simp only [↓reduceIte]
      rw [objB_obj ξ a b j (h j)]
  · exact objA_obj ξ a b j

theorem KB_obj (left : Bool) (a b : Fin D.n → C) (h : ∀ j, D.extVar j = .fixed → a j = b j)
    (k : Fin (D.n + 1)) :
    (DeclEq.KB S D left k).obj ξ.fn (objsAB a b) =
      (Fin.cons (Lobj ξ (if left then b else a)) b : Fin (D.n + 1) → C) k := by
  refine Fin.cases ?_ (fun j => ?_) k
  · exact KA_obj ξ left a b h 0
  · exact objB_obj ξ a b j (h j)

include hS in
/-- The denotation of `F[I/L, h⃗/X⃗]` under `hⱼ ↦ fⱼ` is `ξF(I, f⃗)`, computed through any
argument functor `Φ` with the right objects and morphisms. -/
theorem den_mapH_heq (left : Bool) (Fx : FExp (S.extend D).Γ (D.n + 1)) {u : Var}
    (hu : u = .pos ∨ u = .neg) (hFu : ∀ j, u * Fx.varity j.succ ≤ D.var j)
    {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b)
    {Q : Type*} [Category Q] (Φ : C × Q ⥤ ∀ k, VarCat C (Fx.varity k)) {q q' : Q} (φ : q ⟶ q')
    (hΦX : Φ.obj (Lobj ξ (if left then b else a), q) =
      fun k => VarCat.ofC _ ((u.src (DeclEq.KA S D left k) (DeclEq.KB S D left k)).obj ξ.fn
        (objsAB a b)))
    (hΦY : Φ.obj (Lobj ξ (if left then b else a), q') =
      fun k => VarCat.ofC _ ((u.tgt (DeclEq.KA S D left k) (DeclEq.KB S D left k)).obj ξ.fn
        (objsAB a b)))
    (hΦ₀ : Fx.varity 0 = .pos ∨ Fx.varity 0 = .neg →
      Φ.map (𝟙 (Lobj ξ (if left then b else a)) ×ₘ φ) 0 ≍ 𝟙 (Lobj ξ (if left then b else a)))
    (hΦfix : ∀ j, D.extVar j = .fixed → (Fx.varity j.succ = .pos ∨ Fx.varity j.succ = .neg) →
      Φ.map (𝟙 (Lobj ξ (if left then b else a)) ×ₘ φ) j.succ ≍ 𝟙 (a j))
    (hΦs : ∀ j, D.extVar j ≠ .fixed → (Fx.varity j.succ = .pos ∨ Fx.varity j.succ = .neg) →
      Φ.map (𝟙 (Lobj ξ (if left then b else a)) ×ₘ φ) j.succ ≍ f j) :
    den ξ _ (omegaH ξ f) (DeclEq.mapH S D left Fx) _ _ (DeclEq.mapH_hasType hS left Fx hu hFu) ≍
      (Fx.interp ξ.fn).map (Φ.map (𝟙 (Lobj ξ (if left then b else a)) ×ₘ φ)) := by
  have harg : ∀ i, ArgOK (DeclEq.ρ₂ S D) u (Fx.varity i) (DeclEq.argsH S D left i)
      (DeclEq.KA S D left i) (DeclEq.KB S D left i) := fun i =>
    Fin.cases (ArgOK.id _ _ _) (fun j => DeclEq.hArg_argOK S D hu j (hFu j)) i
  refine (den_heq ξ _ _ _ (mapE_hasType (D.extΓ_noFree hS) Fx hu harg)).trans ?_
  refine den_mapE ξ _ _ (D.extΓ_noFree hS) Fx hu harg hΦX hΦY _ ?_
  intro k hk hes
  refine Fin.cases (motive := fun k => ∀ (hk : Fx.varity k = .pos ∨ Fx.varity k = .neg)
    (hes : HasType (DeclEq.ρ₂ S D) (DeclEq.argsH S D left k)
      ((u * Fx.varity k).src (DeclEq.KA S D left k) (DeclEq.KB S D left k))
      ((u * Fx.varity k).tgt (DeclEq.KA S D left k) (DeclEq.KB S D left k))),
    Φ.map (𝟙 (Lobj ξ (if left then b else a)) ×ₘ φ) k ≍
      den ξ _ (omegaH ξ f) (DeclEq.argsH S D left k) _ _ hes) ?_ ?_ k hk hes
  · intro hk hes
    refine (hΦ₀ hk).trans (HEq.trans ?_ (den_id_heq ξ _ _ hes).symm)
    exact id_heq_id ((congrArg (FExp.obj ξ.fn · (objsAB a b))
      (Var.src_self (u * Fx.varity 0) (DeclEq.objX S D left))).trans
        (KA_obj ξ left a b (fun j => fixed_eq_of f j) 0)).symm
  · intro j hk hes
    by_cases hj : D.extVar j = .fixed
    · have he : DeclEq.argsH S D left j.succ = .id (DeclEq.objA S D j) := by
        simp [DeclEq.argsH, DeclEq.hArg, hj]
      have hB : DeclEq.objB S D j = DeclEq.objA S D j := by simp [DeclEq.objB, hj]
      have hes' : HasType (DeclEq.ρ₂ S D) (.id (DeclEq.objA S D j))
          ((u * Fx.varity j.succ).src (DeclEq.objA S D j) (DeclEq.objB S D j))
          ((u * Fx.varity j.succ).tgt (DeclEq.objA S D j) (DeclEq.objB S D j)) := he ▸ hes
      refine (hΦfix j hj hk).trans (HEq.trans ?_ ((den_heq_of_eq ξ _ _ he hes hes').trans
        (den_id_heq ξ _ _ hes')).symm)
      refine id_heq_id ?_
      rw [hB, Var.src_self, objA_obj]
    · exact (hΦs j hj hk).trans (den_hArg_heq ξ f j hj hes).symm

end Functorial

section LeftFunctor

variable (hl : D.side = .left)

/-- The dialgebra `⟨ξL(B⃗), F⃗(I, f⃗) ∘ η_B ∘ G⃗(I, f⃗)⟩` at `A⃗` used to define `Left(f⃗)`
(Prop 3.1.4); it is `LeftAt.pull` of `⟨ξL(B⃗), η_B⟩`. -/
abbrev leftPull {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) :
    LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a) :=
  ⟨Lobj ξ b, (leftF ξ hl hD).map (𝟙 _ ×ₘ f) ≫ leftEta hD ξ hl b ≫
    (leftG ξ hl hD).map (𝟙 _ ×ₘ f.op)⟩

theorem den_alphaB_heq {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (left : Bool)
    (i : Fin D.m) {K L : FExp (S.extend D).Γ (D.n + D.n)}
    (h : HasType (DeclEq.ρ₂ S D) (.nt (S.newNT D i)
      (if left then DeclEq.objB S D else DeclEq.objA S D)) K L) :
    den ξ _ (omegaH ξ f) (.nt (S.newNT D i)
      (if left then DeclEq.objB S D else DeclEq.objA S D)) K L h ≍
      ξ.nt (S.newNT D i) (if left then b else a) := by
  refine (den_heq ξ _ _ h (HasType.nt (S.newNT D i) _)).trans ?_
  rw [den_nt]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine CSig.Assignment.nt_heq ξ _ (funext fun j => ?_)
  cases left
  · exact objA_obj ξ a b j
  · exact objB_obj ξ a b j (fixed_eq_of f j)

include hS in
/-- The right-hand side of `LFEQ` denotes the mediating morphism out of `⟨ξL(A⃗), η_A⟩` into
the dialgebra defining `Left(f⃗)`. -/
theorem den_psiH_left {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) :
    den ξ _ (omegaH ξ f) (DeclEq.psiH S D true) _ _
      (DeclEq.psiH_hasType hS true (by simpa using hl)) ≍
      leftDesc hD ξ hl a (leftPull hD ξ hl f) := by
  have hside : D.side = if true then .left else .right := by simpa using hl
  have hfx := fun j => fixed_eq_of (D := D) f j
  refine (den_heq ξ _ _ _ (HasType.fac (S.newFac D) _ _
    (DeclEq.fArg_hasType hS true hside))).trans ?_
  rw [den_fac ξ _ _ _ _ _ (DeclEq.fArg_hasType hS true hside)]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  refine CSig.Assignment.fac_heq ξ (S.newFac D) (funext fun k => KA_obj ξ true a b hfx k)
    fun i => ?_
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  -- the three factors
  have hFu : ∀ j, Var.pos * (DeclEq.E S D i).varity j.succ ≤ D.var j := fun j => by
    rw [DeclEq.varity_E, Var.pos_mul]; exact (D.le_var_left hl i j).1
  have hGu : ∀ j, Var.neg * (DeclEq.E' S D i).varity j.succ ≤ D.var j := fun j => by
    rw [DeclEq.varity_E']; exact (D.le_var_left hl i j).2
  have hE := DeclEq.mapH_hasType hS true (DeclEq.E S D i) (.inl rfl) hFu
  have hE' := DeclEq.mapH_hasType hS true (DeclEq.E' S D i) (.inr rfl) hGu
  have hα := HasType.nt (ρ := DeclEq.ρ₂ S D) (S.newNT D i)
    (if true then DeclEq.objB S D else DeclEq.objA S D)
  have e₁ := DeclEq.subst_KB_eq (S := S) (D := D) true (D.dom i)
  have e₂ := DeclEq.subst_KB_eq (S := S) (D := D) true (D.cod i)
  simp only [↓reduceIte] at e₁ e₂
  have hα' := e₁ ▸ e₂ ▸ hα
  refine (den_heq ξ _ _ _ (.comp hE' (.comp hα' hE))).trans ?_
  have c₁ := den_comp ξ (objsAB a b) (omegaH ξ f) hE' (.comp hα' hE)
  have c₂ := den_comp ξ (objsAB a b) (omegaH ξ f) hα' hE
  have hFE := den_mapH_heq hS ξ true (DeclEq.E S D i) (.inl rfl) hFu f (leftFArgs hl hD i) f
    ((covArgs_obj _ _ _ _ a).trans (funext fun k => congrArg _ (KA_obj ξ true a b hfx k).symm))
    ((covArgs_obj _ _ _ _ b).trans (funext fun k => congrArg _ (KB_obj ξ true a b hfx k).symm))
    (fun hk => by
      have h0 : (DeclEq.E S D i).varity 0 = .pos := by
        rcases DeclEq.varity_E_zero hD i with h | h
        · exact h
        · rw [h] at hk; rcases hk with h' | h' <;> cases h'
      exact VarCat.embed_map_heq_self _ _ _ h0 _)
    (fun j hj hk => VarCat.embed_fixed_map_heq' _ _ hk hj _ rfl rfl (f j))
    (fun j hj hk => VarCat.embed_map_heq_self _ _ _ (by
      have := D.extVar_ne_free j
      have hle := ((D.le_var_left hl i j).1).trans (D.var_le_extVar j)
      rw [← DeclEq.varity_E] at hle
      revert hk hj this hle
      generalize D.extVar j = v; generalize (DeclEq.E S D i).varity j.succ = w
      revert v w; decide) (f j))
  have hGE := den_mapH_heq hS ξ true (DeclEq.E' S D i) (.inr rfl) hGu f (leftGArgs hl hD i)
    f.op
    ((conArgs_obj _ _ _ _ b).trans (funext fun k => congrArg _ (KB_obj ξ true a b hfx k).symm))
    ((conArgs_obj _ _ _ _ a).trans (funext fun k => congrArg _ (KA_obj ξ true a b hfx k).symm))
    (fun hk => by
      have h0 : (DeclEq.E' S D i).varity 0 = .pos := by
        rcases DeclEq.varity_E'_zero hD i with h | h
        · exact h
        · rw [h] at hk; rcases hk with h' | h' <;> cases h'
      exact VarCat.embed_map_heq_self _ _ _ h0 _)
    (fun j hj hk => (VarCat.embed_fixed_map_heq' _ _ hk (by rw [hj]; rfl) _
      (VarCat.negObj_ofC _ _) (VarCat.negObj_ofC _ _) _).trans (id_heq_id (hfx j hj).symm))
    (fun j hj hk => (VarCat.embed_map_heq_self _ _ _ (by
      have := D.extVar_ne_free j
      have hle := ((D.le_var_left hl i j).2).trans (D.var_le_extVar j)
      rw [← DeclEq.varity_E'] at hle
      revert hk hj this hle
      generalize D.extVar j = v; generalize (DeclEq.E' S D i).varity j.succ = w
      revert v w; decide) _).trans (VarCat.negMap_heq_self _ (by
        have := D.extVar_ne_free j
        revert hj this; generalize D.extVar j = v; revert v; decide) (f j)))
  have hαη : den ξ _ (omegaH ξ f) _ _ _ hα' ≍ leftEta hD ξ hl b i :=
    (den_alphaB_heq ξ f true i hα').trans (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  have oKA : ∀ Fx : FExp (S.extend D).Γ (D.n + 1), (Fx.subst (DeclEq.KA S D true)).obj ξ.fn
      (objsAB a b) = Fx.obj ξ.fn (Fin.cons (Lobj ξ b) a) := fun Fx => by
    rw [obj_subst]; congr 1; funext k; exact KA_obj ξ true a b hfx k
  have oKB : ∀ Fx : FExp (S.extend D).Γ (D.n + 1), (Fx.subst (DeclEq.KB S D true)).obj ξ.fn
      (objsAB a b) = Fx.obj ξ.fn (Fin.cons (Lobj ξ b) b) := fun Fx => by
    rw [obj_subst]; congr 1; funext k; exact KB_obj ξ true a b hfx k
  have h₁ := heq_comp ((oKA _).trans (leftF_obj hD ξ hl _ a i).symm)
    ((oKB _).trans (leftF_obj hD ξ hl _ b i).symm) ((oKB _).trans (leftG_obj hD ξ hl _ b i).symm)
    hFE hαη
  have h₂ := heq_comp ((oKA _).trans (leftF_obj hD ξ hl _ a i).symm)
    ((oKB _).trans (leftG_obj hD ξ hl _ b i).symm) ((oKA _).trans (leftG_obj hD ξ hl _ a i).symm)
    ((heq_of_eq c₂).trans h₁) hGE
  exact (heq_of_eq c₁).trans (h₂.trans (heq_of_eq (Category.assoc _ _ _)))

/-- The objects of `C` underlying an object of `P`. -/
def toCs (X : Par D.extVar C) : Fin D.n → C := fun j => VarCat.unC _ (D.extVar_ne_free j) (X j)

theorem ofCs_toCs (X : Par D.extVar C) : ofCs (toCs X) = X :=
  funext fun _ => VarCat.ofC_unC _ _ _

theorem toCs_ofCs (a : Fin D.n → C) : toCs (ofCs (D := D) a) = a :=
  funext fun _ => VarCat.unC_ofC _ _ _

variable (hξ : ξ.Models (S.declEqs D hS hD))

/-- Hagino, Prop 3.4.4: `⟨ξL(A), η_A⟩` for every object `A` of `P`. -/
def leftAt (X : Par D.extVar C) : LeftAt (leftF ξ hl hD) (leftG ξ hl hD) X :=
  cast (congrArg (LeftAt (leftF ξ hl hD) (leftG ξ hl hD)) (ofCs_toCs X))
    (leftAtOfC hS hD ξ hl hξ (toCs X))

theorem leftAt_ofCs (a : Fin D.n → C) :
    leftAt hS hD ξ hl hξ (ofCs a) = leftAtOfC hS hD ξ hl hξ a := by
  have key : ∀ (a' : Fin D.n → C) (e : ofCs (D := D) a' = ofCs a), a' = a →
      cast (congrArg (LeftAt (leftF ξ hl hD) (leftG ξ hl hD)) e)
        (leftAtOfC hS hD ξ hl hξ a') = leftAtOfC hS hD ξ hl hξ a := by
    intro a' e e'
    subst e'
    rfl
  exact key _ (ofCs_toCs (ofCs a)) (toCs_ofCs a)

/-- Hagino, Prop 3.4.4 (left object): `ξL = Left[F⃗, G⃗]` as functors `P → C`. -/
theorem leftFunctor_eq : leftFunctor (leftAt hS hD ξ hl hξ) = ξ.fn (S.newSym D) := by
  refine Functor.hext (fun X => ?_) (fun X Y f => ?_)
  · obtain ⟨a, rfl⟩ : ∃ a, ofCs a = X := ⟨_, ofCs_toCs X⟩
    change (leftAt hS hD ξ hl hξ (ofCs a)).obj = _
    rw [leftAt_ofCs]
    rfl
  · obtain ⟨a, rfl⟩ : ∃ a, ofCs a = X := ⟨_, ofCs_toCs X⟩
    obtain ⟨b, rfl⟩ : ∃ b, ofCs b = Y := ⟨_, ofCs_toCs Y⟩
    change (leftAt hS hD ξ hl hξ (ofCs a)).desc ((leftAt hS hD ξ hl hξ (ofCs b)).pull f) ≍ _
    rw [leftAt_ofCs, leftAt_ofCs]
    have h := sat_lfeq hS hD ξ hl hξ (objsAB a b) (omegaH ξ f) fun k => k.elim0
    exact (den_psiH_left hS hD ξ hl f).symm.trans ((heq_of_eq h).symm.trans (den_fnH_heq ξ f))

end LeftFunctor

section RightFunctor

variable (hr : D.side = .right)

/-- The dialgebra `⟨ξR(A⃗), G⃗(I, f⃗) ∘ ε_A ∘ F⃗(I, f⃗)⟩` at `B⃗` used to define `Right(f⃗)`
(Prop 3.1.4); it is `RightAt.push` of `⟨ξR(A⃗), ε_A⟩`. -/
abbrev rightPush {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) :
    RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs b) :=
  ⟨Lobj ξ a, (rightF ξ hr hD).map (𝟙 _ ×ₘ f.op) ≫ rightEps hD ξ hr a ≫
    (rightG ξ hr hD).map (𝟙 _ ×ₘ f)⟩

include hS in
/-- The right-hand side of `RFEQ` denotes the mediating morphism into `⟨ξR(B⃗), ε_B⟩` from
the dialgebra defining `Right(f⃗)`. -/
theorem den_psiH_right {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) :
    den ξ _ (omegaH ξ f) (DeclEq.psiH S D false) _ _
      (DeclEq.psiH_hasType hS false (by simpa using hr)) ≍
      rightLift hD ξ hr b (rightPush hD ξ hr f) := by
  have hside : D.side = if false then .left else .right := by simpa using hr
  have hfx := fun j => fixed_eq_of (D := D) f j
  refine (den_heq ξ _ _ _ (HasType.fac (S.newFac D) _ _
    (DeclEq.fArg_hasType hS false hside))).trans ?_
  rw [den_fac ξ _ _ _ _ _ (DeclEq.fArg_hasType hS false hside)]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  refine CSig.Assignment.fac_heq ξ (S.newFac D) (funext fun k => KB_obj ξ false a b hfx k)
    fun i => ?_
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  have hFu : ∀ j, Var.neg * (DeclEq.E S D i).varity j.succ ≤ D.var j := fun j => by
    rw [DeclEq.varity_E]; exact (D.le_var_right hr i j).1
  have hGu : ∀ j, Var.pos * (DeclEq.E' S D i).varity j.succ ≤ D.var j := fun j => by
    rw [DeclEq.varity_E', Var.pos_mul]; exact (D.le_var_right hr i j).2
  have hE := DeclEq.mapH_hasType hS false (DeclEq.E S D i) (.inr rfl) hFu
  have hE' := DeclEq.mapH_hasType hS false (DeclEq.E' S D i) (.inl rfl) hGu
  have hα := HasType.nt (ρ := DeclEq.ρ₂ S D) (S.newNT D i)
    (if false then DeclEq.objB S D else DeclEq.objA S D)
  have e₁ := DeclEq.subst_KB_eq (S := S) (D := D) false (D.dom i)
  have e₂ := DeclEq.subst_KB_eq (S := S) (D := D) false (D.cod i)
  simp only [Bool.false_eq_true, ↓reduceIte] at e₁ e₂
  have hα' := e₁ ▸ e₂ ▸ hα
  refine (den_heq ξ _ _ _ (.comp hE' (.comp hα' hE))).trans ?_
  have c₁ := den_comp ξ (objsAB a b) (omegaH ξ f) hE' (.comp hα' hE)
  have c₂ := den_comp ξ (objsAB a b) (omegaH ξ f) hα' hE
  have hFE := den_mapH_heq hS ξ false (DeclEq.E S D i) (.inr rfl) hFu f (rightFArgs hr hD i)
    f.op
    ((conArgs_obj _ _ _ _ b).trans (funext fun k => congrArg _ (KB_obj ξ false a b hfx k).symm))
    ((conArgs_obj _ _ _ _ a).trans (funext fun k => congrArg _ (KA_obj ξ false a b hfx k).symm))
    (fun hk => by
      have h0 : (DeclEq.E S D i).varity 0 = .pos := by
        rcases DeclEq.varity_E_zero hD i with h | h
        · exact h
        · rw [h] at hk; rcases hk with h' | h' <;> cases h'
      exact VarCat.embed_map_heq_self _ _ _ h0 _)
    (fun j hj hk => (VarCat.embed_fixed_map_heq' _ _ hk (by rw [hj]; rfl) _
      (VarCat.negObj_ofC _ _) (VarCat.negObj_ofC _ _) _).trans (id_heq_id (hfx j hj).symm))
    (fun j hj hk => (VarCat.embed_map_heq_self _ _ _ (by
      have := D.extVar_ne_free j
      have hle := ((D.le_var_right hr i j).1).trans (D.var_le_extVar j)
      rw [← DeclEq.varity_E] at hle
      revert hk hj this hle
      generalize D.extVar j = v; generalize (DeclEq.E S D i).varity j.succ = w
      revert v w; decide) _).trans (VarCat.negMap_heq_self _ (by
        have := D.extVar_ne_free j
        revert hj this; generalize D.extVar j = v; revert v; decide) (f j)))
  have hGE := den_mapH_heq hS ξ false (DeclEq.E' S D i) (.inl rfl) hGu f (rightGArgs hr hD i) f
    ((covArgs_obj _ _ _ _ a).trans (funext fun k => congrArg _ (KA_obj ξ false a b hfx k).symm))
    ((covArgs_obj _ _ _ _ b).trans (funext fun k => congrArg _ (KB_obj ξ false a b hfx k).symm))
    (fun hk => by
      have h0 : (DeclEq.E' S D i).varity 0 = .pos := by
        rcases DeclEq.varity_E'_zero hD i with h | h
        · exact h
        · rw [h] at hk; rcases hk with h' | h' <;> cases h'
      exact VarCat.embed_map_heq_self _ _ _ h0 _)
    (fun j hj hk => VarCat.embed_fixed_map_heq' _ _ hk hj _ rfl rfl (f j))
    (fun j hj hk => VarCat.embed_map_heq_self _ _ _ (by
      have := D.extVar_ne_free j
      have hle := ((D.le_var_right hr i j).2).trans (D.var_le_extVar j)
      rw [← DeclEq.varity_E'] at hle
      revert hk hj this hle
      generalize D.extVar j = v; generalize (DeclEq.E' S D i).varity j.succ = w
      revert v w; decide) (f j))
  have hαε : den ξ _ (omegaH ξ f) _ _ _ hα' ≍ rightEps hD ξ hr a i :=
    (den_alphaB_heq ξ f false i hα').trans (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  have oKA : ∀ Fx : FExp (S.extend D).Γ (D.n + 1), (Fx.subst (DeclEq.KA S D false)).obj ξ.fn
      (objsAB a b) = Fx.obj ξ.fn (Fin.cons (Lobj ξ a) a) := fun Fx => by
    rw [obj_subst]; congr 1; funext k; exact KA_obj ξ false a b hfx k
  have oKB : ∀ Fx : FExp (S.extend D).Γ (D.n + 1), (Fx.subst (DeclEq.KB S D false)).obj ξ.fn
      (objsAB a b) = Fx.obj ξ.fn (Fin.cons (Lobj ξ a) b) := fun Fx => by
    rw [obj_subst]; congr 1; funext k; exact KB_obj ξ false a b hfx k
  have h₁ := heq_comp ((oKB _).trans (rightF_obj hD ξ hr _ b i).symm)
    ((oKA _).trans (rightF_obj hD ξ hr _ a i).symm) ((oKA _).trans (rightG_obj hD ξ hr _ a i).symm)
    hFE hαε
  have h₂ := heq_comp ((oKB _).trans (rightF_obj hD ξ hr _ b i).symm)
    ((oKA _).trans (rightG_obj hD ξ hr _ a i).symm) ((oKB _).trans (rightG_obj hD ξ hr _ b i).symm)
    ((heq_of_eq c₂).trans h₁) hGE
  exact (heq_of_eq c₁).trans (h₂.trans (heq_of_eq (Category.assoc _ _ _)))

variable (hξ : ξ.Models (S.declEqs D hS hD))

/-- Hagino, Prop 3.4.4: `⟨ξR(A), ε_A⟩` for every object `A` of `P`. -/
def rightAt (X : Par D.extVar C) : RightAt (rightF ξ hr hD) (rightG ξ hr hD) X :=
  cast (congrArg (RightAt (rightF ξ hr hD) (rightG ξ hr hD)) (ofCs_toCs X))
    (rightAtOfC hS hD ξ hr hξ (toCs X))

theorem rightAt_ofCs (a : Fin D.n → C) :
    rightAt hS hD ξ hr hξ (ofCs a) = rightAtOfC hS hD ξ hr hξ a := by
  have key : ∀ (a' : Fin D.n → C) (e : ofCs (D := D) a' = ofCs a), a' = a →
      cast (congrArg (RightAt (rightF ξ hr hD) (rightG ξ hr hD)) e)
        (rightAtOfC hS hD ξ hr hξ a') = rightAtOfC hS hD ξ hr hξ a := by
    intro a' e e'
    subst e'
    rfl
  exact key _ (ofCs_toCs (ofCs a)) (toCs_ofCs a)

/-- Hagino, Prop 3.4.4 (right object): `ξR = Right[F⃗, G⃗]` as functors `P → C`. -/
theorem rightFunctor_eq : rightFunctor (rightAt hS hD ξ hr hξ) = ξ.fn (S.newSym D) := by
  refine Functor.hext (fun X => ?_) (fun X Y f => ?_)
  · obtain ⟨a, rfl⟩ : ∃ a, ofCs a = X := ⟨_, ofCs_toCs X⟩
    change (rightAt hS hD ξ hr hξ (ofCs a)).obj = _
    rw [rightAt_ofCs]
    rfl
  · obtain ⟨a, rfl⟩ : ∃ a, ofCs a = X := ⟨_, ofCs_toCs X⟩
    obtain ⟨b, rfl⟩ : ∃ b, ofCs b = Y := ⟨_, ofCs_toCs Y⟩
    change (rightAt hS hD ξ hr hξ (ofCs b)).lift ((rightAt hS hD ξ hr hξ (ofCs a)).push f) ≍ _
    rw [rightAt_ofCs, rightAt_ofCs]
    have h := sat_rfeq hS hD ξ hr hξ (objsAB a b) (omegaH ξ f) fun k => k.elim0
    exact (den_psiH_right hS hD ξ hr f).symm.trans ((heq_of_eq h).symm.trans (den_fnH_heq ξ f))

end RightFunctor

end DeclSem

end CPL
