module

public import CPL.Examples.SetModel
public import CPL.CDT.UniversalNat
public import Mathlib.Data.ENat.Basic
public import Mathlib.Algebra.Order.Group.Nat
public import Mathlib.Algebra.Order.Monoid.WithTop
public import Mathlib.Order.SuccPred.ENat
public import Mathlib.Algebra.Order.SuccPred

/-!
# `conat` in sets (Hagino, Prop 3.3.5)

In every model of the declarations of Figure 3.1 in the category of types, `conat` is
`ℕ ∪ {∞}` (`ℕ∞`), with `pred(0) = in1(I)` and `pred(n + 1) = in2(n)` (`pred(∞) = in2(∞)`):
`CPL.Examples.SetModel.conatEquiv`.

The declaration is `right object conat with copr is pred: conat → coprod(1, conat)`. The functor
`X ↦ coprod(1, X)` is the model's `coprod` applied to `1` and `X`; its action on morphisms is
given by the naturality of the injections (`DeclSem.leftInjP_natural`, from Prop 3.4.4). As in the
paper, `copr(f)(x)` is the number of applications of `f` needed to reach the element of `1`, and
`∞` if there is none.
-/

@[expose] public section

namespace CPL.Examples.SetModel

open CategoryTheory Limits CPL DeclSem DomainEq CDT.Library CPL.Examples.DomainEq

universe u

/-! ## Binary coproducts in `Type` -/

/-- In `Type`, an object with the universal property of a coproduct of `A` and `B` is
`A ⊕ B`. -/
noncomputable def sumEquivOfUniversal {A B G : Type u} (i₁ : A ⟶ G) (i₂ : B ⟶ G)
    (hU : ∀ (T : Type u) (f : A ⟶ T) (g : B ⟶ T), ∃! h : G ⟶ T, i₁ ≫ h = f ∧ i₂ ≫ h = g) :
    G ≃ A ⊕ B where
  toFun := (hU _ (TypeCat.ofHom Sum.inl) (TypeCat.ofHom Sum.inr)).choose
  invFun := Sum.elim i₁ i₂
  left_inv x := by
    have := (hU G i₁ i₂).unique (y₁ := (hU _ (TypeCat.ofHom Sum.inl) (TypeCat.ofHom Sum.inr)).choose ≫
        TypeCat.ofHom (Sum.elim i₁ i₂)) (y₂ := 𝟙 G)
      ⟨by rw [← Category.assoc, (hU _ _ _).choose_spec.1.1]; rfl,
        by rw [← Category.assoc, (hU _ _ _).choose_spec.1.2]; rfl⟩
      ⟨Category.comp_id _, Category.comp_id _⟩
    exact ConcreteCategory.congr_hom this x
  right_inv y := by
    rcases y with a | b
    · exact ConcreteCategory.congr_hom (hU _ (TypeCat.ofHom Sum.inl) (TypeCat.ofHom Sum.inr)).choose_spec.1.1 a
    · exact ConcreteCategory.congr_hom (hU _ (TypeCat.ofHom Sum.inl) (TypeCat.ofHom Sum.inr)).choose_spec.1.2 b

theorem sumEquivOfUniversal_inl {A B G : Type u} (i₁ : A ⟶ G) (i₂ : B ⟶ G)
    (hU : ∀ (T : Type u) (f : A ⟶ T) (g : B ⟶ T), ∃! h : G ⟶ T, i₁ ≫ h = f ∧ i₂ ≫ h = g)
    (a : A) : sumEquivOfUniversal i₁ i₂ hU (i₁ a) = .inl a :=
  (sumEquivOfUniversal i₁ i₂ hU).symm.injective
    ((sumEquivOfUniversal i₁ i₂ hU).symm_apply_apply _)

theorem sumEquivOfUniversal_inr {A B G : Type u} (i₁ : A ⟶ G) (i₂ : B ⟶ G)
    (hU : ∀ (T : Type u) (f : A ⟶ T) (g : B ⟶ T), ∃! h : G ⟶ T, i₁ ≫ h = f ∧ i₂ ≫ h = g)
    (b : B) : sumEquivOfUniversal i₁ i₂ hU (i₂ b) = .inr b :=
  (sumEquivOfUniversal i₁ i₂ hU).symm.injective
    ((sumEquivOfUniversal i₁ i₂ hU).symm_apply_apply _)

variable (ξ : S₁₀.Assignment (Type u)) (hξ : ξ.Models theory)

/-! ## `coprod(1, X)` -/

/-- The declarations before `coprod` in `seq`. -/
abbrev beforeCoprod : DeclSeq CSig.empty S₃ :=
  .cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <| .nil _

include hξ in
theorem coprod_models : (ξ.reduct afterCoprod.hom).Models
    (S₃.declEqs coprod (beforeCoprod.noFree CSig.empty_noFree) coprod_valid) :=
  DeclSeq.models_declEqs beforeCoprod coprod coprod_valid afterCoprod ξ hξ

theorem coprod_extVar (i : Fin 2) : coprod.extVar i = .pos := by fin_cases i <;> rfl

/-- The functor `X ↦ coprod(1, X)` of the declaration of `conat`. -/
abbrev conatG : Type u ⥤ (Fin 1 → Type u) :=
  rightE' conat_valid (ξ.reduct afterConat.hom) rfl Fin.elim0

/-- `ξcoprod`. -/
abbrev coprodF := (ξ.reduct afterCoprod.hom).fn (S₃.newSym coprod)

/-- The arguments `(1, X)` of `coprod` in `coprod(1, X)`. -/
def conatArg (X : Type u) :
    {P : Par coprod.extVar (Type u) // (conatG ξ).obj X 0 = (coprodF ξ).obj P} := ⟨_, rfl⟩

/-- The action of `X ↦ (1, X)` on morphisms. -/
def conatMapArg {X Y : Type u} (h : X ⟶ Y) :
    {φ : (conatArg ξ X).1 ⟶ (conatArg ξ Y).1 // (conatG ξ).map h 0 = (coprodF ξ).map φ} :=
  ⟨_, rfl⟩

/-- `ξ1`, as the first argument of `coprod(1, X)`. -/
abbrev conatU (X : Type u) : Type u := toCs (conatArg ξ X).1 0

theorem conatU_eq (X : Type u) : conatU ξ X = one₁ ξ :=
  congrArg (ξ.fn _).obj (funext fun j => j.elim0)

/-- `ξ1` has a single element. -/
@[instance_reducible]
noncomputable def conatU_unique (X : Type u) : Unique (conatU ξ X) :=
  (conatU_eq ξ X) ▸ oneUnique ξ hξ

/-- `in1 : 1 → coprod(1, X)`. -/
noncomputable def conatInl (X : Type u) : conatU ξ X ⟶ (conatG ξ).obj X 0 :=
  leftInjP (ξ.reduct afterCoprod.hom) id coprod_dom coprod_cod (conatArg ξ X).1 0

/-- `in2 : X → coprod(1, X)`. -/
noncomputable def conatInr (X : Type u) : X ⟶ (conatG ξ).obj X 0 :=
  leftInjP (ξ.reduct afterCoprod.hom) id coprod_dom coprod_cod (conatArg ξ X).1 1

include hξ in
theorem conat_universal₂ (X : Type u) (T : Type u) (f : conatU ξ X ⟶ T) (g : X ⟶ T) :
    ∃! h : (conatG ξ).obj X 0 ⟶ T, conatInl ξ X ≫ h = f ∧ conatInr ξ X ≫ h = g := by
  obtain ⟨h, hh, hu⟩ := leftInjP_universal _ coprod_valid _ rfl (id : Fin 2 → Fin 2) coprod_dom
    coprod_cod (coprod_models ξ hξ) (conatArg ξ X).1 T
    (Fin.cases (motive := fun i => toCs (conatArg ξ X).1 (id i) ⟶ T) f
      (Fin.cases (motive := fun i => toCs (conatArg ξ X).1 (id i.succ) ⟶ T) g
        (fun i => i.elim0)))
  refine ⟨h, ⟨hh 0, hh 1⟩, fun h' hh' => hu h' fun i => ?_⟩
  fin_cases i
  · exact hh'.1
  · exact hh'.2

/-- In sets, `coprod(1, X)` is `1 ⊕ X`. -/
noncomputable def conatSum (X : Type u) : (conatG ξ).obj X 0 ≃ conatU ξ X ⊕ X :=
  sumEquivOfUniversal (conatInl ξ X) (conatInr ξ X) (conat_universal₂ ξ hξ X)

theorem conatSum_inl (X : Type u) (a : conatU ξ X) :
    conatSum ξ hξ X (conatInl ξ X a) = .inl a :=
  sumEquivOfUniversal_inl _ _ _ a

theorem conatSum_inr (X : Type u) (x : X) : conatSum ξ hξ X (conatInr ξ X x) = .inr x :=
  sumEquivOfUniversal_inr _ _ _ x

include hξ in
/-- `coprod(1, h)` maps `in2(x)` to `in2(h(x))`. -/
theorem conat_map_inr {X Y : Type u} (h : X ⟶ Y) (x : X) :
    (conatG ξ).map h 0 (conatInr ξ X x) = conatInr ξ Y (h x) := by
  have := leftInjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) coprod_dom coprod_cod
    (coprod_models ξ hξ) (conatMapArg ξ h).1 1 (coprod_extVar 1) HEq.rfl
  rw [(conatMapArg ξ h).2]
  exact ConcreteCategory.congr_hom this x

include hξ in
/-- `coprod(1, h)` maps `in1(I)` to `in1(I)`. -/
theorem conat_map_inl {X Y : Type u} (h : X ⟶ Y) (a : conatU ξ X) (b : conatU ξ Y) :
    (conatG ξ).map h 0 (conatInl ξ X a) = conatInl ξ Y b := by
  have := leftInjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) coprod_dom coprod_cod
    (coprod_models ξ hξ) (conatMapArg ξ h).1 0 (coprod_extVar 0) HEq.rfl
  rw [(conatMapArg ξ h).2]
  refine (ConcreteCategory.congr_hom this a).trans (congrArg (conatInl ξ Y) ?_)
  let _ := conatU_unique ξ hξ Y
  exact Subsingleton.elim _ _

/-! ## Arithmetic on `ℕ∞` -/

theorem enat_add_one_ne_zero (x : ℕ∞) : x + 1 ≠ 0 := (zero_lt_one.trans_le le_add_self).ne'

theorem enat_add_one_sub_one (x : ℕ∞) : x + 1 - 1 = x := by
  cases x using ENat.recTopCoe
  · simp
  · norm_cast

theorem enat_sub_one_add_one {x : ℕ∞} (hx : x ≠ 0) : x - 1 + 1 = x :=
  tsub_add_cancel_of_le (Order.one_le_iff_ne_zero.2 hx)

theorem enat_add_one_inj {x y : ℕ∞} (h : x + 1 = y + 1) : x = y := by
  have := congrArg (· - 1) h
  simpa only [enat_add_one_sub_one] using this

theorem enat_eq_of_forall {x y : ℕ∞} (h : ∀ n : ℕ, x = n ↔ y = n) : x = y := by
  cases x using ENat.recTopCoe
  · cases y using ENat.recTopCoe
    · rfl
    · exact absurd ((h _).2 rfl) (by simp)
  · exact ((h _).1 rfl).symm

/-! ## `ℕ∞` with `pred` -/

/-- `pred(0) = in1(I)`, `pred(n + 1) = in2(n)`, `pred(∞) = in2(∞)` (`ℕ∞` lifted to the universe
of the model). -/
noncomputable def predSet : ULift.{u} ℕ∞ ⟶ (conatG ξ).obj (ULift.{u} ℕ∞) 0 :=
  TypeCat.ofHom fun n => if n.down = 0 then conatInl ξ _ (conatU_unique ξ hξ _).default
    else conatInr ξ _ ⟨n.down - 1⟩

/-- `pred` as the structure map of a `Δ, coprod(1, ·)`-dialgebra. -/
noncomputable def conatAlphaSet : ∀ i, ULift.{u} ℕ∞ ⟶ (conatG ξ).obj (ULift.{u} ℕ∞) i
  | 0 => predSet ξ hξ

theorem predSet_apply (n : ULift.{u} ℕ∞) : predSet ξ hξ n =
    if n.down = 0 then conatInl ξ _ (conatU_unique ξ hξ _).default
    else conatInr ξ _ ⟨n.down - 1⟩ := rfl

theorem conatSum_predSet (n : ULift.{u} ℕ∞) :
    conatSum ξ hξ _ (predSet ξ hξ n) =
      if n.down = 0 then .inl (conatU_unique ξ hξ _).default else .inr ⟨n.down - 1⟩ := by
  rw [predSet_apply]
  by_cases h0 : n.down = 0
  · simp only [h0, ↓reduceIte]
    exact conatSum_inl ξ hξ _ _
  · simp only [h0, ↓reduceIte]
    exact conatSum_inr ξ hξ _ _

section Universal

variable {B : Type u} (f : ∀ i, B ⟶ (conatG ξ).obj B i)

/-- One application of `f`: `none` when it gives the element of `1`. -/
noncomputable def conatStep (b : B) : Option B :=
  match conatSum ξ hξ B (f 0 b) with
  | .inl _ => none
  | .inr b' => some b'

/-- `n` applications of `f`. -/
noncomputable def conatIter : ℕ → B → Option B
  | 0, b => some b
  | n + 1, b => (conatIter n b).bind (conatStep ξ hξ f)

open Classical in
/-- `copr(f)(b)`: the number of applications of `f` needed to reach the element of `1`, or `∞`. -/
noncomputable def conatLen (b : B) : ℕ∞ :=
  if h : ∃ n, conatIter ξ hξ f (n + 1) b = none then (Nat.find h : ℕ∞) else ⊤

theorem conatIter_of_some {b b' : B} (hb : conatStep ξ hξ f b = some b') (n : ℕ) :
    conatIter ξ hξ f (n + 1) b = conatIter ξ hξ f n b' := by
  induction n with
  | zero => exact hb
  | succ n ih =>
    show (conatIter ξ hξ f (n + 1) b).bind _ = _
    rw [ih]
    rfl

theorem conatLen_of_none {b : B} (hb : conatStep ξ hξ f b = none) : conatLen ξ hξ f b = 0 := by
  have h : ∃ n, conatIter ξ hξ f (n + 1) b = none := ⟨0, hb⟩
  simp only [conatLen, h, ↓reduceDIte]
  exact_mod_cast (Nat.find_eq_zero h).2 hb

theorem conatLen_of_some {b b' : B} (hb : conatStep ξ hξ f b = some b') :
    conatLen ξ hξ f b = conatLen ξ hξ f b' + 1 := by
  have e : ∀ n, conatIter ξ hξ f (n + 1) b = none ↔ conatIter ξ hξ f n b' = none := fun n =>
    by rw [conatIter_of_some ξ hξ f hb]
  by_cases h' : ∃ n, conatIter ξ hξ f (n + 1) b' = none
  · have h : ∃ n, conatIter ξ hξ f (n + 1) b = none :=
      let ⟨n, hn⟩ := h'; ⟨n + 1, (e _).2 hn⟩
    simp only [conatLen, h, h', ↓reduceDIte]
    have h₂ : ∃ n, conatIter ξ hξ f (n + 1 + 1) b = none := let ⟨n, hn⟩ := h'; ⟨n, (e _).2 hn⟩
    have : Nat.find h = Nat.find h₂ + 1 := Nat.find_comp_succ h h₂ (by
      rw [e 0]; simp [conatIter])
    rw [this]
    have : Nat.find h₂ = Nat.find h' := by
      congr 1
      funext n
      exact propext (e (n + 1))
    rw [this]
    norm_cast
  · have h : ¬ ∃ n, conatIter ξ hξ f (n + 1) b = none := by
      rintro ⟨n, hn⟩
      cases n with
      | zero => simp [conatIter, hb] at hn
      | succ n => exact h' ⟨n, (e _).1 hn⟩
    simp only [conatLen, h, h', ↓reduceDIte]
    simp

end Universal

include hξ in
/-- Hagino, Prop 3.3.5 (proof): `ℕ∞` with `pred` is a terminal `Δ, coprod(1, ·)`-dialgebra. -/
theorem enat_universal (B : Type u) (f : ∀ i, B ⟶ (conatG ξ).obj B i) :
    ∃! h : B ⟶ ULift.{u} ℕ∞, ∀ i, h ≫ conatAlphaSet ξ hξ i = f i ≫ (conatG ξ).map h i := by
  -- the cases of `f(b)`
  have cases : ∀ b, (∃ a, f 0 b = conatInl ξ B a ∧ conatStep ξ hξ f b = none) ∨
      (∃ b', f 0 b = conatInr ξ B b' ∧ conatStep ξ hξ f b = some b') := fun b => by
    unfold conatStep
    rcases hs : conatSum ξ hξ B (f 0 b) with a | b'
    · exact .inl ⟨a, (conatSum ξ hξ B).eq_symm_apply.2 hs, rfl⟩
    · exact .inr ⟨b', (conatSum ξ hξ B).eq_symm_apply.2 hs, rfl⟩
  refine ⟨TypeCat.ofHom fun b => ⟨conatLen ξ hξ f b⟩, fun i => ?_, fun h hh => ?_⟩
  · fin_cases i
    ext b
    show predSet ξ hξ ⟨conatLen ξ hξ f b⟩ = (conatG ξ).map _ 0 (f 0 b)
    rcases cases b with ⟨a, hfb, hs⟩ | ⟨b', hfb, hs⟩
    · rw [hfb, conat_map_inl ξ hξ _ a (conatU_unique ξ hξ _).default, predSet,
        conatLen_of_none ξ hξ f hs]
      rfl
    · rw [hfb, conat_map_inr ξ hξ, predSet, conatLen_of_some ξ hξ f hs]
      show (if _ then _ else _) = _
      simp only [enat_add_one_ne_zero, ↓reduceIte, enat_add_one_sub_one]
      rfl
  · -- every solution `h` computes `copr(f)`
    have e : ∀ b, predSet ξ hξ (h b) = (conatG ξ).map h 0 (f 0 b) := fun b =>
      ConcreteCategory.congr_hom (hh 0) b
    have dich : ∀ b, ((h b).down = 0 ∧ conatLen ξ hξ f b = 0) ∨ ∃ b',
        (h b).down = (h b').down + 1 ∧ conatLen ξ hξ f b = conatLen ξ hξ f b' + 1 := fun b => by
      have eb := congrArg (conatSum ξ hξ _) (e b)
      rw [conatSum_predSet] at eb
      rcases cases b with ⟨a, hfb, hs⟩ | ⟨b', hfb, hs⟩
      · rw [hfb, conat_map_inl ξ hξ _ a (conatU_unique ξ hξ _).default, conatSum_inl] at eb
        refine .inl ⟨?_, conatLen_of_none ξ hξ f hs⟩
        by_contra hne
        simp only [hne, ↓reduceIte] at eb
        cases eb
      · rw [hfb, conat_map_inr ξ hξ, conatSum_inr] at eb
        have hne : (h b).down ≠ 0 := fun h0 => by simp only [h0, ↓reduceIte] at eb; cases eb
        simp only [hne, ↓reduceIte] at eb
        refine .inr ⟨b', ?_, conatLen_of_some ξ hξ f hs⟩
        have : (h b).down - 1 = (h b').down := congrArg ULift.down (Sum.inr.inj eb)
        rw [← this, enat_sub_one_add_one hne]
    have key : ∀ n : ℕ, ∀ b, (h b).down = n ↔ conatLen ξ hξ f b = n := by
      intro n
      induction n with
      | zero =>
        intro b
        rcases dich b with ⟨h₁, h₂⟩ | ⟨b', h₁, h₂⟩
        · simp [h₁, h₂]
        · rw [h₁, h₂]
          exact ⟨fun c => absurd c (by exact_mod_cast enat_add_one_ne_zero _),
            fun c => absurd c (by exact_mod_cast enat_add_one_ne_zero _)⟩
      | succ n ih =>
        intro b
        rcases dich b with ⟨h₁, h₂⟩ | ⟨b', h₁, h₂⟩
        · rw [h₁, h₂]
        · rw [h₁, h₂]
          push_cast
          exact ⟨fun c => (ih b').1 (enat_add_one_inj c) ▸ rfl,
            fun c => (ih b').2 (enat_add_one_inj c) ▸ rfl⟩
    ext b
    exact enat_eq_of_forall fun n => key n b

/-! ## `conat ≃ ℕ∞` -/

/-- `ξconat`. -/
abbrev conat₁ : Type u := Lobj (ξ.reduct afterConat.hom) (Fin.elim0 : Fin 0 → Type u)

/-- `ξpred : conat → coprod(1, conat)`. -/
abbrev conatAlpha : ∀ i, conat₁ ξ ⟶ (conatG ξ).obj (conat₁ ξ) i :=
  rightAlpha conat_valid (ξ.reduct afterConat.hom) rfl conat_dom Fin.elim0

include hξ in
theorem conat_universal (B : Type u) (f : ∀ i, B ⟶ (conatG ξ).obj B i) :
    ∃! h : B ⟶ conat₁ ξ, ∀ i, h ≫ conatAlpha ξ i = f i ≫ (conatG ξ).map h i :=
  right_universal _ conat_valid _ rfl conat_dom
    (DeclSeq.models_declEqs beforeConat conat conat_valid afterConat ξ hξ) Fin.elim0 B f

/-- Hagino, Prop 3.3.5: in sets, `conat` is `ℕ ∪ {∞}`. -/
noncomputable def conatIso : conat₁ ξ ≅ ULift.{u} ℕ∞ :=
  rightIsoOfUniversal (conatG ξ) (conatAlpha ξ) (conatAlphaSet ξ hξ) (conat_universal ξ hξ)
    (enat_universal ξ hξ)

/-- Hagino, Prop 3.3.5: in sets, `conat` is `ℕ ∪ {∞}`. -/
noncomputable def conatEquiv : conat₁ ξ ≃ ℕ∞ := (conatIso ξ hξ).toEquiv.trans Equiv.ulift

theorem conatIso_comm (x : conat₁ ξ) :
    predSet ξ hξ ((conatIso ξ hξ).hom x) =
      (conatG ξ).map (conatIso ξ hξ).hom 0 (conatAlpha ξ 0 x) :=
  ConcreteCategory.congr_hom (rightIsoOfUniversal_comm (conatG ξ) (conatAlpha ξ)
    (conatAlphaSet ξ hξ) (conat_universal ξ hξ) (enat_universal ξ hξ) 0) x

/-- If `pred(x) = in1(I)`, then `x` is `0`. -/
theorem conatEquiv_of_pred_inl (x : conat₁ ξ) (a : conatU ξ (conat₁ ξ))
    (hx : conatAlpha ξ 0 x = conatInl ξ _ a) : conatEquiv ξ hξ x = 0 := by
  have e := congrArg (conatSum ξ hξ _) (conatIso_comm ξ hξ x)
  rw [hx, conat_map_inl ξ hξ _ a (conatU_unique ξ hξ _).default, conatSum_inl,
    conatSum_predSet] at e
  by_contra hne
  simp only [show ((conatIso ξ hξ).hom x).down ≠ 0 from hne, ↓reduceIte] at e
  cases e

/-- If `pred(x) = in2(y)`, then `x` is `y + 1`. -/
theorem conatEquiv_of_pred_inr (x y : conat₁ ξ) (hx : conatAlpha ξ 0 x = conatInr ξ _ y) :
    conatEquiv ξ hξ x = conatEquiv ξ hξ y + 1 := by
  have e := congrArg (conatSum ξ hξ _) (conatIso_comm ξ hξ x)
  rw [hx, conat_map_inr ξ hξ, conatSum_inr, conatSum_predSet] at e
  have hne : ((conatIso ξ hξ).hom x).down ≠ 0 := fun h0 => by
    simp only [h0, ↓reduceIte] at e; cases e
  simp only [hne, ↓reduceIte] at e
  have : ((conatIso ξ hξ).hom x).down - 1 = ((conatIso ξ hξ).hom y).down :=
    congrArg ULift.down (Sum.inr.inj e)
  show ((conatIso ξ hξ).hom x).down = ((conatIso ξ hξ).hom y).down + 1
  rw [← this, enat_sub_one_add_one hne]

end CPL.Examples.SetModel
