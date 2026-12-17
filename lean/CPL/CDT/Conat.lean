module

public import Mathlib.CategoryTheory.Limits.Shapes.BinaryProducts.BinaryProducts
public import CPL.CDT.NNO

/-!
# The morphism from `nat` to `conat` is a monomorphism (Hagino §3.3.6)

The CDT declaration

```
right object conat with copr is
  pred: conat → coprod(1, conat)
end object
```

says that `conat` is a final coalgebra of `X ↦ 1 + X` (`CPL.Conat`). The thesis (pdf page 72)
gives the morphism `copr(pr(in1, in2 ∘ case(zero, succ))) : nat → conat` and says: "which we
expect to be injective, but so far the author has been able neither to prove it nor to give a
counter example". We prove that it is a monomorphism in every cartesian closed category with
binary coproducts, a natural number object and `conat` (`CPL.NNO.toConat_mono`).

The proof (see `docs/nat-conat-mono.md`):

* `p = pr(in1, in2 ∘ case(zero, succ)) : nat → 1 + nat` is the predecessor (`NNO.pred`), and
  is inverse to `case(zero, succ)`.
* For any `q : K → 1 + K` and `v : nat → K` with `q ∘ v = (1 + v) ∘ p` (such as
  `u = copr(p)`), truncation `t(0, c) = 0`,
  `t(n + 1, c) = case q(c) of in1 ↦ 0 | in2 c' ↦ succ(t(n, c'))` is defined through
  `exp(K, nat)` (`NNO.truncExp`). Precomposed with `v` it is the minimum `nat × nat → nat`
  (`NNO.truncExp_precomp`), which is the same for every `K`.
* `min(n, n) = n` (`NNO.min_diag`) and `min` is commutative (`NNO.min_comm`). Then
  `v ∘ f = v ∘ g` gives `f = min(f, f) = t(f, v ∘ f) = t(f, v ∘ g) = min(f, g)`
  `= min(g, f) = t(g, v ∘ f) = t(g, v ∘ g) = min(g, g) = g`.

The finality of `conat` is used only to define `copr(p)`: the result holds for every `v` as
above (`NNO.mono_of_pred`).

Binary coproducts are Mathlib's `⨿` (`HasBinaryCoproducts C`); `coprod.inl`, `coprod.inr`,
`coprod.desc` are `in1`, `in2`, `case`.
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits MonoidalCategory CartesianMonoidalCategory MonoidalClosed CCC

universe v u

variable {C : Type u} [Category.{v} C] [CartesianMonoidalCategory C] [HasBinaryCoproducts C]

/-- Hagino §3.3.6: a co-natural number object, the semantics of the declaration of `conat`:
a final coalgebra `pred : conat → 1 + conat` of `X ↦ 1 + X`. -/
structure Conat (C : Type u) [Category.{v} C] [CartesianMonoidalCategory C]
    [HasBinaryCoproducts C] where
  /-- The object `conat`. -/
  N : C
  /-- `pred : conat → coprod(1, conat)`. -/
  pred : N ⟶ 𝟙_ C ⨿ N
  /-- The factorizer `copr`. -/
  copr : ∀ {A : C}, (A ⟶ 𝟙_ C ⨿ A) → (A ⟶ N)
  copr_pred : ∀ {A : C} (f : A ⟶ 𝟙_ C ⨿ A),
    copr f ≫ pred = f ≫ coprod.map (𝟙 _) (copr f)
  copr_unique : ∀ {A : C} (f : A ⟶ 𝟙_ C ⨿ A) (h : A ⟶ N),
    h ≫ pred = f ≫ coprod.map (𝟙 _) h → h = copr f

attribute [reassoc] Conat.copr_pred

namespace NNO

variable (n : NNO C)

/-! ### The predecessor of `nat` -/

/-- Hagino §3.3.6: the predecessor `pr(in1, in2 ∘ case(zero, succ)) : nat → 1 + nat`. -/
noncomputable def pred : n.N ⟶ 𝟙_ C ⨿ n.N :=
  n.pr coprod.inl (coprod.desc n.zero n.succ ≫ coprod.inr)

@[reassoc (attr := simp)]
theorem zero_pred : n.zero ≫ n.pred = coprod.inl := n.zero_pr _ _

@[reassoc (attr := simp)]
theorem pred_desc : n.pred ≫ coprod.desc n.zero n.succ = 𝟙 n.N :=
  n.hom_ext n.succ (by simp) (by simp [pred]) (by simp)

@[reassoc (attr := simp)]
theorem succ_pred : n.succ ≫ n.pred = coprod.inr := by
  rw [pred, succ_pr, ← pred, pred_desc_assoc]

/-- Lambek's lemma for `nat`: `case(zero, succ)` is inverse to `pred`. -/
@[reassoc (attr := simp)]
theorem desc_pred : coprod.desc n.zero n.succ ≫ n.pred = 𝟙 _ := by
  ext <;> simp

/-- Morphisms out of `nat` are determined by their values at `zero` and `succ`. -/
theorem hom_ext_cases {Y : C} {a b : n.N ⟶ Y} (h0 : n.zero ≫ a = n.zero ≫ b)
    (h1 : n.succ ≫ a = n.succ ≫ b) : a = b := by
  rw [← Category.id_comp a, ← Category.id_comp b, ← n.pred_desc, Category.assoc,
    Category.assoc]
  congr 1
  ext <;> simp [h0, h1]

section CCC

variable [MonoidalClosed C] {K : C}

/-- Morphisms out of `nat × A` are determined by their values at `zero` and `succ` in the first
argument. -/
theorem hom_ext_left {A Y : C} {a b : n.N ⊗ A ⟶ Y}
    (h0 : ∀ {X : C} (x : X ⟶ A),
      lift (toUnit X ≫ n.zero) x ≫ a = lift (toUnit X ≫ n.zero) x ≫ b)
    (h1 : ∀ {X : C} (m : X ⟶ n.N) (x : X ⟶ A),
      lift (m ≫ n.succ) x ≫ a = lift (m ≫ n.succ) x ≫ b) :
    a = b := by
  have hs : lift (snd n.N A) (fst n.N A) ≫ lift (snd A n.N) (fst A n.N) = 𝟙 _ := by
    ext <;> simp
  suffices e : curry (lift (snd A n.N) (fst A n.N) ≫ a) =
      curry (lift (snd A n.N) (fst A n.N) ≫ b) by
    have e' := congrArg (lift (snd n.N A) (fst n.N A) ≫ ·) (curry_injective e)
    simpa only [← Category.assoc, hs, Category.id_comp] using e'
  refine n.hom_ext_cases ?_ ?_
  · rw [← curry_natural_left, ← curry_natural_left]
    congr 1
    have e : A ◁ n.zero ≫ lift (snd A n.N) (fst A n.N) =
        lift (toUnit _ ≫ n.zero) (fst A (𝟙_ C)) := by
      ext
      · simp [toUnit_unique (snd A (𝟙_ C)) (toUnit _)]
      · simp
    rw [← Category.assoc, ← Category.assoc, e, h0]
  · rw [← curry_natural_left, ← curry_natural_left]
    congr 1
    have e : A ◁ n.succ ≫ lift (snd A n.N) (fst A n.N) =
        lift (snd A n.N ≫ n.succ) (fst A n.N) := by ext <;> simp
    rw [← Category.assoc, ← Category.assoc, e, h1]

/-! ### Truncation -/

/-- The case analysis of the step of truncation, curried:
`in1 ↦ (φ ↦ 0)` and `in2 c' ↦ (φ ↦ succ(φ(c')))`. -/
noncomputable def caseExp (K : C) : 𝟙_ C ⨿ K ⟶ (ihom ((ihom K).obj n.N)).obj n.N :=
  coprod.desc (curry (toUnit _ ≫ n.zero))
    (curry (lift (snd _ _) (fst _ _) ≫ ev K n.N ≫ n.succ))

/-- The step of truncation: `φ ↦ (c ↦ case q(c) of in1 ↦ 0 | in2 c' ↦ succ(φ(c')))`. -/
noncomputable def truncStep (q : K ⟶ 𝟙_ C ⨿ K) : (ihom K).obj n.N ⟶ (ihom K).obj n.N :=
  curry (lift (snd _ _) (fst _ _ ≫ q ≫ n.caseExp K) ≫ ev _ n.N)

/-- Truncation, curried: `t(0, c) = 0` and
`t(k + 1, c) = case q(c) of in1 ↦ 0 | in2 c' ↦ succ(t(k, c'))`.
For `q = pred` of `conat` in sets, `t(k, c) = min(k, c)`. -/
noncomputable def truncExp (q : K ⟶ 𝟙_ C ⨿ K) : n.N ⟶ (ihom K).obj n.N :=
  n.pr (curry (toUnit _ ≫ n.zero)) (n.truncStep q)

/-- Precomposition with `v : nat → K`, `exp(K, nat) → exp(nat, nat)`. -/
noncomputable def precomp (v : n.N ⟶ K) : (ihom K).obj n.N ⟶ (ihom n.N).obj n.N :=
  curry ((v ▷ _) ≫ ev K n.N)

/-- The minimum, curried: truncation for `q = pred` of `nat`. -/
noncomputable def minExp : n.N ⟶ (ihom n.N).obj n.N := n.truncExp n.pred

/-- The minimum `min : nat × nat → nat`; `lift m k ≫ n.min` is `min(k, m)`. -/
noncomputable def min : n.N ⊗ n.N ⟶ n.N := uncurry n.minExp

/-- The action of `exp(precomp v, nat)`: `exp(exp(nat, nat), nat) → exp(exp(K, nat), nat)`. -/
noncomputable def postPrecomp (v : n.N ⟶ K) :
    (ihom ((ihom n.N).obj n.N)).obj n.N ⟶ (ihom ((ihom K).obj n.N)).obj n.N :=
  curry ((n.precomp v ▷ _) ≫ ev _ n.N)

/-- `caseExp` is natural in `K` along `v : nat → K`. -/
theorem map_caseExp (v : n.N ⟶ K) :
    coprod.map (𝟙 _) v ≫ n.caseExp K = n.caseExp n.N ≫ n.postPrecomp v := by
  ext
  · simp only [caseExp, postPrecomp, coprod.map_desc, Category.id_comp, coprod.inl_desc,
      coprod.inl_desc_assoc]
    rw [← curry_natural_left, whisker_exchange_assoc, whiskerLeft_curry_ev]
    congr 1
    rw [← Category.assoc]
    exact toUnit_unique _ _ =≫ n.zero
  · simp only [caseExp, postPrecomp, coprod.map_desc, coprod.inr_desc,
      coprod.inr_desc_assoc]
    rw [← curry_natural_left, ← curry_natural_left, whisker_exchange_assoc,
      whiskerLeft_curry_ev]
    congr 1
    simp only [comp_lift_assoc, whiskerRight_fst, whiskerRight_snd, whiskerLeft_fst, precomp]
    rw [← Category.assoc (lift _ _) (ev n.N n.N), beta]
    simp

/-- The steps of truncation by `q` and by `pred` of `nat` commute with precomposition by a
coalgebra morphism `v : (nat, pred) → (K, q)`. -/
theorem truncStep_precomp (q : K ⟶ 𝟙_ C ⨿ K) (v : n.N ⟶ K)
    (hv : v ≫ q = n.pred ≫ coprod.map (𝟙 _) v) :
    n.truncStep q ≫ n.precomp v = n.precomp v ≫ n.truncStep n.pred := by
  rw [precomp, ← curry_natural_left, truncStep, truncStep, ← curry_natural_left]
  congr 1
  rw [whisker_exchange_assoc, whiskerLeft_curry_ev]
  simp only [comp_lift_assoc, whiskerRight_snd, whiskerRight_fst_assoc,
    whiskerLeft_fst_assoc]
  rw [reassoc_of% hv, map_caseExp, postPrecomp,
    ← Category.assoc n.pred, ← Category.assoc (fst _ _), beta]
  simp [precomp]

/-- Truncation by `q`, precomposed with a coalgebra morphism `v : (nat, pred) → (K, q)`, is
the minimum. -/
theorem truncExp_precomp (q : K ⟶ 𝟙_ C ⨿ K) (v : n.N ⟶ K)
    (hv : v ≫ q = n.pred ≫ coprod.map (𝟙 _) v) :
    n.truncExp q ≫ n.precomp v = n.minExp := by
  refine n.pr_unique _ _ _ ?_ ?_
  · rw [truncExp, zero_pr_assoc, precomp, ← curry_natural_left, whisker_exchange_assoc,
      whiskerLeft_curry_ev, ← Category.assoc]
    congr 1
    exact toUnit_unique _ _ =≫ n.zero
  · rw [truncExp, succ_pr_assoc, ← truncExp, n.truncStep_precomp q v hv, Category.assoc]

/-! ### The minimum -/

/-- The value of the step of truncation at `zero`: `case in1 of … = 0`. -/
theorem caseExp_zero {X : C} (φ : X ⟶ (ihom n.N).obj n.N) :
    lift φ (toUnit X ≫ n.zero ≫ n.pred ≫ n.caseExp n.N) ≫ ev _ n.N =
      toUnit X ≫ n.zero := by
  rw [zero_pred_assoc, caseExp, coprod.inl_desc, beta, ← Category.assoc]
  exact toUnit_unique _ _ =≫ n.zero

/-- The value of the step of truncation at `succ m`: `case in2 m of … = succ(φ(m))`. -/
theorem caseExp_succ {X : C} (φ : X ⟶ (ihom n.N).obj n.N) (m : X ⟶ n.N) :
    lift φ (m ≫ n.succ ≫ n.pred ≫ n.caseExp n.N) ≫ ev _ n.N =
      lift m φ ≫ ev _ n.N ≫ n.succ := by
  rw [succ_pred_assoc, caseExp, coprod.inr_desc, beta]
  rw [comp_lift_assoc, lift_snd, lift_fst]

/-- `min(k, m) = minExp(k)(m)`. -/
theorem lift_min {X : C} (m k : X ⟶ n.N) :
    lift m k ≫ n.min = lift m (k ≫ n.minExp) ≫ ev _ n.N := by
  rw [min, uncurry_eq]
  simp [ev, uncurry_eq]

/-- `min(0, m) = 0`. -/
theorem min_zero {X : C} (m : X ⟶ n.N) :
    lift m (toUnit X ≫ n.zero) ≫ n.min = toUnit X ≫ n.zero := by
  rw [lift_min, Category.assoc, minExp, truncExp, zero_pr, beta, ← Category.assoc]
  exact toUnit_unique _ _ =≫ n.zero

/-- `min(k + 1, m) = case pred(m) of in1 ↦ 0 | in2 m' ↦ succ(min(k, m'))`. -/
theorem min_succ {X : C} (m k : X ⟶ n.N) :
    lift m (k ≫ n.succ) ≫ n.min =
      lift (k ≫ n.minExp) (m ≫ n.pred ≫ n.caseExp n.N) ≫ ev _ n.N := by
  rw [lift_min, Category.assoc, minExp, truncExp, succ_pr, ← truncExp, ← minExp, truncStep,
    ← Category.assoc, beta]
  rw [comp_lift_assoc, lift_snd, lift_fst_assoc]

/-- `min(k + 1, 0) = 0`. -/
theorem zero_min_succ {X : C} (k : X ⟶ n.N) :
    lift (toUnit X ≫ n.zero) (k ≫ n.succ) ≫ n.min = toUnit X ≫ n.zero := by
  rw [min_succ, Category.assoc, caseExp_zero]

/-- `min(k + 1, m + 1) = succ(min(k, m))`. -/
theorem succ_min_succ {X : C} (m k : X ⟶ n.N) :
    lift (m ≫ n.succ) (k ≫ n.succ) ≫ n.min = lift m k ≫ n.min ≫ n.succ := by
  rw [min_succ, Category.assoc, caseExp_succ, ← Category.assoc (lift m k), lift_min,
    Category.assoc]

/-- `min(k, 0) = 0`. -/
theorem zero_min {X : C} (k : X ⟶ n.N) :
    lift (toUnit X ≫ n.zero) k ≫ n.min = toUnit X ≫ n.zero := by
  have e : lift (toUnit n.N ≫ n.zero) (𝟙 n.N) ≫ n.min = toUnit n.N ≫ n.zero := by
    refine n.hom_ext_cases ?_ ?_
    · rw [← Category.assoc, show n.zero ≫ lift (toUnit n.N ≫ n.zero) (𝟙 n.N) =
          lift (toUnit _ ≫ n.zero) (toUnit _ ≫ n.zero) by ext <;> simp, min_zero]
      simp
    · rw [← Category.assoc, show n.succ ≫ lift (toUnit n.N ≫ n.zero) (𝟙 n.N) =
          lift (toUnit _ ≫ n.zero) (𝟙 _ ≫ n.succ) by ext <;> simp, zero_min_succ]
      simp
  rw [show lift (toUnit X ≫ n.zero) k = k ≫ lift (toUnit n.N ≫ n.zero) (𝟙 n.N) by
      ext <;> simp,
    Category.assoc, e, comp_toUnit_assoc]

/-- `min(k, k) = k`. -/
theorem min_diag : lift (𝟙 n.N) (𝟙 n.N) ≫ n.min = 𝟙 n.N := by
  refine n.hom_ext n.succ ?_ ?_ (by simp)
  · rw [← Category.assoc, comp_lift, Category.comp_id,
      show n.zero = toUnit (𝟙_ C) ≫ n.zero by simp, min_zero]
  · rw [← Category.assoc, comp_lift, Category.comp_id,
      show n.succ = 𝟙 n.N ≫ n.succ by simp, succ_min_succ, Category.id_comp, Category.assoc]

/-- `min(k, m) = min(m, k)`. -/
theorem min_comm : lift (snd _ _) (fst _ _) ≫ n.min = n.min := by
  apply curry_injective
  conv_rhs => rw [min, curry_uncurry, minExp, truncExp]
  refine n.pr_unique _ _ _ ?_ ?_
  · rw [← curry_natural_left]
    congr 1
    rw [← Category.assoc, show n.N ◁ n.zero ≫ lift (snd n.N n.N) (fst n.N n.N) =
        lift (toUnit _ ≫ n.zero) (fst _ _) by
      ext <;> simp [toUnit_unique (snd n.N (𝟙_ C)) (toUnit _)],
      zero_min]
  · rw [← curry_natural_left, truncStep, ← curry_natural_left]
    congr 1
    have l : ∀ {X : C} (a b : X ⟶ n.N),
        lift a b ≫ n.N ◁ n.succ ≫ lift (snd _ _) (fst _ _) ≫ n.min =
          lift (b ≫ n.succ) a ≫ n.min := fun a b => by
      rw [← Category.assoc, ← Category.assoc]
      congr 1
      ext <;> simp
    have r : ∀ {X : C} (a b : X ⟶ n.N),
        lift a b ≫ n.N ◁ curry (lift (snd _ _) (fst _ _) ≫ n.min) ≫
          lift (snd _ _) (fst _ _ ≫ n.pred ≫ n.caseExp n.N) ≫ ev _ n.N =
        lift (b ≫ curry (lift (snd _ _) (fst _ _) ≫ n.min)) (a ≫ n.pred ≫ n.caseExp n.N) ≫
          ev _ n.N := fun a b => by
      rw [← Category.assoc, ← Category.assoc]
      congr 1
      ext <;> simp
    refine n.hom_ext_left (fun x => ?_) (fun m x => ?_)
    · rw [l, min_zero, r, Category.assoc, caseExp_zero]
    · rw [l, succ_min_succ, r, Category.assoc, caseExp_succ, ← Category.assoc (lift m _),
        beta, ← Category.assoc (lift m x), comp_lift, lift_snd, lift_fst, Category.assoc]

/-- Every coalgebra morphism `v : (nat, pred) → (K, q)` is a monomorphism. -/
theorem mono_of_pred (q : K ⟶ 𝟙_ C ⨿ K) (v : n.N ⟶ K)
    (hv : v ≫ q = n.pred ≫ coprod.map (𝟙 _) v) : Mono v := by
  have ht : ∀ {X : C} (y x : X ⟶ n.N),
      lift y x ≫ n.min = lift (y ≫ v) (x ≫ n.truncExp q) ≫ ev K n.N := fun y x => by
    rw [lift_min, ← n.truncExp_precomp q v hv, precomp, ← Category.assoc x, beta]
    simp
  have hd : ∀ {X : C} (x : X ⟶ n.N), x = lift x x ≫ n.min := fun x => by
    rw [show lift x x = x ≫ lift (𝟙 _) (𝟙 _) by ext <;> simp, Category.assoc, min_diag,
      Category.comp_id]
  have hc : ∀ {X : C} (x y : X ⟶ n.N), lift x y ≫ n.min = lift y x ≫ n.min := fun x y => by
    conv_lhs => rw [← min_comm, ← Category.assoc]
    congr 1
    ext <;> simp
  refine ⟨fun f g hfg => ?_⟩
  calc f = lift f f ≫ n.min := hd f
    _ = lift g f ≫ n.min := by rw [ht, ht, hfg]
    _ = lift f g ≫ n.min := hc g f
    _ = lift g g ≫ n.min := by rw [ht, ht, hfg]
    _ = g := (hd g).symm

/-! ### `nat → conat` -/

/-- Hagino §3.3.6: the morphism `copr(pr(in1, in2 ∘ case(zero, succ))) : nat → conat`. -/
noncomputable def toConat (c : Conat C) : n.N ⟶ c.N := c.copr n.pred

/-- Hagino §3.3.6 (an open question in the thesis): `nat → conat` is a monomorphism. -/
theorem toConat_mono (c : Conat C) : Mono (n.toConat c) :=
  n.mono_of_pred c.pred _ (c.copr_pred n.pred)

end CCC

end NNO

end CPL
