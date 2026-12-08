module

public import CPL.CSL.MixedFunctor

/-!
# Laws of the composition of mixed variant functors (Hagino, Section 2.1)

* `MixedFunctor.comp_comp`: the composition of mixed variant functors is associative
  (Prop 2.1.16).
* `FExp.interp_subst`: the functor denoted by `K[L₁, …, Lₙ]` is `ξK[ξL₁, …, ξLₙ]`
  (Prop 2.1.18).

On the way we prove the parts of Lemma 2.1.15 that the paper uses, in the form adapted to
`MixedFunctor.argFunctor`:

* `coerce_coerce`: `F|_{a}|_{w} = F|_{w}` (Lemma 2.1.15 (4));
* `coerceF_argFunctor`: coercing `Gᵘ|_{a}` to `w` gives `Gᵘ|_{w}`;
* `argFunctor_embed`: `e_{u,v} ∘ Gᵛ|_{w} = Gᵘ|_{w}` (Lemma 2.1.15 (3));
* `argFunctor_negF`: `(Gᶜ|_{w})⁻ = G^{−•c}|_{−•w}` (Lemma 2.1.15 (7) for `u = −`).
-/

@[expose] public section

namespace CPL

open CategoryTheory Matrix

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

namespace MixedFunctor

variable {n m l : ℕ}

theorem coerceF_comp (V a w : Fin n → Var) (h₁ : a ≤ w) (h₂ : V ≤ a) :
    coerceF (C := C) a w h₁ ⋙ coerceF V a h₂ = coerceF V w (h₂.trans h₁) :=
  congrArg Functor.pi (funext fun j => VarCat.embed_comp _ _ _ (h₁ j) (h₂ j))

theorem coerceF_self (V : Fin n → Var) : coerceF (C := C) V V le_rfl = 𝟭 _ :=
  congrArg Functor.pi (funext fun j => VarCat.embed_self (V j))

theorem coerce_def {V : Fin n → Var} (G : MixedFunctor C V) (w : Fin n → Var) (h : V ≤ w) :
    G.coerce w h = coerceF V w h ⋙ G := rfl

theorem coerceF_comp_coerce {V : Fin n → Var} (G : MixedFunctor C V) (a w : Fin n → Var)
    (h₁ : V ≤ a) (h₂ : a ≤ w) : coerceF a w h₂ ⋙ G.coerce a h₁ = G.coerce w (h₁.trans h₂) := by
  rw [coerce_def, coerce_def, ← Functor.assoc, coerceF_comp]

/-- Hagino, Lemma 2.1.15 (4): coercing twice is coercing once. -/
theorem coerce_coerce {V : Fin n → Var} (G : MixedFunctor C V) (a w : Fin n → Var)
    (h₁ : V ≤ a) (h₂ : a ≤ w) : (G.coerce a h₁).coerce w h₂ = G.coerce w (h₁.trans h₂) :=
  coerceF_comp_coerce G a w h₁ h₂

@[simp] theorem coerce_self {V : Fin n → Var} (G : MixedFunctor C V) : G.coerce V le_rfl = G := by
  rw [coerce_def, coerceF_self]
  rfl

theorem functor_comp_op {A B D : Type*} [Category A] [Category B] [Category D] (F : A ⥤ B)
    (G : B ⥤ D) : (F ⋙ G).op = F.op ⋙ G.op := rfl

theorem argFunctor_pos {V : Fin n → Var} (G : MixedFunctor C V) (w : Fin n → Var)
    (h : ∀ j, .pos * V j ≤ w j) :
    argFunctor G .pos w h =
      G.coerce w (fun j => Var.le_of_pos_mul_le (h j)) ⋙ VarCat.posEquiv.inverse := rfl

theorem argFunctor_neg {V : Fin n → Var} (G : MixedFunctor C V) (w : Fin n → Var)
    (h : ∀ j, .neg * V j ≤ w j) :
    argFunctor G .neg w h =
      negPi w ⋙ (G.coerce _ (fun j => Var.le_neg_mul_of_neg_mul_le (h j))).op ⋙
        VarCat.negEquivOp.inverse := rfl

theorem argFunctor_fixed {V : Fin n → Var} (G : MixedFunctor C V) (w : Fin n → Var)
    (h : ∀ j, .fixed * V j ≤ w j) :
    argFunctor G .fixed w h =
      coerceF _ w (fun j => Var.collapse_le (w j)) ⋙
        fixLift (collapse_pi_hom_eq w)
          (G.coerce _ (fun j => Var.le_collapse_of_fixed_mul_le (h j))) := rfl

/-- `C^⊥` is terminal: there is only one functor into it. -/
theorem toFree_unique {D : Type*} [Category D] (F : D ⥤ VarCat C .free) : F = toFree D :=
  CategoryTheory.Functor.ext (fun _ => rfl) (fun _ _ _ => rfl)

/-- Two functors out of a category whose morphisms are equalities are equal as soon as they agree
on objects. -/
theorem ext_of_discrete {D E : Type*} [Category D] [Category E]
    (hD : ∀ {X Y : D}, (X ⟶ Y) → X = Y) (hS : ∀ {X Y : D} (f g : X ⟶ Y), f = g)
    {F G : D ⥤ E} (h : ∀ X, F.obj X = G.obj X) : F = G :=
  CategoryTheory.Functor.ext h fun X Y f => by
    obtain rfl := hD f
    obtain rfl := hS f (𝟙 X)
    simp

theorem comp_fixLift {D D' : Type*} [Category D] [Category D'] (P : D ⥤ D')
    (hD : ∀ {X Y : D}, (X ⟶ Y) → X = Y) (hD' : ∀ {X Y : D'}, (X ⟶ Y) → X = Y) (G : D' ⥤ C) :
    P ⋙ fixLift hD' G = fixLift hD (P ⋙ G) :=
  CategoryTheory.Functor.ext (fun _ => rfl) (fun _ _ _ => VarCat.fixed_hom_ext _ _)

/-- Hagino, Lemma 2.1.15 (1) for `u = −`, on products: `(e_{a,w})⁻ = e_{−•a,−•w}`. -/
theorem coerceF_negPi (a w : Fin n → Var) (h : a ≤ w)
    (h' : (fun j => Var.neg * a j) ≤ fun j => Var.neg * w j) :
    coerceF (C := C) a w h ⋙ negPi a = negPi w ⋙ (coerceF _ _ h').op :=
  congrArg (fun T => Functor.pi T ⋙ piOp _)
    (funext fun j => VarCat.embed_negF (C := C) (a j) (w j) (h j) (h' j))

/-- Negating twice is the identity, up to the coercion along `w = − • − • w`. -/
theorem negPi_op_negPi (w : Fin n → Var) (h : (fun j => Var.neg * (Var.neg * w j)) ≤ w) :
    negPi (C := C) w ⋙ (negPi (fun j => Var.neg * w j)).op = coerceF _ w h ⋙ opOp _ :=
  congrArg (fun T => Functor.pi T ⋙ piOp _ ⋙ (piOp _).op)
    (funext fun j => VarCat.negF_negF (C := C) (w j) (h j))

/-- Coercing `Gᵘ|_{a}` to a larger varity `w` gives `Gᵘ|_{w}`. -/
theorem coerceF_argFunctor {V : Fin n → Var} (G : MixedFunctor C V) :
    (u : Var) → (a w : Fin n → Var) → (h : a ≤ w) → (ha : ∀ j, u * V j ≤ a j) →
      (hw : ∀ j, u * V j ≤ w j) →
      coerceF a w h ⋙ argFunctor G u a ha = argFunctor G u w hw
  | .pos, a, w, h, ha, hw => by
    rw [argFunctor_pos, argFunctor_pos, ← Functor.assoc, coerceF_comp_coerce]
  | .neg, a, w, h, ha, hw => by
    rw [argFunctor_neg, argFunctor_neg, ← Functor.assoc,
      coerceF_negPi a w h (fun j => Var.mul_le_mul_left' (h j) _), Functor.assoc,
      ← Functor.assoc (coerceF _ _ _).op, ← functor_comp_op, coerceF_comp_coerce]
  | .fixed, a, w, h, ha, hw => by
    rw [argFunctor_fixed, argFunctor_fixed, ← Functor.assoc, coerceF_comp,
      ← coerceF_comp _ (fun j => Var.collapse (w j)) w (fun j => Var.collapse_le (w j))
        (fun j => Var.collapse_mono (h j)),
      Functor.assoc, comp_fixLift _ (collapse_pi_hom_eq w), coerceF_comp_coerce]
  | .free, _, _, _, _, _ => toFree_unique _

/-- Hagino, Lemma 2.1.15 (3), in the form `e_{u,v} ∘ Gᵛ|_{w} = Gᵘ|_{w}` for `u ⊑ v`. -/
theorem argFunctor_embed {V : Fin n → Var} (G : MixedFunctor C V) :
    (u v : Var) → (w : Fin n → Var) → (huv : u ≤ v) → (hv : ∀ j, v * V j ≤ w j) →
      (hu : ∀ j, u * V j ≤ w j) →
      argFunctor G v w hv ⋙ VarCat.embed u v huv = argFunctor G u w hu
  | .free, _, _, _, _, _ => toFree_unique _
  | .pos, .pos, _, _, _, _ => rfl
  | .neg, .neg, _, _, _, _ => rfl
  | .fixed, .fixed, _, _, _, _ => rfl
  | .pos, .fixed, w, huv, hv, hu => by
    rw [argFunctor_fixed, argFunctor_pos,
      ← coerceF_comp_coerce G (fun j => Var.collapse (w j)) w
        (fun j => Var.le_collapse_of_fixed_mul_le (hv j)) (fun j => Var.collapse_le (w j)),
      Functor.assoc, Functor.assoc]
    congr 1
    exact ext_of_discrete (collapse_pi_hom_eq w) (collapse_pi_hom_ext w) fun _ => rfl
  | .neg, .fixed, w, huv, hv, hu => by
    rw [← coerceF_argFunctor G .neg (fun j => Var.collapse (w j)) w
      (fun j => Var.collapse_le (w j))
      (fun j => Var.neg_mul_le_collapse_of_fixed_mul_le (hv j)), argFunctor_fixed,
      Functor.assoc]
    congr 1
    refine ext_of_discrete (collapse_pi_hom_eq w) (collapse_pi_hom_ext w) fun X => ?_
    exact congrArg G.obj (funext fun j =>
      (VarCat.embedObj_negObj (V j) (Var.collapse (w j)) _ _ (X j)).symm)
  | .pos, .neg, _, huv, _, _ => absurd huv (by decide)
  | .pos, .free, _, huv, _, _ => absurd huv (by decide)
  | .neg, .pos, _, huv, _, _ => absurd huv (by decide)
  | .neg, .free, _, huv, _, _ => absurd huv (by decide)
  | .fixed, .pos, _, huv, _, _ => absurd huv (by decide)
  | .fixed, .neg, _, huv, _, _ => absurd huv (by decide)
  | .fixed, .free, _, huv, _, _ => absurd huv (by decide)

/-- Hagino, Lemma 2.1.15 (7) for `u = −`: `(Gᶜ|_{w})⁻ = G^{−•c}|_{−•w}`. -/
theorem argFunctor_negF {V : Fin n → Var} (G : MixedFunctor C V) :
    (c : Var) → (w : Fin n → Var) → (h : ∀ j, c * V j ≤ w j) →
      (h' : ∀ j, (Var.neg * c) * V j ≤ Var.neg * w j) →
      argFunctor G c w h ⋙ VarCat.negF c = negPi w ⋙ (argFunctor G (Var.neg * c) _ h').op
  | .pos, w, h, h' => by
    have h₁ : (fun j => Var.neg * (Var.neg * w j)) ≤ w := fun j => Var.neg_mul_neg_mul_le (w j)
    have h₂ : V ≤ fun j => Var.neg * (Var.neg * w j) := fun j =>
      (Var.le_of_pos_mul_le (h j)).trans (Var.le_neg_mul_neg_mul (w j))
    -- The two sides have types that agree only up to `− • + = −`, so we cannot chain them in a
    -- `calc`; we meet in the middle instead.
    have s₁ : argFunctor G .pos w h ⋙ VarCat.negF .pos =
        ((coerceF _ w h₁ ⋙ G.coerce _ h₂) ⋙ VarCat.posEquiv.inverse) ⋙ VarCat.negF .pos := by
      rw [coerceF_comp_coerce]; rfl
    have s₂ : (negPi w ⋙ (negPi _).op) ⋙ (G.coerce _ h₂).op.op ⋙ VarCat.negEquivOp.inverse.op =
        (coerceF _ w h₁ ⋙ opOp _) ⋙ (G.coerce _ h₂).op.op ⋙ VarCat.negEquivOp.inverse.op := by
      rw [negPi_op_negPi]
    exact s₁.trans s₂.symm
  | .neg, w, h, h' => rfl
  | .fixed, w, h, h' => by
    have hcw : (fun j => Var.collapse (w j)) ≤ w := fun j => Var.collapse_le (w j)
    have hV : V ≤ fun j => Var.collapse (w j) := fun j => Var.le_collapse_of_fixed_mul_le (h j)
    have hV' : V ≤ fun j => Var.collapse (Var.neg * w j) := fun j =>
      Var.le_collapse_of_fixed_mul_le (h' j)
    have h₁ : (fun j => Var.neg * Var.collapse (w j)) ≤ fun j => Var.neg * w j :=
      fun j => Var.mul_le_mul_left' (Var.collapse_le (w j)) _
    have h₂ : (fun j => Var.collapse (Var.neg * w j)) ≤ fun j => Var.neg * Var.collapse (w j) :=
      fun j => Var.collapse_neg_mul_le (w j)
    have key : fixLift (collapse_pi_hom_eq w) (G.coerce _ hV) ⋙ VarCat.negF .fixed =
        negPi (fun j => Var.collapse (w j)) ⋙
          (coerceF _ _ h₂ ⋙ fixLift (collapse_pi_hom_eq (fun j => Var.neg * w j))
            (G.coerce _ hV')).op := by
      refine ext_of_discrete (collapse_pi_hom_eq w) (collapse_pi_hom_ext w) fun X => ?_
      refine congrArg (fun Y => Opposite.op (G.obj Y)) (funext fun j => ?_)
      exact (VarCat.embedObj_negObj (V j) (Var.collapse (w j))
          (Var.le_neg_mul_collapse_of_fixed_mul_le (h j)) (hV j) (X j)).symm.trans
        (Functor.congr_obj (VarCat.embed_comp (C := C) _ _ _ (h₂ j) (hV' j)) _).symm
    have s₂ : negPi w ⋙ (coerceF _ _ (h₂.trans h₁) ⋙
          fixLift (collapse_pi_hom_eq (fun j => Var.neg * w j)) (G.coerce _ hV')).op =
        (coerceF _ w hcw ⋙ negPi (fun j => Var.collapse (w j))) ⋙
          (coerceF _ _ h₂ ⋙ fixLift (collapse_pi_hom_eq (fun j => Var.neg * w j))
            (G.coerce _ hV')).op := by
      rw [coerceF_negPi _ w hcw h₁, ← coerceF_comp _ _ _ h₁ h₂]
      rfl
    exact (congrArg (coerceF _ w hcw ⋙ ·) key).trans s₂.symm
  | .free, w, h, h' => CategoryTheory.Functor.ext (fun _ => rfl) (fun _ _ _ => rfl)

section Composite

variable {W : Fin n → Fin l → Var} (H : ∀ i, MixedFunctor C (W i))

/-- `Hᵢ^{aᵢ}|_{w}` followed by the coercion `e_{a',a}`: Lemma 2.1.15 (3) on products. -/
theorem pi'_argFunctor_coerceF (a a' : Fin n → Var) (w : Fin l → Var) (h : a' ≤ a)
    (ha : ∀ i j, a i * W i j ≤ w j) (ha' : ∀ i j, a' i * W i j ≤ w j) :
    Functor.pi' (fun i => argFunctor (H i) (a i) w (ha i)) ⋙ coerceF a' a h =
      Functor.pi' (fun i => argFunctor (H i) (a' i) w (ha' i)) :=
  congrArg Functor.pi' (funext fun i => argFunctor_embed (H i) (a' i) (a i) w (h i) (ha i) (ha' i))

/-- `coerceF_argFunctor` on products. -/
theorem coerceF_pi'_argFunctor (c : Fin n → Var) (a w : Fin l → Var) (h : a ≤ w)
    (ha : ∀ i j, c i * W i j ≤ a j) (hw : ∀ i j, c i * W i j ≤ w j) :
    coerceF a w h ⋙ Functor.pi' (fun i => argFunctor (H i) (c i) a (ha i)) =
      Functor.pi' (fun i => argFunctor (H i) (c i) w (hw i)) :=
  congrArg Functor.pi' (funext fun i => coerceF_argFunctor (H i) (c i) a w h (ha i) (hw i))

/-- `argFunctor_negF` on products. -/
theorem pi'_argFunctor_negPi (a : Fin n → Var) (w : Fin l → Var)
    (ha : ∀ i j, a i * W i j ≤ w j) (ha' : ∀ i j, (Var.neg * a i) * W i j ≤ Var.neg * w j) :
    Functor.pi' (fun i => argFunctor (H i) (a i) w (ha i)) ⋙ negPi a =
      negPi w ⋙ (Functor.pi' (fun i => argFunctor (H i) (Var.neg * a i) _ (ha' i))).op :=
  congrArg (fun T => Functor.pi' T ⋙ piOp _)
    (funext fun i => argFunctor_negF (H i) (a i) w (ha i) (ha' i))

/-- `Hᵢ^{aᵢ}|_{w}` followed by `G` coerced to `a` is `G[H₁, …, Hₙ]` at `w`. -/
theorem pi'_argFunctor_coerce {V : Fin n → Var} (G : MixedFunctor C V) (a : Fin n → Var)
    (w : Fin l → Var) (hVa : V ≤ a) (ha : ∀ i j, a i * W i j ≤ w j)
    (hw : V ᵥ* Matrix.of W ≤ w) :
    Functor.pi' (fun i => argFunctor (H i) (a i) w (ha i)) ⋙ G.coerce a hVa = comp G H w hw := by
  rw [coerce_def, ← Functor.assoc,
    pi'_argFunctor_coerceF H a V w hVa ha
      (fun i j => (Var.le_vecMul V (Matrix.of W) i j).trans (hw j))]
  rfl

/-- Coercing a composite is composing at the larger varity. -/
theorem comp_coerce {V : Fin n → Var} (G : MixedFunctor C V) (b w : Fin l → Var)
    (hb : V ᵥ* Matrix.of W ≤ b) (h : b ≤ w) :
    (comp G H b hb).coerce w h = comp G H w (hb.trans h) :=
  congrArg (· ⋙ G) (coerceF_pi'_argFunctor H V b w h _ _)

/-- The core of Prop 2.1.16, for one argument `G` of variance `c`:
`G^c|_{a} ∘ ⟨H₁^{a₁}|_{w}, …⟩ = (G[H₁, …, Hₙ])^c|_{w}`. -/
theorem pi'_argFunctor_argFunctor {V : Fin n → Var} (G : MixedFunctor C V) (b : Fin l → Var)
    (hb : V ᵥ* Matrix.of W ≤ b) (a : Fin n → Var) (w : Fin l → Var)
    (ha : ∀ i j, a i * W i j ≤ w j) :
    (c : Var) → (hc : ∀ i, c * V i ≤ a i) → (hc' : ∀ j, c * b j ≤ w j) →
      Functor.pi' (fun i => argFunctor (H i) (a i) w (ha i)) ⋙ argFunctor G c a hc =
        argFunctor (comp G H b hb) c w hc'
  | .pos, hc, hc' => by
    rw [argFunctor_pos, argFunctor_pos, ← Functor.assoc,
      pi'_argFunctor_coerce H G a w _ ha (hb.trans fun j => Var.le_of_pos_mul_le (hc' j)),
      comp_coerce]
  | .neg, hc, hc' => by
    have ha' : ∀ i j, (Var.neg * a i) * W i j ≤ Var.neg * w j := fun i j => by
      rw [mul_assoc]; exact Var.mul_le_mul_left' (ha i j) _
    rw [argFunctor_neg, argFunctor_neg, ← Functor.assoc, pi'_argFunctor_negPi H a w ha ha',
      Functor.assoc, ← Functor.assoc (Functor.pi' _).op, ← functor_comp_op,
      pi'_argFunctor_coerce H G _ _ _ ha'
        (hb.trans fun j => Var.le_neg_mul_of_neg_mul_le (hc' j)),
      comp_coerce]
  | .fixed, hc, hc' => by
    have ha' : ∀ i j, Var.collapse (a i) * W i j ≤ Var.collapse (w j) :=
      fun i j => Var.collapse_mul_le (ha i j)
    rw [argFunctor_fixed, argFunctor_fixed, ← Functor.assoc,
      pi'_argFunctor_coerceF H a _ w (fun i => Var.collapse_le (a i)) ha
        (fun i j => (Var.mul_le_mul_right' (Var.collapse_le (a i)) _).trans (ha i j)),
      ← coerceF_pi'_argFunctor H _ (fun j => Var.collapse (w j)) w
        (fun j => Var.collapse_le (w j)) ha',
      Functor.assoc, comp_fixLift _ (collapse_pi_hom_eq w),
      pi'_argFunctor_coerce H G _ _ _ ha'
        (hb.trans fun j => Var.le_collapse_of_fixed_mul_le (hc' j)),
      comp_coerce]
  | .free, _, _ => toFree_unique _

end Composite

/-- Hagino, Prop 2.1.16: the composition of mixed variant functors is associative,
`(F[G₁, …, Gₘ])[H₁, …, Hₙ] = F[G₁[H₁, …, Hₙ], …, Gₘ[H₁, …, Hₙ]]`.

The paper composes at the computed varities `a = u ᵥ* V` and `b = V ᵥ* W`; here they may be any
varities above these, and the composite is taken at any `w` above both computed varities. -/
theorem comp_comp {u : Fin m → Var} (F : MixedFunctor C u) {V : Fin m → Fin n → Var}
    (G : ∀ k, MixedFunctor C (V k)) {W : Fin n → Fin l → Var} (H : ∀ i, MixedFunctor C (W i))
    (a : Fin n → Var) (ha : u ᵥ* Matrix.of V ≤ a)
    (b : Fin m → Fin l → Var) (hb : ∀ k, V k ᵥ* Matrix.of W ≤ b k)
    (w : Fin l → Var) (hw : a ᵥ* Matrix.of W ≤ w) (hw' : u ᵥ* Matrix.of b ≤ w) :
    comp (comp F G a ha) H w hw = comp F (fun k => comp (G k) H (b k) (hb k)) w hw' :=
  congrArg (fun T => Functor.pi' T ⋙ F) (funext fun k =>
    pi'_argFunctor_argFunctor H (G k) (b k) (hb k) a w
      (fun i j => (Var.le_vecMul a (Matrix.of W) i j).trans (hw j)) (u k)
      (fun i => (Var.le_vecMul u (Matrix.of V) k i).trans (ha i))
      (fun j => (Var.le_vecMul u (Matrix.of b) k j).trans (hw' j)))

end MixedFunctor

namespace FExp

open MixedFunctor

variable {Γ : FSig} {n m : ℕ}

/-- Hagino, Prop 2.1.18: the functor denoted by `K[L₁, …, Lₙ]` is `ξK[ξL₁, …, ξLₙ]`. Syntactic
substitution of functorial expressions is composition of the functors they denote. -/
theorem interp_subst (ξ : (F : Γ.Sym) → MixedFunctor C (Γ.varity F)) (K : FExp Γ n)
    (L : Fin n → FExp Γ m) :
    (K.subst L).interp ξ =
      comp (K.interp ξ) (fun i => (L i).interp ξ) _ (varity_subst K L).ge := by
  induction K with
  | var i =>
    have h₁ : ∀ j, (var i : FExp Γ n).varity i * (L i).varity j ≤ (L i).varity j := by
      simp
    have h₂ : ∀ j, Var.pos * (L i).varity j ≤ (L i).varity j := fun j => le_of_eq (one_mul _)
    have e := argFunctor_embed ((L i).interp ξ) .pos ((var i : FExp Γ n).varity i) (L i).varity
      (one_le_varity_var (Γ := Γ) i) h₁ h₂
    have s : (L i).interp ξ =
        (argFunctor ((L i).interp ξ) _ _ h₁ ⋙ VarCat.embed .pos _ (one_le_varity_var (Γ := Γ) i)) ⋙
          VarCat.posEquiv.functor := by
      rw [e, argFunctor_pos, coerce_self]; rfl
    exact s
  | app F E ih =>
    simp only [subst_app, interp_app, ih]
    exact (comp_comp (ξ F) _ _ _ le_rfl (fun k => ((E k).subst L).varity)
      (fun k => (varity_subst (E k) L).ge) _ _ _).symm

end FExp

end CPL
