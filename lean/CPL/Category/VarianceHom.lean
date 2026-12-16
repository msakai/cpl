module

public import CPL.Category.VarianceCat
public import CPL.Category.HEq

/-!
# Morphisms of `C^v` between objects of `C`

A morphism `X → Y` of `C^v` between objects `X, Y` of `C` is a morphism `v.src X Y → v.tgt X Y`
of `C` (an identity for `v = ⊤`, nothing for `v = ⊥`).

* `VarCat.ofHom` and `VarCat.toHom'` convert between the two, `VarCat.unC` is the inverse of
  `VarCat.ofC` on objects.
* `VarCat.ofHom_eqToHom`, `VarCat.ofHom_comp`: `ofHom` preserves identities and composition.
* `HEq` lemmas, one variance at a time, used to compare denotations.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-- The composite in `C^v` of `f : O(a) →ᵛ O(b)` and `g : O(b) →ᵛ O(c)`, as a morphism of `C`. -/
def Var.compHom {α : Type*} (O : α → C) : (v : Var) → {a b c : α} →
    (O (v.src a b) ⟶ O (v.tgt a b)) → (O (v.src b c) ⟶ O (v.tgt b c)) →
      (O (v.src a c) ⟶ O (v.tgt a c))
  | .neg, _, _, _, f, g => g ≫ f
  | .pos, _, _, _, f, g => f ≫ g
  | .free, _, _, _, f, g => f ≫ g
  | .fixed, _, _, _, f, g => f ≫ g

namespace VarCat

/-- A morphism `v.src X Y → v.tgt X Y` of `C` as a morphism `X → Y` of `C^v`: the morphism itself
for `v = +`, its opposite for `v = −`, the unique morphism for `v = ⊥`, and the identity for
`v = ⊤` (where `X = Y` is required). This is how the denotations of the arguments of
`F(e₁, …, eₖ)` are passed to `ξF` (Hagino, Def 2.4.10 (5)). -/
def ofHom : (v : Var) → {X Y : C} → (v.src X Y ⟶ v.tgt X Y) → (v = .fixed → X = Y) →
    (VarCat.ofC v X ⟶ VarCat.ofC v Y)
  | .pos, _, _, f, _ => f
  | .neg, _, _, f, _ => f
  | .free, _, _, _, _ => PUnit.unit
  | .fixed, _, _, _, h => ⟨⟨h rfl⟩⟩

/-- `ofHom` sends an `eqToHom` to an identity. -/
theorem ofHom_eqToHom (v : Var) {X : C} (p : v.src X X = v.tgt X X) (h : v = .fixed → X = X) :
    VarCat.ofHom v (eqToHom p) h = 𝟙 _ := by
  cases v <;> rfl

/-- `ofHom` preserves composition. -/
theorem ofHom_comp {α : Type*} (O : α → C) (v : Var) {a b c : α}
    (f : O (v.src a b) ⟶ O (v.tgt a b)) (g : O (v.src b c) ⟶ O (v.tgt b c))
    (h₁ : v = .fixed → O a = O b) (h₂ : v = .fixed → O b = O c)
    (h₃ : v = .fixed → O a = O c) :
    VarCat.ofHom v (X := O a) (Y := O b)
        (eqToHom (Var.src_map O _ _ _).symm ≫ f ≫ eqToHom (Var.tgt_map O _ _ _)) h₁ ≫
      VarCat.ofHom v (X := O b) (Y := O c)
        (eqToHom (Var.src_map O _ _ _).symm ≫ g ≫ eqToHom (Var.tgt_map O _ _ _)) h₂ =
      VarCat.ofHom v (X := O a) (Y := O c)
        (eqToHom (Var.src_map O _ _ _).symm ≫ Var.compHom O v f g ≫
          eqToHom (Var.tgt_map O _ _ _)) h₃ := by
  have key : ∀ {X Y Z : C} (p₁ : X = X) (p₂ : Y = Y) (p₃ : Y = Y) (p₄ : Z = Z) (p₅ : X = X)
      (p₆ : Z = Z) (f : X ⟶ Y) (g : Y ⟶ Z),
      (eqToHom p₁ ≫ f ≫ eqToHom p₂) ≫ eqToHom p₃ ≫ g ≫ eqToHom p₄ =
        eqToHom p₅ ≫ (f ≫ g) ≫ eqToHom p₆ := by
    intros; simp
  cases v
  · exact key _ _ _ _ _ _ f g
  · exact key _ _ _ _ _ _ g f
  · rfl
  · exact Subsingleton.elim _ _

theorem ofHom_heq (v : Var) {X Y X' Y' : C} (hX : X = X') (hY : Y = Y')
    {f : v.src X Y ⟶ v.tgt X Y} {f' : v.src X' Y' ⟶ v.tgt X' Y'} (hf : f ≍ f')
    (h : v = .fixed → X = Y) (h' : v = .fixed → X' = Y') :
    VarCat.ofHom v f h ≍ VarCat.ofHom v f' h' := by
  subst hX hY
  cases eq_of_heq hf
  rfl

/-- A morphism of `C^v` between objects of `C` as a morphism of `C` (`v ≠ ⊥`); the inverse of
`VarCat.ofHom`. -/
def toHom' : (v : Var) → v ≠ .free → {x y : C} → (VarCat.ofC v x ⟶ VarCat.ofC v y) →
    (v.src x y ⟶ v.tgt x y)
  | .pos, _, _, _, f => f
  | .neg, _, _, _, f => f
  | .fixed, _, _, _, f => eqToHom (VarCat.fixed_eq f)
  | .free, h, _, _, _ => absurd rfl h

theorem toHom'_heq (v : Var) (hv : v ≠ .free) (hv' : v = .pos ∨ v = .neg) {x y : C}
    (f : VarCat.ofC v x ⟶ VarCat.ofC v y) : VarCat.toHom' v hv f ≍ f := by
  rcases hv' with rfl | rfl <;> rfl

/-- An object of `C^v` as an object of `C` (`v ≠ ⊥`); the inverse of `VarCat.ofC`. -/
def unC : (v : Var) → v ≠ .free → VarCat C v → C
  | .pos, _, X => X
  | .neg, _, X => X
  | .fixed, _, X => X
  | .free, h, _ => absurd rfl h

omit [Category.{v₁} C] in
theorem ofC_unC (v : Var) (hv : v ≠ .free) (X : VarCat C v) :
    VarCat.ofC v (VarCat.unC v hv X) = X := by
  cases v
  · rfl
  · rfl
  · exact absurd rfl hv
  · rfl

omit [Category.{v₁} C] in
theorem unC_ofC (v : Var) (hv : v ≠ .free) (x : C) :
    VarCat.unC v hv (VarCat.ofC v x) = x := by
  cases v
  · rfl
  · rfl
  · exact absurd rfl hv
  · rfl

theorem eq_of_hom_fixed (v : Var) (hv : v = .fixed) {x y : C}
    (f : VarCat.ofC v x ⟶ VarCat.ofC v y) : x = y := by
  subst hv; exact VarCat.fixed_eq f


theorem id_heq (v : Var) (hv : v = .pos ∨ v = .neg) (x : C) :
    𝟙 (VarCat.ofC v x) ≍ 𝟙 x := by
  rcases hv with rfl | rfl <;> rfl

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

/-- The image under `e_{a,⊤}` of a morphism of `C^⊤` between objects coming from `C`. -/
theorem embed_fixed_map_heq' (a b : Var) (ha : a = .pos ∨ a = .neg) (hb : b = .fixed)
    (h : a ≤ b) {x y : C} {X Y : VarCat C b} (hX : X = ofC b x) (hY : Y = ofC b y)
    (f : X ⟶ Y) : (embed a b h).map f ≍ 𝟙 x := by
  subst hb hX hY
  exact embed_fixed_map_heq (C := C) a ha h f

end VarCat

end CPL
