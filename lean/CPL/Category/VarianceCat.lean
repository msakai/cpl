module

public import CPL.CSL.Variance
public import Mathlib.CategoryTheory.Opposites
public import Mathlib.CategoryTheory.Pi.Basic
public import Mathlib.CategoryTheory.EqToHom

/-!
# The categories `C^v` (Hagino, Def 2.1.2)

For a category `C` and a variance `v`:

* `C^+` is `C` itself,
* `C^−` is the opposite category,
* `C^⊥` is the one-point category,
* `C^⊤` has the objects of `C` and only identity morphisms.

`VarCat C v` implements `C^v`. Its objects are those of `C` except for `v = ⊥`, where there is a
single object. Its morphisms are given by `VHom`. All four categories have hom types in the same
universe as `C`, so a family of them indexed by `Fin n` forms a Mathlib `Pi` category. This is
what makes the mixed variant functors of `CPL.MixedFunctor` plain Mathlib functors.

We use our own type rather than Mathlib's `Opposite`/`Discrete`, so that:

* all four cases live in one family indexed by `Var` (Mathlib's `Discrete` has hom types in a
  different universe), and
* `C^−` and `C^⊤` share the object type of `C`, so moving an object between them needs no
  wrapping. We still provide the comparison with Mathlib's `Cᵒᵖ` (`VarCat.negEquivOp`).

The embedding `e_{u,v} : C^v → C^u` for `u ⊑ v` (Prop 2.1.7) is `VarCat.embed`.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable (C : Type u₁) [Category.{v₁} C]

/-- Hagino, Def 2.1.2: the objects of `C^v`. -/
def VarCat : Var → Type u₁
  | .pos => C
  | .neg => C
  | .free => PUnit
  | .fixed => C

/-- Hagino, Def 2.1.2: the morphisms of `C^v`. -/
def VHom : (v : Var) → VarCat C v → VarCat C v → Type v₁
  | .pos, X, Y => @Quiver.Hom C _ X Y
  | .neg, X, Y => @Quiver.Hom C _ Y X
  | .free, _, _ => PUnit
  | .fixed, X, Y => ULift (PLift (@Eq C X Y))

variable {C}

namespace VHom

/-- Identities of `C^v`. -/
def id : (v : Var) → (X : VarCat C v) → VHom C v X X
  | .pos, X => CategoryStruct.id (obj := C) X
  | .neg, X => CategoryStruct.id (obj := C) X
  | .free, _ => PUnit.unit
  | .fixed, _ => ⟨⟨rfl⟩⟩

/-- Composition in `C^v` (in diagrammatic order, like Mathlib's `≫`). -/
def comp : (v : Var) → {X Y Z : VarCat C v} → VHom C v X Y → VHom C v Y Z → VHom C v X Z
  | .pos, _, _, _, f, g => CategoryStruct.comp (obj := C) f g
  | .neg, _, _, _, f, g => CategoryStruct.comp (obj := C) g f
  | .free, _, _, _, _, _ => PUnit.unit
  | .fixed, _, _, _, f, g => ⟨⟨f.down.down.trans g.down.down⟩⟩

end VHom

instance VarCat.category (v : Var) : Category.{v₁} (VarCat C v) where
  Hom := VHom C v
  id := VHom.id v
  comp := VHom.comp v
  id_comp := by
    cases v <;> intro X Y f
    · exact Category.id_comp (obj := C) f
    · exact Category.comp_id (obj := C) f
    · rfl
    · obtain ⟨⟨_⟩⟩ := f; rfl
  comp_id := by
    cases v <;> intro X Y f
    · exact Category.comp_id (obj := C) f
    · exact Category.id_comp (obj := C) f
    · rfl
    · obtain ⟨⟨_⟩⟩ := f; rfl
  assoc := by
    cases v <;> intro W X Y Z f g h
    · exact Category.assoc (obj := C) f g h
    · exact (Category.assoc (obj := C) h g f).symm
    · rfl
    · rfl

namespace VarCat

/-- `C^⊤` has at most one morphism between two objects. -/
instance (X Y : VarCat C .fixed) : Subsingleton (X ⟶ Y) :=
  ⟨fun ⟨⟨_⟩⟩ ⟨⟨_⟩⟩ => rfl⟩

/-- `C^⊥` has exactly one morphism between two objects. -/
instance (X Y : VarCat C .free) : Subsingleton (X ⟶ Y) :=
  ⟨fun _ _ => rfl⟩

/-- Any two parallel morphisms of `C^⊤` are equal. -/
theorem fixed_hom_ext {X Y : VarCat C .fixed} (f g : X ⟶ Y) : f = g := Subsingleton.elim f g

/-- A morphism of `C^⊤` is an equality of objects. -/
theorem fixed_eq {X Y : VarCat C .fixed} (f : X ⟶ Y) : (X : C) = (Y : C) := f.down.down

/-- A morphism of `C^+` as a morphism of `C`. -/
def homPos {X Y : VarCat C .pos} (f : X ⟶ Y) : @Quiver.Hom C _ X Y := f

/-- A morphism of `C^−` as a morphism of `C` in the other direction. -/
def homNeg {X Y : VarCat C .neg} (f : X ⟶ Y) : @Quiver.Hom C _ Y X := f

/-- A morphism of `C` as a morphism of `C^+`. -/
def ofHomPos {X Y : C} (f : X ⟶ Y) : @Quiver.Hom (VarCat C .pos) _ X Y := f

/-- A morphism of `C` as a morphism of `C^−` in the other direction. -/
def ofHomNeg {X Y : C} (f : X ⟶ Y) : @Quiver.Hom (VarCat C .neg) _ Y X := f

@[simp] theorem homPos_id (X : VarCat C .pos) : homPos (𝟙 X) = 𝟙 (X : C) := rfl
@[simp] theorem homPos_comp {X Y Z : VarCat C .pos} (f : X ⟶ Y) (g : Y ⟶ Z) :
    homPos (f ≫ g) = homPos f ≫ homPos g := rfl
@[simp] theorem homNeg_id (X : VarCat C .neg) : homNeg (𝟙 X) = 𝟙 (X : C) := rfl
@[simp] theorem homNeg_comp {X Y Z : VarCat C .neg} (f : X ⟶ Y) (g : Y ⟶ Z) :
    homNeg (f ≫ g) = homNeg g ≫ homNeg f := rfl

/-- `C^+` is `C`. -/
def posEquiv : VarCat C .pos ≌ C where
  functor := { obj := fun X => (X : C), map := fun f => (f : _ ⟶ _) }
  inverse := { obj := fun X => (X : VarCat C .pos), map := fun f => (f : VHom C .pos _ _) }
  unitIso := Iso.refl _
  counitIso := Iso.refl _
  functor_unitIso_comp := fun _ => Category.comp_id (obj := C) _

/-- `C^−` is Mathlib's opposite category `Cᵒᵖ`. -/
def negEquivOp : VarCat C .neg ≌ Cᵒᵖ where
  functor := { obj := fun X => Opposite.op (X : C), map := fun f => (f : VHom C .neg _ _).op }
  inverse := { obj := fun X => (X.unop : VarCat C .neg), map := fun f => (f.unop : VHom C .neg _ _) }
  unitIso := Iso.refl _
  counitIso := Iso.refl _
  functor_unitIso_comp := fun _ => Category.id_comp _

/-- Hagino, Prop 2.1.7: the embedding `e_{u,v} : C^v → C^u` for `u ⊑ v`, on objects. -/
def embedObj : (u v : Var) → u ≤ v → VarCat C v → VarCat C u
  | .free, _, _, _ => PUnit.unit
  | .pos, .pos, _, X => X
  | .neg, .neg, _, X => X
  | .fixed, .fixed, _, X => X
  | .pos, .fixed, _, X => (X : C)
  | .neg, .fixed, _, X => (X : C)
  | .pos, .neg, h, _ => absurd h (by decide)
  | .pos, .free, h, _ => absurd h (by decide)
  | .neg, .pos, h, _ => absurd h (by decide)
  | .neg, .free, h, _ => absurd h (by decide)
  | .fixed, .pos, h, _ => absurd h (by decide)
  | .fixed, .neg, h, _ => absurd h (by decide)
  | .fixed, .free, h, _ => absurd h (by decide)

/-- Hagino, Prop 2.1.7: the embedding `e_{u,v} : C^v → C^u` for `u ⊑ v`, on morphisms. -/
def embedMap : (u v : Var) → (h : u ≤ v) → {X Y : VarCat C v} → (X ⟶ Y) →
    (embedObj u v h X ⟶ embedObj u v h Y)
  | .free, _, _, _, _, _ => PUnit.unit
  | .pos, .pos, _, _, _, f => f
  | .neg, .neg, _, _, _, f => f
  | .fixed, .fixed, _, _, _, f => f
  | .pos, .fixed, _, _, _, f => (eqToHom (fixed_eq f) : (_ : C) ⟶ _)
  | .neg, .fixed, _, _, _, f => (eqToHom (fixed_eq f).symm : (_ : C) ⟶ _)
  | .pos, .neg, h, _, _, _ => absurd h (by decide)
  | .pos, .free, h, _, _, _ => absurd h (by decide)
  | .neg, .pos, h, _, _, _ => absurd h (by decide)
  | .neg, .free, h, _, _, _ => absurd h (by decide)
  | .fixed, .pos, h, _, _, _ => absurd h (by decide)
  | .fixed, .neg, h, _, _, _ => absurd h (by decide)
  | .fixed, .free, h, _, _, _ => absurd h (by decide)

/-- Hagino, Prop 2.1.7: the embedding functor `e_{u,v} : C^v → C^u` for `u ⊑ v`. -/
def embed (u v : Var) (h : u ≤ v) : VarCat C v ⥤ VarCat C u where
  obj := embedObj u v h
  map := embedMap u v h
  map_id := by
    cases u <;> cases v <;> first | exact absurd h (by decide) | (intro X; rfl)
  map_comp := by
    cases u <;> cases v <;> first
      | exact absurd h (by decide)
      | intro X Y Z f g
        first
        | rfl
        | (obtain ⟨⟨h₁⟩⟩ := f; obtain ⟨⟨h₂⟩⟩ := g
           change (X : C) = Y at h₁; change (Y : C) = Z at h₂
           subst h₁ h₂; exact (Category.id_comp (obj := C) _).symm)

end VarCat

end CPL
