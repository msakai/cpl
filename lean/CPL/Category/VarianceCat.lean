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
  inverse :=
    { obj := fun X => (X.unop : VarCat C .neg), map := fun f => (f.unop : VHom C .neg _ _) }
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

/-- `e_{v,v}` is the identity. -/
theorem embed_self (v : Var) : embed (C := C) v v le_rfl = 𝟭 _ := by
  cases v <;> rfl

/-- Embeddings compose: `e_{u,v} ∘ e_{v,w} = e_{u,w}`. -/
theorem embed_comp (u v w : Var) (h₁ : v ≤ w) (h₂ : u ≤ v) :
    embed (C := C) v w h₁ ⋙ embed u v h₂ = embed u w (h₂.trans h₁) := by
  cases u <;> cases v <;> cases w <;> first | rfl | (exfalso; revert h₁ h₂; decide)

/-- Objects of `C^v` seen as objects of `C^{− • v}`. -/
def negObj : (v : Var) → VarCat C v → VarCat C (.neg * v)
  | .pos, X => (X : C)
  | .neg, X => (X : C)
  | .free, _ => PUnit.unit
  | .fixed, X => (X : C)

/-- A morphism of `C^v` is a morphism of `C^{− • v}` in the other direction. -/
def negMap : (v : Var) → {X Y : VarCat C v} → (X ⟶ Y) → (negObj v Y ⟶ negObj v X)
  | .pos, _, _, f => (f : VHom C .pos _ _)
  | .neg, _, _, f => (f : VHom C .neg _ _)
  | .free, _, _, _ => PUnit.unit
  | .fixed, _, _, f => ⟨⟨(fixed_eq f).symm⟩⟩

theorem negMap_id : (v : Var) → (X : VarCat C v) → negMap v (𝟙 X) = 𝟙 (negObj v X)
  | .pos, _ => rfl
  | .neg, _ => rfl
  | .free, _ => rfl
  | .fixed, _ => rfl

theorem negMap_comp : (v : Var) → {X Y Z : VarCat C v} → (f : X ⟶ Y) → (g : Y ⟶ Z) →
    negMap v (f ≫ g) = negMap v g ≫ negMap v f
  | .pos, _, _, _, _, _ => rfl
  | .neg, _, _, _, _, _ => rfl
  | .free, _, _, _, _, _ => rfl
  | .fixed, _, _, _, _, _ => fixed_hom_ext _ _

/-- The isomorphism `C^v ≅ (C^{− • v})ᵒᵖ`, as a functor (Prop 2.1.4 with `u = −`, and
`(C^v)^− = (C^v)ᵒᵖ`). -/
def negF (v : Var) : VarCat C v ⥤ (VarCat C (.neg * v))ᵒᵖ where
  obj X := Opposite.op (negObj v X)
  map f := (negMap v f).op
  map_id X := by rw [negMap_id]; rfl
  map_comp f g := by rw [negMap_comp]; rfl

/-- Hagino, Lemma 2.1.15 (1) for `w = −`: `(e_{a,w})^− = e_{−•a,−•w}`. -/
theorem embed_negF (a w : Var) (h : a ≤ w) (h' : Var.neg * a ≤ Var.neg * w) :
    embed (C := C) a w h ⋙ negF a = negF w ⋙ (embed _ _ h').op := by
  cases a <;> cases w <;> rfl

/-- Negating twice is the identity, up to the embedding `C^v → C^{− • − • v}`. -/
theorem negF_negF (v : Var) (h : Var.neg * (Var.neg * v) ≤ v) :
    negF (C := C) v ⋙ (negF (.neg * v)).op = embed _ v h ⋙ opOp _ := by
  cases v <;> rfl

/-- `C^{collapse v}` is discrete: a morphism is an equality. -/
theorem collapse_hom_eq : (v : Var) → {X Y : VarCat C (Var.collapse v)} → (X ⟶ Y) → X = Y
  | .fixed, _, _, f => fixed_eq f
  | .pos, _, _, _ => rfl
  | .neg, _, _, _ => rfl
  | .free, _, _, _ => rfl

/-- `C^{collapse v}` has at most one morphism between two objects. -/
theorem collapse_hom_ext : (v : Var) → {X Y : VarCat C (Var.collapse v)} → (f g : X ⟶ Y) → f = g
  | .fixed, _, _, f, g => fixed_hom_ext f g
  | .pos, _, _, _, _ => rfl
  | .neg, _, _, _, _ => rfl
  | .free, _, _, _, _ => rfl

omit [Category.{v₁} C] in
/-- Embedding into `C^u` after moving to `C^{− • c}` is embedding into `C^u` directly from
`C^c`. -/
theorem embedObj_negObj (u c : Var) (h₁ : u ≤ Var.neg * c) (h₂ : u ≤ c) (X : VarCat C c) :
    embedObj u (.neg * c) h₁ (negObj c X) = embedObj u c h₂ X := by
  cases u <;> cases c <;> first | rfl | (exfalso; revert h₁ h₂; decide)

omit [Category.{v₁} C] in
/-- Embeddings compose, on objects. -/
theorem embedObj_embedObj (u v w : Var) (h₁ : u ≤ v) (h₂ : v ≤ w) (X : VarCat C w) :
    embedObj u v h₁ (embedObj v w h₂ X) = embedObj u w (h₁.trans h₂) X := by
  cases u <;> cases v <;> cases w <;> first | rfl | (exfalso; revert h₁ h₂; decide)

/-- An object of `C` as an object of `C^v` (the image under `e_{v,⊤}`; the unique object for
`v = ⊥`). -/
def ofC (v : Var) (X : C) : VarCat C v := embedObj v .fixed le_top X

omit [Category.{v₁} C] in
@[simp] theorem embedObj_ofC (u v : Var) (h : u ≤ v) (X : C) :
    embedObj u v h (ofC v X) = ofC u X :=
  embedObj_embedObj u v .fixed h le_top X

omit [Category.{v₁} C] in
@[simp] theorem negObj_ofC (v : Var) (X : C) : negObj v (ofC v X) = ofC (.neg * v) X := by
  cases v <;> rfl

section map

universe v₂ u₂ v₃ u₃

variable {D : Type u₂} [Category.{v₂} D] {E : Type u₃} [Category.{v₃} E]

/-- `T^v : C^v → D^v` for a functor `T : C → D`, on objects. -/
def mapObj (T : C ⥤ D) : (v : Var) → VarCat C v → VarCat D v
  | .pos, X => T.obj X
  | .neg, X => T.obj X
  | .free, _ => PUnit.unit
  | .fixed, X => T.obj X

/-- `T^v : C^v → D^v` for a functor `T : C → D`, on morphisms. -/
def mapHom (T : C ⥤ D) : (v : Var) → {X Y : VarCat C v} → (X ⟶ Y) →
    (mapObj T v X ⟶ mapObj T v Y)
  | .pos, _, _, f => T.map (homPos f)
  | .neg, _, _, f => T.map (homNeg f)
  | .free, _, _, _ => PUnit.unit
  | .fixed, _, _, f => ⟨⟨congrArg T.obj (fixed_eq f)⟩⟩

/-- `T^v : C^v → D^v` for a functor `T : C → D` (used in Hagino, Def 2.3.3). -/
def map (T : C ⥤ D) (v : Var) : VarCat C v ⥤ VarCat D v where
  obj := mapObj T v
  map := mapHom T v
  map_id := by
    cases v <;> intro X
    · exact T.map_id (X := (X : C))
    · exact T.map_id (X := (X : C))
    · rfl
    · rfl
  map_comp := by
    cases v <;> intro X Y Z f g
    · exact T.map_comp (X := (X : C)) (Y := (Y : C)) (Z := (Z : C)) f g
    · exact T.map_comp (X := (Z : C)) (Y := (Y : C)) (Z := (X : C)) g f
    · rfl
    · exact fixed_hom_ext _ _

theorem map_id (v : Var) : map (𝟭 C) v = 𝟭 _ := by
  cases v <;> rfl

theorem map_comp (T : C ⥤ D) (T' : D ⥤ E) (v : Var) : map (T ⋙ T') v = map T v ⋙ map T' v := by
  cases v <;> rfl

@[simp] theorem map_obj_ofC (T : C ⥤ D) (v : Var) (X : C) :
    (map T v).obj (ofC v X) = ofC v (T.obj X) := by
  cases v <;> rfl

end map

end VarCat

end CPL
