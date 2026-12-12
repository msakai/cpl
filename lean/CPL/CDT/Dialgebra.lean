module

public import Mathlib.CategoryTheory.Limits.Shapes.IsTerminal
public import Mathlib.CategoryTheory.Products.Basic
public import Mathlib.CategoryTheory.Opposites

/-!
# F,G-dialgebras and the functors `Left` and `Right` (Hagino, Section 3.1)

* `Dialgebra F G` is the category `DAlg(F, G)` of `F,G`-dialgebras (Def 3.1.2).
* `LeftAt F G A` is an initial object `⟨Left[F, G](A), η_A⟩` of `DAlg(F(·, A), G(·, A))`, and
  `RightAt F G A` is a final object `⟨Right[F, G](A), ε_A⟩` (Def 3.1.3).
* `leftFunctor` and `rightFunctor` extend `Left` and `Right` to functors (Prop 3.1.4).

## Variances of the parameters

For `Left`, as in the paper, `F : C × D ⥤ E` is covariant and `G : C × Dᵒᵖ ⥤ E` is contravariant
in the parameter, and `Left[F, G]` is a functor `D ⥤ C`.

For `Right` the paper keeps the same variances and obtains a functor `D⁻ → C`. We swap them
instead: `F : C × Dᵒᵖ ⥤ E` and `G : C × D ⥤ E`, so that `Right[F, G]` is a functor `D ⥤ C`.
This is the paper's statement with `D` replaced by `Dᵒᵖ`, and it is what Prop 3.1.5 needs
(`λ(X, Y). Y` must be covariant in `Y`). See `docs/deviations.md` (D10).
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits Opposite

universe v₁ v₂ v₃ u₁ u₂ u₃

variable {C : Type u₁} [Category.{v₁} C] {D : Type u₂} [Category.{v₂} D]
variable {E : Type u₃} [Category.{v₃} E]

/-- Hagino, Def 3.1.2: an `F,G`-dialgebra is a `C` object `A` with an `E` morphism
`F(A) → G(A)`. -/
structure Dialgebra (F G : C ⥤ E) where
  /-- The underlying object `A`. -/
  carrier : C
  /-- The structure morphism `F(A) → G(A)`. -/
  str : F.obj carrier ⟶ G.obj carrier

namespace Dialgebra

variable {F G : C ⥤ E}

/-- Hagino, Def 3.1.2: a morphism of dialgebras `⟨A, f⟩ → ⟨B, g⟩` is a `C` morphism
`h : A → B` with `G(h) ∘ f = g ∘ F(h)`. -/
@[ext]
structure Hom (X Y : Dialgebra F G) where
  /-- The underlying morphism. -/
  hom : X.carrier ⟶ Y.carrier
  comm : X.str ≫ G.map hom = F.map hom ≫ Y.str

attribute [reassoc] Hom.comm

/-- Hagino, Def 3.1.2: the category `DAlg(F, G)`. -/
instance category : Category (Dialgebra F G) where
  Hom := Hom
  id X := ⟨𝟙 _, by simp⟩
  comp f g := ⟨f.hom ≫ g.hom, by simp [Hom.comm_assoc, Hom.comm]⟩

@[ext]
theorem hom_ext {X Y : Dialgebra F G} {f g : X ⟶ Y} (h : f.hom = g.hom) : f = g :=
  Hom.ext h

@[simp]
theorem id_hom (X : Dialgebra F G) : (𝟙 X : X ⟶ X).hom = 𝟙 X.carrier :=
  rfl

@[simp]
theorem comp_hom {X Y Z : Dialgebra F G} (f : X ⟶ Y) (g : Y ⟶ Z) :
    (f ≫ g).hom = f.hom ≫ g.hom :=
  rfl

/-- The commutation condition of a morphism of `DAlg(F, G)`, stated for `X ⟶ Y`. -/
@[reassoc]
theorem comm' {X Y : Dialgebra F G} (f : X ⟶ Y) : X.str ≫ G.map f.hom = F.map f.hom ≫ Y.str :=
  f.comm

/-- Build a morphism of `DAlg(F, G)` from a `C` morphism satisfying the condition. -/
abbrev homMk {X Y : Dialgebra F G} (h : X.carrier ⟶ Y.carrier)
    (w : X.str ≫ G.map h = F.map h ≫ Y.str) : X ⟶ Y :=
  ⟨h, w⟩

end Dialgebra

open Prod

/-- Merging two images of morphisms of a product category under a functor. -/
@[reassoc]
theorem map_mkHom_comp {C' : Type*} [Category C'] (K : C × C' ⥤ E) {X Y Z : C} {P Q R : C'}
    (a : X ⟶ Y) (b : P ⟶ Q) (c : Y ⟶ Z) (d : Q ⟶ R) :
    K.map (a ×ₘ b) ≫ K.map (c ×ₘ d) = K.map ((a ≫ c) ×ₘ (b ≫ d)) := by
  rw [← K.map_comp]; rfl

/-- The two components of a morphism of a product category commute under a functor. -/
@[reassoc]
theorem map_mkHom_swap {C' : Type*} [Category C'] (K : C × C' ⥤ E) {X Y : C} {P Q : C'}
    (a : X ⟶ Y) (b : P ⟶ Q) :
    K.map (𝟙 X ×ₘ b) ≫ K.map (a ×ₘ 𝟙 Q) = K.map (a ×ₘ 𝟙 P) ≫ K.map (𝟙 Y ×ₘ b) := by
  simp only [map_mkHom_comp, Category.id_comp, Category.comp_id]

/-- `K(·, A) : C ⥤ E` for `K : C × C' ⥤ E`. (Mathlib's `Prod.sectL C A ⋙ K` is the same functor,
but `sectL` is not reducible, which breaks `rw` on the structure morphisms of dialgebras.) -/
abbrev param {C' : Type*} [Category C'] (K : C × C' ⥤ E) (A : C') : C ⥤ E where
  obj X := K.obj (X, A)
  map h := K.map (h ×ₘ 𝟙 A)
  map_id X := by rw [← prod_id]; exact K.map_id _
  map_comp f g := by rw [map_mkHom_comp, Category.comp_id]

/-! ## Left -/

section Left

variable (F : C × D ⥤ E) (G : C × Dᵒᵖ ⥤ E)

/-- The category `DAlg(F(·, A), G(·, A))` of Def 3.1.3. -/
abbrev LDAlg (A : D) : Type _ :=
  Dialgebra (param F A) (param G (op A))

/-- Hagino, Def 3.1.3: `⟨Left[F, G](A), η_A⟩`, an initial object of
`DAlg(F(·, A), G(·, A))`. -/
structure LeftAt (A : D) where
  /-- The initial dialgebra `⟨Left(A), η_A⟩`. -/
  alg : LDAlg F G A
  /-- Its initiality. -/
  isInitial : IsInitial alg

variable {F G}

namespace LeftAt

variable {A B : D}

/-- `Left(A)`. -/
abbrev obj (L : LeftAt F G A) : C := L.alg.carrier

/-- `η_A : F(Left(A), A) → G(Left(A), A)`. -/
abbrev eta (L : LeftAt F G A) : F.obj (L.obj, A) ⟶ G.obj (L.obj, op A) := L.alg.str

/-- The `DAlg(F(·, A), G(·, A))` object `⟨Left(B), G(I, f) ∘ η_B ∘ F(I, f)⟩` used in the proof
of Prop 3.1.4. -/
abbrev pull (f : A ⟶ B) (L : LeftAt F G B) : LDAlg F G A :=
  ⟨L.obj, F.map (𝟙 L.obj ×ₘ f) ≫ L.eta ≫ G.map (𝟙 L.obj ×ₘ f.op)⟩

/-- The morphism out of `Left(A)` given by initiality. -/
def desc (L : LeftAt F G A) (X : LDAlg F G A) : L.obj ⟶ X.carrier :=
  (L.isInitial.to X).hom

@[reassoc]
theorem desc_comm (L : LeftAt F G A) (X : LDAlg F G A) :
    L.eta ≫ G.map (L.desc X ×ₘ 𝟙 (op A)) = F.map (L.desc X ×ₘ 𝟙 A) ≫ X.str :=
  (L.isInitial.to X).comm

/-- Uniqueness of the morphism out of `Left(A)`. -/
theorem desc_unique (L : LeftAt F G A) (X : LDAlg F G A) (h : L.obj ⟶ X.carrier)
    (w : L.eta ≫ G.map (h ×ₘ 𝟙 (op A)) = F.map (h ×ₘ 𝟙 A) ≫ X.str) : h = L.desc X :=
  congrArg Dialgebra.Hom.hom (L.isInitial.hom_ext (Dialgebra.homMk (X := L.alg) h w) _)

end LeftAt

variable (L : ∀ A, LeftAt F G A)

/-- Hagino, Prop 3.1.4: `Left[F, G](f) : Left(A) → Left(B)` for `f : A → B`. -/
def leftMap {A B : D} (f : A ⟶ B) : (L A).obj ⟶ (L B).obj :=
  (L A).desc ((L B).pull f)

/-- Hagino, Prop 3.1.4: the condition characterizing `Left(f)`,
`G(Left(f), I) ∘ η_A = G(I, f) ∘ η_B ∘ F(Left(f), f)`. -/
@[reassoc]
theorem leftMap_comm {A B : D} (f : A ⟶ B) :
    (L A).eta ≫ G.map (leftMap L f ×ₘ 𝟙 (op A)) =
      F.map (leftMap L f ×ₘ f) ≫ (L B).eta ≫ G.map (𝟙 (L B).obj ×ₘ f.op) := by
  rw [leftMap, LeftAt.desc_comm, map_mkHom_comp_assoc, Category.comp_id, Category.id_comp]

/-- Hagino, Prop 3.1.4: `Left(f)` is the unique morphism satisfying `leftMap_comm`. -/
theorem leftMap_unique {A B : D} (f : A ⟶ B) (h : (L A).obj ⟶ (L B).obj)
    (w : (L A).eta ≫ G.map (h ×ₘ 𝟙 (op A)) =
      F.map (h ×ₘ f) ≫ (L B).eta ≫ G.map (𝟙 (L B).obj ×ₘ f.op)) :
    h = leftMap L f :=
  (L A).desc_unique ((L B).pull f) h
    (by rw [w, map_mkHom_comp_assoc, Category.comp_id, Category.id_comp])

theorem leftMap_id (A : D) : leftMap L (𝟙 A) = 𝟙 (L A).obj := by
  refine (leftMap_unique L (𝟙 A) _ ?_).symm
  simp only [op_id, ← prod_id, Functor.map_id, Category.comp_id, Category.id_comp]

theorem leftMap_comp {A B B' : D} (f : A ⟶ B) (g : B ⟶ B') :
    leftMap L (f ≫ g) = leftMap L f ≫ leftMap L g := by
  refine (leftMap_unique L (f ≫ g) _ ?_).symm
  calc _ = (L A).eta ≫ G.map (leftMap L f ×ₘ 𝟙 (op A)) ≫
        G.map (leftMap L g ×ₘ 𝟙 (op A)) := by rw [map_mkHom_comp, Category.id_comp]
    _ = F.map (leftMap L f ×ₘ f) ≫ (L B).eta ≫ G.map (𝟙 (L B).obj ×ₘ f.op) ≫
        G.map (leftMap L g ×ₘ 𝟙 (op A)) := by rw [leftMap_comm_assoc]
    _ = F.map (leftMap L f ×ₘ f) ≫ (L B).eta ≫ G.map (leftMap L g ×ₘ 𝟙 (op B)) ≫
        G.map (𝟙 (L B').obj ×ₘ f.op) := by rw [map_mkHom_swap]
    _ = F.map (leftMap L f ×ₘ f) ≫ F.map (leftMap L g ×ₘ g) ≫ (L B').eta ≫
        G.map (𝟙 (L B').obj ×ₘ g.op) ≫ G.map (𝟙 (L B').obj ×ₘ f.op) := by
      rw [leftMap_comm_assoc]
    _ = _ := by simp only [map_mkHom_comp_assoc, map_mkHom_comp, Category.id_comp, op_comp]

/-- Hagino, Prop 3.1.4: `Left[F, G]` is a functor `D → C`. -/
abbrev leftFunctor : D ⥤ C where
  obj A := (L A).obj
  map f := leftMap L f
  map_id := leftMap_id L
  map_comp := leftMap_comp L

@[simp]
theorem leftFunctor_obj (A : D) : (leftFunctor L).obj A = (L A).obj :=
  rfl

@[simp]
theorem leftFunctor_map {A B : D} (f : A ⟶ B) : (leftFunctor L).map f = leftMap L f :=
  rfl

end Left

/-! ## Right -/

section Right

variable (F : C × Dᵒᵖ ⥤ E) (G : C × D ⥤ E)

/-- The category `DAlg(F(·, A), G(·, A))` of Def 3.1.3, for `Right`. -/
abbrev RDAlg (A : D) : Type _ :=
  Dialgebra (param F (op A)) (param G A)

/-- Hagino, Def 3.1.3: `⟨Right[F, G](A), ε_A⟩`, a final object of
`DAlg(F(·, A), G(·, A))`. -/
structure RightAt (A : D) where
  /-- The final dialgebra `⟨Right(A), ε_A⟩`. -/
  alg : RDAlg F G A
  /-- Its finality. -/
  isTerminal : IsTerminal alg

variable {F G}

namespace RightAt

variable {A B : D}

/-- `Right(A)`. -/
abbrev obj (R : RightAt F G A) : C := R.alg.carrier

/-- `ε_A : F(Right(A), A) → G(Right(A), A)`. -/
abbrev eps (R : RightAt F G A) : F.obj (R.obj, op A) ⟶ G.obj (R.obj, A) := R.alg.str

/-- The `DAlg(F(·, B), G(·, B))` object `⟨Right(A), G(I, f) ∘ ε_A ∘ F(I, f)⟩` used in the proof
of Prop 3.1.4 (dual). -/
abbrev push (f : A ⟶ B) (R : RightAt F G A) : RDAlg F G B :=
  ⟨R.obj, F.map (𝟙 R.obj ×ₘ f.op) ≫ R.eps ≫ G.map (𝟙 R.obj ×ₘ f)⟩

/-- The morphism into `Right(A)` given by finality. -/
def lift (R : RightAt F G A) (X : RDAlg F G A) : X.carrier ⟶ R.obj :=
  (R.isTerminal.from X).hom

@[reassoc]
theorem lift_comm (R : RightAt F G A) (X : RDAlg F G A) :
    X.str ≫ G.map (R.lift X ×ₘ 𝟙 A) = F.map (R.lift X ×ₘ 𝟙 (op A)) ≫ R.eps :=
  (R.isTerminal.from X).comm

/-- Uniqueness of the morphism into `Right(A)`. -/
theorem lift_unique (R : RightAt F G A) (X : RDAlg F G A) (h : X.carrier ⟶ R.obj)
    (w : X.str ≫ G.map (h ×ₘ 𝟙 A) = F.map (h ×ₘ 𝟙 (op A)) ≫ R.eps) : h = R.lift X :=
  congrArg Dialgebra.Hom.hom (R.isTerminal.hom_ext (Dialgebra.homMk (Y := R.alg) h w) _)

end RightAt

variable (R : ∀ A, RightAt F G A)

/-- Hagino, Prop 3.1.4 (dual): `Right[F, G](f) : Right(A) → Right(B)` for `f : A → B`. -/
def rightMap {A B : D} (f : A ⟶ B) : (R A).obj ⟶ (R B).obj :=
  (R B).lift ((R A).push f)

/-- Hagino, Prop 3.1.4 (dual): the condition characterizing `Right(f)`,
`G(Right(f), f) ∘ ε_A ∘ F(I, f) = ε_B ∘ F(Right(f), I)`. -/
@[reassoc]
theorem rightMap_comm {A B : D} (f : A ⟶ B) :
    F.map (𝟙 (R A).obj ×ₘ f.op) ≫ (R A).eps ≫ G.map (rightMap R f ×ₘ f) =
      F.map (rightMap R f ×ₘ 𝟙 (op B)) ≫ (R B).eps := by
  rw [rightMap, ← RightAt.lift_comm, Category.assoc, Category.assoc, map_mkHom_comp,
    Category.id_comp, Category.comp_id]

/-- Hagino, Prop 3.1.4 (dual): `Right(f)` is the unique morphism satisfying `rightMap_comm`. -/
theorem rightMap_unique {A B : D} (f : A ⟶ B) (h : (R A).obj ⟶ (R B).obj)
    (w : F.map (𝟙 (R A).obj ×ₘ f.op) ≫ (R A).eps ≫ G.map (h ×ₘ f) =
      F.map (h ×ₘ 𝟙 (op B)) ≫ (R B).eps) :
    h = rightMap R f :=
  (R B).lift_unique ((R A).push f) h (by rw [← w, Category.assoc, Category.assoc,
    map_mkHom_comp, Category.id_comp, Category.comp_id])

theorem rightMap_id (A : D) : rightMap R (𝟙 A) = 𝟙 (R A).obj := by
  refine (rightMap_unique R (𝟙 A) _ ?_).symm
  simp only [op_id, ← prod_id, Functor.map_id, Category.comp_id, Category.id_comp]

theorem rightMap_comp {A B B' : D} (f : A ⟶ B) (g : B ⟶ B') :
    rightMap R (f ≫ g) = rightMap R f ≫ rightMap R g := by
  refine (rightMap_unique R (f ≫ g) _ ?_).symm
  calc
    _ = F.map (𝟙 (R A).obj ×ₘ g.op) ≫ F.map (𝟙 (R A).obj ×ₘ f.op) ≫ (R A).eps ≫
        G.map (rightMap R f ×ₘ f) ≫ G.map (rightMap R g ×ₘ g) := by
      simp only [map_mkHom_comp_assoc, map_mkHom_comp, Category.id_comp, op_comp]
    _ = F.map (𝟙 (R A).obj ×ₘ g.op) ≫ F.map (rightMap R f ×ₘ 𝟙 (op B)) ≫ (R B).eps ≫
        G.map (rightMap R g ×ₘ g) := by rw [rightMap_comm_assoc]
    _ = F.map (rightMap R f ×ₘ 𝟙 (op B')) ≫ F.map (𝟙 (R B).obj ×ₘ g.op) ≫ (R B).eps ≫
        G.map (rightMap R g ×ₘ g) := by rw [map_mkHom_swap_assoc]
    _ = F.map (rightMap R f ×ₘ 𝟙 (op B')) ≫ F.map (rightMap R g ×ₘ 𝟙 (op B')) ≫
        (R B').eps := by rw [rightMap_comm]
    _ = _ := by rw [map_mkHom_comp_assoc, Category.comp_id]

/-- Hagino, Prop 3.1.4 (dual): `Right[F, G]` is a functor `D → C` (see the module docstring
for the variances). -/
abbrev rightFunctor : D ⥤ C where
  obj A := (R A).obj
  map f := rightMap R f
  map_id := rightMap_id R
  map_comp := rightMap_comp R

@[simp]
theorem rightFunctor_obj (A : D) : (rightFunctor R).obj A = (R A).obj :=
  rfl

@[simp]
theorem rightFunctor_map {A B : D} (f : A ⟶ B) : (rightFunctor R).map f = rightMap R f :=
  rfl

end Right

end CPL
