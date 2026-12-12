module

public import CPL.CDT.Dialgebra
public import Mathlib.CategoryTheory.Adjunction.Basic

/-!
# Left and right adjoints as `Left` and `Right` (Hagino, Prop 3.1.5)

For a functor `U : C ⥤ D`:

* `Left[λ(X, Y). Y, λ(X, Y). U(X)]` is a left adjoint of `U` (`leftAdjunction`), and
* `Right[λ(X, Y). U(X), λ(X, Y). Y]` is a right adjoint of `U` (`rightAdjunction`).

Conversely, a left (right) adjoint of `U` gives the initial (final) dialgebras
(`leftAtOfAdjunction`, `rightAtOfAdjunction`), so `Left`/`Right` exist exactly when the adjoints
do.
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits Opposite Prod

universe v₁ v₂ u₁ u₂

variable {C : Type u₁} [Category.{v₁} C] {D : Type u₂} [Category.{v₂} D]

/-! ## Left adjoints -/

section Left

variable {U : C ⥤ D}

/-- The data `⟨Left(A), η_A⟩` of Prop 3.1.5 (left adjoint case): `F = λ(X, Y). Y` and
`G = λ(X, Y). U(X)`. -/
abbrev LeftAdjAt (U : C ⥤ D) (A : D) : Type _ :=
  LeftAt (CategoryTheory.Prod.snd C D) (CategoryTheory.Prod.fst C Dᵒᵖ ⋙ U) A

/-- The dialgebra `⟨X, f⟩` of `DAlg(F(·, A), G(·, A))` for `f : A → U(X)`. -/
abbrev leftAlg {A : D} {X : C} (f : A ⟶ U.obj X) :
    LDAlg (CategoryTheory.Prod.snd C D) (CategoryTheory.Prod.fst C Dᵒᵖ ⋙ U) A :=
  ⟨X, f⟩

variable (L : ∀ A, LeftAdjAt U A)

/-! The conditions of `LeftAt` and `leftMap`, restated with the functors `λ(X, Y). Y` and
`λ(X, Y). U(X)` evaluated. -/

theorem leftAdj_desc_comm {A : D} {X : C} (f : A ⟶ U.obj X) :
    (L A).eta ≫ U.map ((L A).desc (leftAlg f)) = f :=
  ((L A).desc_comm (leftAlg f)).trans (Category.id_comp f)

theorem leftAdj_desc_unique {A : D} {X : C} (f : A ⟶ U.obj X) (h : (L A).obj ⟶ X)
    (w : (L A).eta ≫ U.map h = f) : h = (L A).desc (leftAlg f) :=
  (L A).desc_unique (leftAlg f) h (w.trans (Category.id_comp f).symm)

theorem leftAdj_leftMap_comm {A B : D} (f : A ⟶ B) :
    (L A).eta ≫ U.map (leftMap L f) = f ≫ (L B).eta := by
  refine (leftMap_comm L f).trans ?_
  change f ≫ (L B).eta ≫ U.map (𝟙 (L B).obj) = f ≫ (L B).eta
  exact (congrArg (fun x => f ≫ (L B).eta ≫ x) (U.map_id _)).trans
    (congrArg (f ≫ ·) (Category.comp_id _))

/-- The bijection `C(Left(A), X) ≅ D(A, U(X))`, `h ↦ U(h) ∘ η_A`. -/
def leftHomEquiv (A : D) (X : C) : ((L A).obj ⟶ X) ≃ (A ⟶ U.obj X) where
  toFun h := (L A).eta ≫ U.map h
  invFun f := (L A).desc (leftAlg f)
  left_inv h := (leftAdj_desc_unique L _ h rfl).symm
  right_inv f := leftAdj_desc_comm L f

theorem leftHomEquiv_apply {A : D} {X : C} (h : (L A).obj ⟶ X) :
    leftHomEquiv L A X h = (L A).eta ≫ U.map h :=
  rfl

theorem leftHomEquiv_symm_apply {A : D} {X : C} (f : A ⟶ U.obj X) :
    (leftHomEquiv L A X).symm f = (L A).desc (leftAlg f) :=
  rfl

/-- Hagino, Prop 3.1.5: `Left[λ(X, Y). Y, λ(X, Y). U(X)]` is a left adjoint of `U`. -/
def leftAdjunction : leftFunctor L ⊣ U :=
  Adjunction.mkOfHomEquiv
    { homEquiv := leftHomEquiv L
      homEquiv_naturality_left_symm := fun {A B X} f g => by
        refine (leftAdj_desc_unique L (f ≫ g) _ ?_).symm
        change (L A).eta ≫ U.map (leftMap L f ≫ (L B).desc (leftAlg g)) = f ≫ g
        rw [U.map_comp, reassoc_of% (leftAdj_leftMap_comm L f), leftAdj_desc_comm]
      homEquiv_naturality_right := fun {A X Y} f g => by
        change (L A).eta ≫ U.map (f ≫ g) = ((L A).eta ≫ U.map f) ≫ U.map g
        rw [U.map_comp, Category.assoc] }

/-- The unit of `leftAdjunction` is `η`. -/
theorem leftAdjunction_unit_app (A : D) : (leftAdjunction L).unit.app A = (L A).eta := by
  change (L A).eta ≫ U.map (𝟙 (L A).obj) = (L A).eta
  exact (congrArg ((L A).eta ≫ ·) (U.map_id _)).trans (Category.comp_id _)

section Converse

variable {Lf : D ⥤ C} (adj : Lf ⊣ U)

include adj in
theorem leftAdj_of_adj_comm {A : D} {X : C} (f : A ⟶ U.obj X) :
    adj.unit.app A ≫ U.map ((adj.homEquiv _ _).symm f) = 𝟙 A ≫ f := by
  exact ((adj.homEquiv_unit _ _ _).symm.trans (Equiv.apply_symm_apply _ _)).trans
    (Category.id_comp f).symm

include adj in
theorem leftAdj_of_adj_unique {A : D} {X : C} (f : A ⟶ U.obj X) (h : Lf.obj A ⟶ X)
    (w : adj.unit.app A ≫ U.map h = 𝟙 A ≫ f) : h = (adj.homEquiv _ _).symm f := by
  exact (Equiv.eq_symm_apply _).2
    ((adj.homEquiv_unit _ _ _).trans (w.trans (Category.id_comp f)))

/-- Hagino, Prop 3.1.5 (converse): a left adjoint of `U` gives `⟨Left(A), η_A⟩`. -/
def leftAtOfAdjunction (A : D) : LeftAdjAt U A where
  alg := leftAlg (adj.unit.app A)
  isInitial := IsInitial.ofUniqueHom
    (fun X => Dialgebra.homMk ((adj.homEquiv _ _).symm X.str) (leftAdj_of_adj_comm adj X.str))
    (fun X m => Dialgebra.hom_ext (leftAdj_of_adj_unique adj X.str m.hom m.comm))

end Converse

end Left

/-! ## Right adjoints -/

section Right

variable {U : C ⥤ D}

/-- The data `⟨Right(A), ε_A⟩` of Prop 3.1.5 (right adjoint case): `F = λ(X, Y). U(X)` and
`G = λ(X, Y). Y`. -/
abbrev RightAdjAt (U : C ⥤ D) (A : D) : Type _ :=
  RightAt (CategoryTheory.Prod.fst C Dᵒᵖ ⋙ U) (CategoryTheory.Prod.snd C D) A

/-- The dialgebra `⟨X, f⟩` of `DAlg(F(·, A), G(·, A))` for `f : U(X) → A`. -/
abbrev rightAlg {A : D} {X : C} (f : U.obj X ⟶ A) :
    RDAlg (CategoryTheory.Prod.fst C Dᵒᵖ ⋙ U) (CategoryTheory.Prod.snd C D) A :=
  ⟨X, f⟩

variable (R : ∀ A, RightAdjAt U A)

/-! The conditions of `RightAt` and `rightMap`, restated with the functors `λ(X, Y). U(X)` and
`λ(X, Y). Y` evaluated. -/

theorem rightAdj_lift_comm {X : C} {A : D} (f : U.obj X ⟶ A) :
    U.map ((R A).lift (rightAlg f)) ≫ (R A).eps = f :=
  ((R A).lift_comm (rightAlg f)).symm.trans (Category.comp_id f)

theorem rightAdj_lift_unique {X : C} {A : D} (f : U.obj X ⟶ A) (h : X ⟶ (R A).obj)
    (w : U.map h ≫ (R A).eps = f) : h = (R A).lift (rightAlg f) :=
  (R A).lift_unique (rightAlg f) h ((Category.comp_id f).trans w.symm)

theorem rightAdj_rightMap_comm {A B : D} (f : A ⟶ B) :
    (R A).eps ≫ f = U.map (rightMap R f) ≫ (R B).eps := by
  refine Eq.trans ?_ (rightMap_comm R f)
  change (R A).eps ≫ f = U.map (𝟙 (R A).obj) ≫ (R A).eps ≫ f
  exact ((congrArg (· ≫ (R A).eps ≫ f) (U.map_id _)).trans (Category.id_comp _)).symm

/-- The bijection `D(U(X), A) ≅ C(X, Right(A))`, whose inverse is `h ↦ ε_A ∘ U(h)`. -/
def rightHomEquiv (X : C) (A : D) : (U.obj X ⟶ A) ≃ (X ⟶ (R A).obj) where
  toFun f := (R A).lift (rightAlg f)
  invFun h := U.map h ≫ (R A).eps
  left_inv f := rightAdj_lift_comm R f
  right_inv h := (rightAdj_lift_unique R _ h rfl).symm

theorem rightHomEquiv_apply {X : C} {A : D} (f : U.obj X ⟶ A) :
    rightHomEquiv R X A f = (R A).lift (rightAlg f) :=
  rfl

theorem rightHomEquiv_symm_apply {X : C} {A : D} (h : X ⟶ (R A).obj) :
    (rightHomEquiv R X A).symm h = U.map h ≫ (R A).eps :=
  rfl

/-- Hagino, Prop 3.1.5: `Right[λ(X, Y). U(X), λ(X, Y). Y]` is a right adjoint of `U`. -/
def rightAdjunction : U ⊣ rightFunctor R :=
  Adjunction.mkOfHomEquiv
    { homEquiv := rightHomEquiv R
      homEquiv_naturality_left_symm := fun {X Y A} f g => by
        change U.map (f ≫ g) ≫ (R A).eps = U.map f ≫ U.map g ≫ (R A).eps
        rw [U.map_comp, Category.assoc]
      homEquiv_naturality_right := fun {X A B} f g => by
        refine (rightAdj_lift_unique R (f ≫ g) _ ?_).symm
        change U.map ((R A).lift (rightAlg f) ≫ rightMap R g) ≫ (R B).eps = f ≫ g
        rw [U.map_comp, Category.assoc, ← rightAdj_rightMap_comm,
          reassoc_of% (rightAdj_lift_comm R f)] }

/-- The counit of `rightAdjunction` is `ε`. -/
theorem rightAdjunction_counit_app (A : D) :
    (rightAdjunction R).counit.app A = (R A).eps := by
  change U.map (𝟙 (R A).obj) ≫ (R A).eps = (R A).eps
  exact (congrArg (· ≫ (R A).eps) (U.map_id _)).trans (Category.id_comp _)

section Converse

variable {Rf : D ⥤ C} (adj : U ⊣ Rf)

include adj in
theorem rightAdj_of_adj_comm {X : C} {A : D} (f : U.obj X ⟶ A) :
    f ≫ 𝟙 A = U.map (adj.homEquiv _ _ f) ≫ adj.counit.app A := by
  exact (Category.comp_id f).trans
    ((Equiv.symm_apply_apply _ _).symm.trans (adj.homEquiv_counit _ _ _))

include adj in
theorem rightAdj_of_adj_unique {X : C} {A : D} (f : U.obj X ⟶ A) (h : X ⟶ Rf.obj A)
    (w : f ≫ 𝟙 A = U.map h ≫ adj.counit.app A) : h = adj.homEquiv _ _ f := by
  exact (Equiv.symm_apply_eq _).1
    ((adj.homEquiv_counit _ _ _).trans (w.symm.trans (Category.comp_id f)))

/-- Hagino, Prop 3.1.5 (converse): a right adjoint of `U` gives `⟨Right(A), ε_A⟩`. -/
def rightAtOfAdjunction (A : D) : RightAdjAt U A where
  alg := rightAlg (adj.counit.app A)
  isTerminal := IsTerminal.ofUniqueHom
    (fun X => Dialgebra.homMk (adj.homEquiv _ _ X.str) (rightAdj_of_adj_comm adj X.str))
    (fun X m => Dialgebra.hom_ext (rightAdj_of_adj_unique adj X.str m.hom m.comm))

end Converse

end Right

end CPL
