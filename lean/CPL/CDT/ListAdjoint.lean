module

public import CPL.Category.CCC
public import Mathlib.CategoryTheory.Limits.Shapes.IsTerminal

/-!
# Obscure categorical data types: the adjoints of `list` (Hagino §3.3.8)

The declaration of lists (§3.3.5)

```
left object list(X) with prl is
  nil: 1 → list
  cons: prod(X, list) → list
end object
```

is stated here, in a category with chosen finite products, as the structure `CPL.ListObj`.
Since `list` is a covariant functor (`list(f) = prl(nil, cons ∘ prod(f, I))`), CDT can declare its
left and right adjoints:

```
left object ladjlist(X) with ψ is            right object radjlist(X) with ψ' is
  α: X → list(ladjlist)                        α': list(radjlist) → X
end object                                   end object
```

We state their universal properties for a single object `A` (`CPL.LAdjList`, `CPL.RAdjList`) and
prove, in a cartesian closed category:

* Prop 3.3.8: `ladjlist(A)` is an initial object;
* Prop 3.3.9: if `radjlist(0)` exists, then all objects are isomorphic.

The proof of Prop 3.3.8 in the paper only checks that `0` makes the diagram of `ladjlist` commute,
which needs every `f : A → list(B)` to be `nil ∘ !`. We prove that this is the case whenever
`ladjlist(A)` exists (see `docs/deviations.md`, D12).
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits MonoidalCategory CartesianMonoidalCategory MonoidalClosed CCC

universe v u

variable {C : Type u} [Category.{v} C] [CartesianMonoidalCategory C]

/-- Hagino §3.3.5: the semantics of the declaration of `list`. -/
structure ListObj (C : Type u) [Category.{v} C] [CartesianMonoidalCategory C] where
  /-- The object `list(X)`. -/
  obj : C → C
  /-- `nil : 1 → list(X)`. -/
  nil : ∀ X : C, 𝟙_ C ⟶ obj X
  /-- `cons : prod(X, list(X)) → list(X)`. -/
  cons : ∀ X : C, X ⊗ obj X ⟶ obj X
  /-- The factorizer `prl`. -/
  prl : ∀ {X B : C}, (𝟙_ C ⟶ B) → (X ⊗ B ⟶ B) → (obj X ⟶ B)
  nil_prl : ∀ {X B : C} (f : 𝟙_ C ⟶ B) (g : X ⊗ B ⟶ B), nil X ≫ prl f g = f
  cons_prl : ∀ {X B : C} (f : 𝟙_ C ⟶ B) (g : X ⊗ B ⟶ B), cons X ≫ prl f g = X ◁ prl f g ≫ g
  prl_unique : ∀ {X B : C} (f : 𝟙_ C ⟶ B) (g : X ⊗ B ⟶ B) (h : obj X ⟶ B),
    nil X ≫ h = f → cons X ≫ h = X ◁ h ≫ g → h = prl f g

namespace ListObj

attribute [reassoc (attr := simp)] nil_prl cons_prl

variable (Ls : ListObj C)

/-- Hagino §3.3.5: `list(f) = prl(nil, cons ∘ prod(f, I))`. -/
def map {X Y : C} (f : X ⟶ Y) : Ls.obj X ⟶ Ls.obj Y :=
  Ls.prl (Ls.nil Y) (f ▷ Ls.obj Y ≫ Ls.cons Y)

/-- The one-element list `[*] = cons ∘ pair(I, nil) : 1 → list(1)`. -/
def single : 𝟙_ C ⟶ Ls.obj (𝟙_ C) := lift (𝟙 _) (Ls.nil _) ≫ Ls.cons _

/-- In a cartesian closed category, if `nil` and `[*]` agree after `! : A → 1`, then every
endomorphism fixes every morphism out of `A`. We fold `list(1)` into `exp(A, Y)`. -/
theorem comp_eq_self_of_nil_eq_single [MonoidalClosed C] {A : C}
    (e : toUnit A ≫ Ls.nil (𝟙_ C) = toUnit A ≫ Ls.single) {Y : C} (y : A ⟶ Y) (s : Y ⟶ Y) :
    y ≫ s = y := by
  let P := Ls.prl (curry (fst A (𝟙_ C) ≫ y)) (snd (𝟙_ C) _ ≫ (ihom A).map s)
  have h0 : Ls.nil _ ≫ P = curry (fst A (𝟙_ C) ≫ y) := Ls.nil_prl _ _
  have hs : Ls.single ≫ P = curry (fst A (𝟙_ C) ≫ y ≫ s) := by
    simp only [single, P, Category.assoc, cons_prl, lift_whiskerLeft_assoc, lift_snd_assoc,
      nil_prl, ← curry_natural_right]
  have e' : toUnit A ≫ curry (fst A (𝟙_ C) ≫ y) = toUnit A ≫ curry (fst A (𝟙_ C) ≫ y ≫ s) := by
    rw [← h0, ← hs, ← Category.assoc, e, Category.assoc]
  have := congrArg (fun m => lift (𝟙 A) m ≫ ev A Y) e'
  simp only [beta] at this
  simpa using this.symm

end ListObj

variable (Ls : ListObj C)

/-- Hagino §3.3.8: `ladjlist(A)`, the left object declared by `α : X → list(ladjlist)`, at an
object `A`. -/
structure LAdjList (A : C) where
  /-- The object `ladjlist(A)`. -/
  L : C
  /-- `α : A → list(ladjlist(A))`. -/
  α : A ⟶ Ls.obj L
  /-- The factorizer `ψ`. -/
  ψ : ∀ {B : C}, (A ⟶ Ls.obj B) → (L ⟶ B)
  α_map : ∀ {B : C} (f : A ⟶ Ls.obj B), α ≫ Ls.map (ψ f) = f
  ψ_unique : ∀ {B : C} (f : A ⟶ Ls.obj B) (h : L ⟶ B), α ≫ Ls.map h = f → h = ψ f

/-- Hagino §3.3.8: `radjlist(A)`, the right object declared by `α' : list(radjlist) → X`, at an
object `A`. -/
structure RAdjList (A : C) where
  /-- The object `radjlist(A)`. -/
  R : C
  /-- `α' : list(radjlist(A)) → A`. -/
  α : Ls.obj R ⟶ A
  /-- The factorizer `ψ'`. -/
  ψ : ∀ {B : C}, (Ls.obj B ⟶ A) → (B ⟶ R)
  map_α : ∀ {B : C} (f : Ls.obj B ⟶ A), Ls.map (ψ f) ≫ α = f
  ψ_unique : ∀ {B : C} (f : Ls.obj B ⟶ A) (h : B ⟶ R), Ls.map h ≫ α = f → h = ψ f

variable {Ls}

namespace LAdjList

variable [MonoidalClosed C] {A : C} (l : LAdjList Ls A)

include l in
/-- If `ladjlist(A)` exists, every morphism `A → list(B)` is `nil ∘ !`. -/
theorem eq_toUnit_nil {B : C} (u : A ⟶ Ls.obj B) : u = toUnit A ≫ Ls.nil B := by
  -- Morphisms `A → list(1)` correspond to morphisms `ladjlist(A) → 1`, so there is only one.
  have e : toUnit A ≫ Ls.nil (𝟙_ C) = toUnit A ≫ Ls.single := by
    rw [← l.α_map (toUnit A ≫ Ls.nil (𝟙_ C)), ← l.α_map (toUnit A ≫ Ls.single),
      toUnit_unique (l.ψ (toUnit A ≫ Ls.nil (𝟙_ C))) (l.ψ (toUnit A ≫ Ls.single))]
  have := Ls.comp_eq_self_of_nil_eq_single e u (toUnit _ ≫ Ls.nil B)
  rw [← this, comp_toUnit_assoc]

/-- Hagino, Prop 3.3.8: in a cartesian closed category, `ladjlist(A)` is an initial object. -/
def isInitial : IsInitial l.L :=
  IsInitial.ofUniqueHom (fun B => l.ψ (toUnit A ≫ Ls.nil B))
    (fun _ h => l.ψ_unique _ h (l.eq_toUnit_nil _))

end LAdjList

namespace RAdjList

/-- Hagino, Prop 3.3.9: with `radjlist(0)`, every object has a morphism to `0`
(`X → 1 → list(radjlist(0)) → 0`), hence is isomorphic to `0`. -/
noncomputable def isoInitial [MonoidalClosed C] {I : C} (hI : IsInitial I) (r : RAdjList Ls I)
    (X : C) : X ≅ I :=
  have : IsIso (toUnit X ≫ Ls.nil r.R ≫ r.α) := strict_initial hI _
  asIso (toUnit X ≫ Ls.nil r.R ≫ r.α)

/-- Hagino, Prop 3.3.9: with `radjlist(0)`, all objects are isomorphic. -/
noncomputable def iso [MonoidalClosed C] {I : C} (hI : IsInitial I) (r : RAdjList Ls I)
    (X Y : C) : X ≅ Y :=
  isoInitial hI r X ≪≫ (isoInitial hI r Y).symm

end RAdjList

end CPL
