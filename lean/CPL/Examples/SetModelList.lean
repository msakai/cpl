module

public import CPL.Examples.SetModelConat

/-!
# `list` in sets (Hagino, Section 3.3.5)

In every model of the declarations of Figure 3.1 in the category of types, `list(A)` is the set
of finite lists `List A`, with `nil` the empty list and `cons(a, l) = a :: l`:
`CPL.Examples.SetModel.listEquiv`.

The declaration is `left object list(X) with prl is nil: 1 → list; cons: prod(X, list) → list`.
The functor `Y ↦ prod(A, Y)` is the model's `prod`; its action on morphisms is given by the
naturality of the projections (`DeclSem.rightProjP_natural`, from Prop 3.4.4).
-/

@[expose] public section

namespace CPL.Examples.SetModel

open CategoryTheory Limits CPL DeclSem DomainEq CDT.Library CPL.Examples.DomainEq

universe u

/-! ## Binary products in `Type` -/

/-- In `Type`, an object with the universal property of a product of `A` and `B` is `A × B`. -/
noncomputable def prodEquivOfUniversal {A B G : Type u} (p₁ : G ⟶ A) (p₂ : G ⟶ B)
    (hU : ∀ (T : Type u) (f : T ⟶ A) (g : T ⟶ B), ∃! h : T ⟶ G, h ≫ p₁ = f ∧ h ≫ p₂ = g) :
    G ≃ A × B where
  toFun x := (p₁ x, p₂ x)
  invFun := (hU (A × B) (TypeCat.ofHom Prod.fst) (TypeCat.ofHom Prod.snd)).choose
  left_inv x := by
    have := (hU G p₁ p₂).unique (y₁ := TypeCat.ofHom (fun x => (p₁ x, p₂ x)) ≫
        (hU (A × B) (TypeCat.ofHom Prod.fst) (TypeCat.ofHom Prod.snd)).choose) (y₂ := 𝟙 G)
      ⟨by rw [Category.assoc, (hU _ _ _).choose_spec.1.1]; rfl,
        by rw [Category.assoc, (hU _ _ _).choose_spec.1.2]; rfl⟩
      ⟨Category.id_comp _, Category.id_comp _⟩
    exact ConcreteCategory.congr_hom this x
  right_inv y := Prod.ext
    (ConcreteCategory.congr_hom (hU _ (TypeCat.ofHom Prod.fst) (TypeCat.ofHom Prod.snd)).choose_spec.1.1 y)
    (ConcreteCategory.congr_hom (hU _ (TypeCat.ofHom Prod.fst) (TypeCat.ofHom Prod.snd)).choose_spec.1.2 y)

/-- Elements of a product are determined by their projections. -/
theorem prod_ext_of_universal {A B G : Type u} (p₁ : G ⟶ A) (p₂ : G ⟶ B)
    (hU : ∀ (T : Type u) (f : T ⟶ A) (g : T ⟶ B), ∃! h : T ⟶ G, h ≫ p₁ = f ∧ h ≫ p₂ = g)
    {x y : G} (h₁ : p₁ x = p₁ y) (h₂ : p₂ x = p₂ y) : x = y :=
  (prodEquivOfUniversal p₁ p₂ hU).injective (Prod.ext h₁ h₂)

variable (ξ : S₁₀.Assignment (Type u)) (hξ : ξ.Models theory)

/-! ## `prod(A, Y)` -/

/-- The declarations before `prod` in `seq`. -/
abbrev beforeProd : DeclSeq CSig.empty S₂ :=
  .cons one one_valid <| .cons zero zero_valid <| .nil _

include hξ in
theorem prod_models : (ξ.reduct afterProd.hom).Models
    (S₂.declEqs prod (beforeProd.noFree CSig.empty_noFree) prod_valid) :=
  DeclSeq.models_declEqs beforeProd prod prod_valid afterProd ξ hξ

theorem prod_extVar (i : Fin 2) : prod.extVar i = .pos := by fin_cases i <;> rfl

/-- `ξprod`. -/
abbrev prodF := (ξ.reduct afterProd.hom).fn (S₂.newSym prod)

/-- The declarations after `list` in `seq`. -/
abbrev afterList : DeclSeq S₇ S₁₀ := .cons inflist inflist_valid afterInflist

/-- The declarations before `list` in `seq`. -/
abbrev beforeList : DeclSeq CSig.empty S₆ :=
  .cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <|
  .cons coprod coprod_valid <| .cons exp exp_valid <| .cons nat nat_valid <| .nil _

theorem list_cod (i : Fin 2) : list.cod i = Decl.self := by fin_cases i <;> rfl

/-- The functor `Y ↦ (1, prod(A, Y))` of the declaration of `list`. -/
abbrev listF (A : Type u) : Type u ⥤ (Fin 2 → Type u) :=
  leftE list_valid (ξ.reduct afterList.hom) rfl ![A]

/-- The arguments `(A, Y)` of `prod` in `prod(A, Y)`. -/
def listArg (A Y : Type u) :
    {P : Par prod.extVar (Type u) // (listF ξ A).obj Y 1 = (prodF ξ).obj P} := ⟨_, rfl⟩

/-- The action of `Y ↦ (A, Y)` on morphisms. -/
def listMapArg (A : Type u) {Y Z : Type u} (h : Y ⟶ Z) :
    {φ : (listArg ξ A Y).1 ⟶ (listArg ξ A Z).1 // (listF ξ A).map h 1 = (prodF ξ).map φ} :=
  ⟨_, rfl⟩

/-- `pi1 : prod(A, Y) → A`. -/
noncomputable def listFst (A Y : Type u) : (listF ξ A).obj Y 1 ⟶ A :=
  rightProjP (ξ.reduct afterProd.hom) id prod_dom prod_cod (listArg ξ A Y).1 0

/-- `pi2 : prod(A, Y) → Y`. -/
noncomputable def listSnd (A Y : Type u) : (listF ξ A).obj Y 1 ⟶ Y :=
  rightProjP (ξ.reduct afterProd.hom) id prod_dom prod_cod (listArg ξ A Y).1 1

include hξ in
theorem list_universal₂ (A Y : Type u) (T : Type u) (f : T ⟶ A) (g : T ⟶ Y) :
    ∃! h : T ⟶ (listF ξ A).obj Y 1, h ≫ listFst ξ A Y = f ∧ h ≫ listSnd ξ A Y = g := by
  obtain ⟨h, hh, hu⟩ := rightProjP_universal _ prod_valid _ rfl (id : Fin 2 → Fin 2) prod_dom
    prod_cod (prod_models ξ hξ) (listArg ξ A Y).1 T
    (Fin.cases (motive := fun i => T ⟶ toCs (listArg ξ A Y).1 (id i)) f
      (Fin.cases (motive := fun i => T ⟶ toCs (listArg ξ A Y).1 (id i.succ)) g
        (fun i => i.elim0)))
  refine ⟨h, ⟨hh 0, hh 1⟩, fun h' hh' => hu h' fun i => ?_⟩
  fin_cases i
  · exact hh'.1
  · exact hh'.2

/-- In sets, `prod(A, Y)` is `A × Y`. -/
noncomputable def listPair (A Y : Type u) : (listF ξ A).obj Y 1 ≃ A × Y :=
  prodEquivOfUniversal (listFst ξ A Y) (listSnd ξ A Y) (list_universal₂ ξ hξ A Y)

include hξ in
theorem listPair_ext {A Y : Type u} {x y : (listF ξ A).obj Y 1}
    (h₁ : listFst ξ A Y x = listFst ξ A Y y) (h₂ : listSnd ξ A Y x = listSnd ξ A Y y) : x = y :=
  prod_ext_of_universal _ _ (list_universal₂ ξ hξ A Y) h₁ h₂

theorem listFst_pair (A Y : Type u) (a : A) (y : Y) :
    listFst ξ A Y ((listPair ξ hξ A Y).symm (a, y)) = a :=
  congrArg Prod.fst ((listPair ξ hξ A Y).apply_symm_apply (a, y))

theorem listSnd_pair (A Y : Type u) (a : A) (y : Y) :
    listSnd ξ A Y ((listPair ξ hξ A Y).symm (a, y)) = y :=
  congrArg Prod.snd ((listPair ξ hξ A Y).apply_symm_apply (a, y))

include hξ in
/-- `prod(I, h)` keeps the first component. -/
theorem list_map_fst (A : Type u) {Y Z : Type u} (h : Y ⟶ Z) (x : (listF ξ A).obj Y 1) :
    listFst ξ A Z ((listF ξ A).map h 1 x) = listFst ξ A Y x := by
  have := rightProjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) prod_dom prod_cod
    (prod_models ξ hξ) (listMapArg ξ A h).1 0 (prod_extVar 0) HEq.rfl
  rw [(listMapArg ξ A h).2]
  exact ConcreteCategory.congr_hom this x

include hξ in
/-- `prod(I, h)` applies `h` to the second component. -/
theorem list_map_snd (A : Type u) {Y Z : Type u} (h : Y ⟶ Z) (x : (listF ξ A).obj Y 1) :
    listSnd ξ A Z ((listF ξ A).map h 1 x) = h (listSnd ξ A Y x) := by
  have := rightProjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) prod_dom prod_cod
    (prod_models ξ hξ) (listMapArg ξ A h).1 1 (prod_extVar 1) HEq.rfl
  rw [(listMapArg ξ A h).2]
  exact ConcreteCategory.congr_hom this x

/-! ## Lists -/

theorem listF_obj_zero (A X : Type u) : (listF ξ A).obj X 0 = one₁ ξ :=
  congrArg (ξ.fn _).obj (funext fun j => j.elim0)

/-- The first summand `1` has a single element. -/
@[instance_reducible]
noncomputable def listF_unique (A X : Type u) : Unique ((listF ξ A).obj X 0) :=
  (listF_obj_zero ξ A X) ▸ oneUnique ξ hξ

/-- `nil : 1 → List A` and `cons : A × List A → List A`. -/
noncomputable def listAlphaSet (A : Type u) : ∀ i, (listF ξ A).obj (List A) i ⟶ List A
  | 0 => TypeCat.ofHom fun _ => []
  | 1 => TypeCat.ofHom fun p => listFst ξ A _ p :: listSnd ξ A _ p

theorem listAlphaSet_cons (A : Type u) (a : A) (l : List A) :
    listAlphaSet ξ A 1 ((listPair ξ hξ A (List A)).symm (a, l)) = a :: l := by
  show listFst ξ A _ _ :: listSnd ξ A _ _ = _
  rw [listFst_pair, listSnd_pair]

include hξ in
/-- Lists with `nil` and `cons` are an initial dialgebra: structural recursion. -/
theorem list_universal_set (A B : Type u) (f : ∀ i, (listF ξ A).obj B i ⟶ B) :
    ∃! h : List A ⟶ B, ∀ i, listAlphaSet ξ A i ≫ h = (listF ξ A).map h i ≫ f i := by
  let _ := listF_unique ξ hξ A B
  let z : B := f 0 default
  let c : A → B → B := fun a b => f 1 ((listPair ξ hξ A B).symm (a, b))
  have hmap : ∀ (h : List A ⟶ B) (a : A) (l : List A),
      (listF ξ A).map h 1 ((listPair ξ hξ A (List A)).symm (a, l)) =
        (listPair ξ hξ A B).symm (a, h l) := fun h a l =>
    listPair_ext ξ hξ (by rw [list_map_fst ξ hξ, listFst_pair, listFst_pair])
      (by rw [list_map_snd ξ hξ, listSnd_pair, listSnd_pair])
  let g : List A → B := fun l => List.rec z (fun a _ r => c a r) l
  refine ⟨TypeCat.ofHom g, fun i => ?_, fun h hh => ?_⟩
  · fin_cases i
    · ext x
      exact congrArg (f 0) (Subsingleton.elim _ _)
    · ext p
      obtain ⟨⟨a, l⟩, rfl⟩ := (listPair ξ hξ A (List A)).symm.surjective p
      show g (listAlphaSet ξ A 1 ((listPair ξ hξ A (List A)).symm (a, l))) =
        f 1 ((listF ξ A).map (TypeCat.ofHom g) 1 ((listPair ξ hξ A (List A)).symm (a, l)))
      rw [listAlphaSet_cons ξ hξ]
      exact (congrArg (f 1) (hmap (TypeCat.ofHom g) a l)).symm
  · ext l
    show h l = g l
    induction l with
    | nil =>
      let _ := listF_unique ξ hξ A (List A)
      exact (ConcreteCategory.congr_hom (hh 0) default).trans
        (congrArg (f 0) (Subsingleton.elim _ _))
    | cons a l ih =>
      have e := ConcreteCategory.congr_hom (hh 1) ((listPair ξ hξ A (List A)).symm (a, l))
      have e' : h (a :: l) = f 1 ((listPair ξ hξ A B).symm (a, h l)) := by
        rw [← listAlphaSet_cons ξ hξ, ← hmap]
        exact e
      exact e'.trans (congrArg (c a) ih)

/-- `ξlist(A)`. -/
abbrev list₁ (A : Type u) : Type u := Lobj (ξ.reduct afterList.hom) ![A]

/-- `ξnil : 1 → list(A)` and `ξcons : prod(A, list(A)) → list(A)`. -/
abbrev listAlpha (A : Type u) : ∀ i, (listF ξ A).obj (list₁ ξ A) i ⟶ list₁ ξ A :=
  leftAlpha list_valid (ξ.reduct afterList.hom) rfl list_cod ![A]

include hξ in
theorem list_universal (A B : Type u) (f : ∀ i, (listF ξ A).obj B i ⟶ B) :
    ∃! h : list₁ ξ A ⟶ B, ∀ i, listAlpha ξ A i ≫ h = (listF ξ A).map h i ≫ f i :=
  left_universal _ list_valid _ rfl list_cod
    (DeclSeq.models_declEqs beforeList list list_valid afterList ξ hξ) ![A] B f

/-- In sets, `list(A)` is the set of finite lists. -/
noncomputable def listIso (A : Type u) : list₁ ξ A ≅ List A :=
  leftIsoOfUniversal (listF ξ A) (listAlpha ξ A) (listAlphaSet ξ A) (list_universal ξ hξ A)
    (list_universal_set ξ hξ A)

/-- In sets, `list(A)` is the set of finite lists. -/
noncomputable def listEquiv (A : Type u) : list₁ ξ A ≃ List A := (listIso ξ hξ A).toEquiv

theorem listIso_comm (A : Type u) (i : Fin 2) :
    listAlpha ξ A i ≫ (listIso ξ hξ A).hom =
      (listF ξ A).map (listIso ξ hξ A).hom i ≫ listAlphaSet ξ A i :=
  leftIsoOfUniversal_comm (listF ξ A) (listAlpha ξ A) (listAlphaSet ξ A) (list_universal ξ hξ A)
    (list_universal_set ξ hξ A) i

/-- `nil` is the empty list. -/
theorem listEquiv_nil (A : Type u) (x : (listF ξ A).obj (list₁ ξ A) 0) :
    listEquiv ξ hξ A (listAlpha ξ A 0 x) = [] := by
  have h := ConcreteCategory.congr_hom (listIso_comm ξ hξ A 0) x
  exact h

/-- `cons(a, l)` is `a :: l`. -/
theorem listEquiv_cons (A : Type u) (p : (listF ξ A).obj (list₁ ξ A) 1) :
    listEquiv ξ hξ A (listAlpha ξ A 1 p) =
      listFst ξ A _ p :: listEquiv ξ hξ A (listSnd ξ A _ p) := by
  have e := ConcreteCategory.congr_hom (listIso_comm ξ hξ A 1) p
  exact e.trans (congrArg₂ List.cons (list_map_fst ξ hξ A _ p) (list_map_snd ξ hξ A _ p))

end CPL.Examples.SetModel
