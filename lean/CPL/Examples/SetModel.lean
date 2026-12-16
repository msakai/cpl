module

public import CPL.Examples.DomainEq
public import Mathlib.CategoryTheory.Limits.Types.Products
public import Mathlib.CategoryTheory.Limits.Types.Coproducts

/-!
# The standard declarations in sets (Hagino, Section 3.3)

In every model of the declarations of Figure 3.1 in the category of types (Lean's model of sets),
the declared objects are the usual sets, up to bijections compatible with the declared
morphisms:

* `1` is a singleton (`oneEquiv`) and `0` is empty (`zero_isEmpty`) (Section 3.3.1);
* `prod(A, B) ≃ A × B` and `coprod(A, B) ≃ A ⊕ B`, with `pi1`, `pi2`, `in1`, `in2` the projections
  and injections (Section 3.3.2);
* `nat ≃ ℕ`, with `zero` and `succ` (Section 3.3.4);
* Prop 3.3.3: `inflist(A) ≃ (ℕ → A)`, the infinite sequences, with `head s = s 0` and
  `tail s = (s 1, s 2, …)`.

`conat`, `list` and `exp` are in CPL/Examples/SetModelConat.lean, SetModelList.lean and
SetModelExp.lean: they need the action of `coprod` and `prod` on morphisms.

The proofs follow the paper: the concrete set has the universal property of the declared object
(for `nat` and `inflist`, as an initial or terminal dialgebra), and two objects with the same
universal property are isomorphic (`DomainEq.leftIsoOfUniversal`, `rightIsoOfUniversal`).
-/

@[expose] public section

namespace CPL.Examples.SetModel

open CategoryTheory Limits CPL DeclSem DomainEq CDT.Library CPL.Examples.DomainEq

universe u

variable (ξ : S₁₀.Assignment (Type u)) (hξ : ξ.Models theory)

/-- The declarations after `zero` in `seq`. -/
abbrev afterZero : DeclSeq S₂ S₁₀ := .cons prod prod_valid afterProd

/-- The declarations after `1` in `seq`. -/
abbrev afterOne : DeclSeq S₁ S₁₀ := .cons zero zero_valid afterZero

/-! ## `1` and `0` -/

/-- `ξ1`. -/
abbrev one₁ : Type u := oneObj (ξ.reduct afterOne.hom)

include hξ in
/-- Hagino, Section 3.3.1: `ξ1` is terminal. -/
noncomputable def one_isTerminal' : IsTerminal (one₁ ξ) :=
  one_isTerminal _ _ (DeclSeq.models_declEqs (.nil _) one one_valid afterOne ξ hξ)

/-- `ξ1` has a single element. -/
@[instance_reducible]
noncomputable def oneUnique : Unique (one₁ ξ) :=
  Types.isTerminalEquivUnique _ (one_isTerminal' ξ hξ)

/-- In sets, `1` is a singleton. -/
noncomputable def oneEquiv : one₁ ξ ≃ PUnit.{u + 1} :=
  @Equiv.ofUnique _ _ (oneUnique ξ hξ) _

/-- `ξ0`. -/
abbrev zero₁ : Type u := zeroObj (ξ.reduct afterZero.hom)

include hξ in
/-- In sets, `0` is empty. -/
theorem zero_isEmpty : IsEmpty (zero₁ ξ) :=
  (Types.initial_iff_empty _).1
    ⟨zero_isInitial _ _ (DeclSeq.models_declEqs (.cons one one_valid <| .nil _) zero zero_valid
      afterZero ξ hξ)⟩

/-! ## Products and coproducts -/

/-- `ξprod(A, B)`. -/
abbrev prod₁ (A B : Type u) : Type u := Lobj (ξ.reduct afterProd.hom) ![A, B]

/-- `ξpi1`, `ξpi2`. -/
abbrev pi₁ (A B : Type u) : prod₁ ξ A B ⟶ A := (prodFan (ξ.reduct afterProd.hom) A B).fst
abbrev pi₂ (A B : Type u) : prod₁ ξ A B ⟶ B := (prodFan (ξ.reduct afterProd.hom) A B).snd

/-- In sets, `prod(A, B)` is the cartesian product. -/
noncomputable def prodEquiv (A B : Type u) : prod₁ ξ A B ≃ A × B :=
  (IsLimit.conePointUniqueUpToIso (prod_isLimit_seq ξ hξ A B)
    (Types.binaryProductLimit A B)).toEquiv

theorem prodEquiv_fst (A B : Type u) (x : prod₁ ξ A B) : (prodEquiv ξ hξ A B x).1 = pi₁ ξ A B x := by
  have h := ConcreteCategory.congr_hom (IsLimit.conePointUniqueUpToIso_hom_comp (prod_isLimit_seq ξ hξ A B)
    (Types.binaryProductLimit A B) ⟨WalkingPair.left⟩) x
  exact h

theorem prodEquiv_snd (A B : Type u) (x : prod₁ ξ A B) : (prodEquiv ξ hξ A B x).2 = pi₂ ξ A B x := by
  have h := ConcreteCategory.congr_hom (IsLimit.conePointUniqueUpToIso_hom_comp (prod_isLimit_seq ξ hξ A B)
    (Types.binaryProductLimit A B) ⟨WalkingPair.right⟩) x
  exact h

/-- `ξcoprod(A, B)`. -/
abbrev coprod₁ (A B : Type u) : Type u := Lobj (ξ.reduct afterCoprod.hom) ![A, B]

/-- `ξin1`, `ξin2`. -/
abbrev in₁ (A B : Type u) : A ⟶ coprod₁ ξ A B := (coprodCofan (ξ.reduct afterCoprod.hom) A B).inl
abbrev in₂ (A B : Type u) : B ⟶ coprod₁ ξ A B := (coprodCofan (ξ.reduct afterCoprod.hom) A B).inr

/-- In sets, `coprod(A, B)` is the disjoint union. -/
noncomputable def coprodEquiv (A B : Type u) : coprod₁ ξ A B ≃ A ⊕ B :=
  (IsColimit.coconePointUniqueUpToIso (coprod_isColimit_seq ξ hξ A B)
    (Types.binaryCoproductColimit A B)).toEquiv

theorem coprodEquiv_in₁ (A B : Type u) (a : A) :
    coprodEquiv ξ hξ A B (in₁ ξ A B a) = .inl a :=
  ConcreteCategory.congr_hom (IsColimit.comp_coconePointUniqueUpToIso_hom
    (coprod_isColimit_seq ξ hξ A B) (Types.binaryCoproductColimit A B) ⟨WalkingPair.left⟩) a

theorem coprodEquiv_in₂ (A B : Type u) (b : B) :
    coprodEquiv ξ hξ A B (in₂ ξ A B b) = .inr b :=
  ConcreteCategory.congr_hom (IsColimit.comp_coconePointUniqueUpToIso_hom
    (coprod_isColimit_seq ξ hξ A B) (Types.binaryCoproductColimit A B) ⟨WalkingPair.right⟩) b

/-! ## Natural numbers -/

/-- The functor `X ↦ (1, X)` of the declaration of `nat`. -/
abbrev natF : Type u ⥤ (Fin 2 → Type u) := leftE nat_valid (ξ.reduct afterNat.hom) rfl Fin.elim0

/-- `ξnat`. -/
abbrev nat₁ : Type u := Lobj (ξ.reduct afterNat.hom) (Fin.elim0 : Fin 0 → Type u)

/-- `ξzero : 1 → nat` and `ξsucc : nat → nat`. -/
abbrev natAlpha : ∀ i, (natF ξ).obj (nat₁ ξ) i ⟶ nat₁ ξ :=
  leftAlpha nat_valid (ξ.reduct afterNat.hom) rfl nat_cod Fin.elim0

theorem natF_obj_zero (X : Type u) : (natF ξ).obj X 0 = one₁ ξ :=
  congrArg (ξ.fn _).obj (funext fun j => j.elim0)

/-- The first summand `1` has a single element. -/
@[instance_reducible]
noncomputable def natF_unique (X : Type u) : Unique ((natF ξ).obj X 0) :=
  (natF_obj_zero ξ X) ▸ oneUnique ξ hξ

/-- `0 : 1 → ℕ` and `succ : ℕ → ℕ` (`ℕ` lifted to the universe of the model). -/
def natAlphaSet : ∀ i, (natF ξ).obj (ULift.{u} ℕ) i ⟶ ULift.{u} ℕ
  | 0 => TypeCat.ofHom fun _ => ⟨0⟩
  | 1 => TypeCat.ofHom fun n => ⟨n.down + 1⟩

include hξ in
/-- `ℕ` with `0` and `succ` is an initial dialgebra: primitive recursion. -/
theorem nat_universal (B : Type u) (f : ∀ i, (natF ξ).obj B i ⟶ B) :
    ∃! h : ULift.{u} ℕ ⟶ B, ∀ i, natAlphaSet ξ i ≫ h = (natF ξ).map h i ≫ f i := by
  let _ := natF_unique ξ hξ B
  let z : B := f 0 default
  let s : B → B := fun b => f 1 b
  refine ⟨TypeCat.ofHom fun n => Nat.rec z (fun _ b => s b) n.down, fun i => ?_, fun h hh => ?_⟩
  · fin_cases i
    · ext x
      exact congrArg (f 0) (Subsingleton.elim _ _)
    · rfl
  · ext ⟨n⟩
    show h ⟨n⟩ = Nat.rec z (fun _ b => s b) n
    induction n with
    | zero =>
      let _ := natF_unique ξ hξ (ULift.{u} ℕ)
      exact (ConcreteCategory.congr_hom (hh 0) default).trans
        (congrArg (f 0) (Subsingleton.elim _ _))
    | succ n ih =>
      calc h ⟨n + 1⟩ = s (h ⟨n⟩) := ConcreteCategory.congr_hom (hh 1) ⟨n⟩
        _ = _ := congrArg s ih

/-- In sets, `nat` is `ℕ`. -/
noncomputable def natIso : nat₁ ξ ≅ ULift.{u} ℕ :=
  leftIsoOfUniversal (natF ξ) (natAlpha ξ) (natAlphaSet ξ)
    (left_universal _ nat_valid _ rfl nat_cod (nat_models ξ hξ) Fin.elim0) (nat_universal ξ hξ)

/-- In sets, `nat` is `ℕ`. -/
noncomputable def natEquiv : nat₁ ξ ≃ ℕ := (natIso ξ hξ).toEquiv.trans Equiv.ulift

theorem natIso_comm (i : Fin 2) :
    natAlpha ξ i ≫ (natIso ξ hξ).hom = (natF ξ).map (natIso ξ hξ).hom i ≫ natAlphaSet ξ i :=
  leftIsoOfUniversal_comm (natF ξ) (natAlpha ξ) (natAlphaSet ξ)
    (left_universal _ nat_valid _ rfl nat_cod (nat_models ξ hξ) Fin.elim0) (nat_universal ξ hξ) i

/-- `zero` is `0`. -/
theorem natEquiv_zero (x : (natF ξ).obj (nat₁ ξ) 0) : natEquiv ξ hξ (natAlpha ξ 0 x) = 0 := by
  have h := ConcreteCategory.congr_hom (natIso_comm ξ hξ 0) x
  exact congrArg ULift.down h

/-- `succ` is `n ↦ n + 1`. -/
theorem natEquiv_succ (x : nat₁ ξ) : natEquiv ξ hξ (natAlpha ξ 1 x) = natEquiv ξ hξ x + 1 := by
  have h := ConcreteCategory.congr_hom (natIso_comm ξ hξ 1) x
  exact congrArg ULift.down h

/-! ## Infinite lists (Prop 3.3.3) -/

/-- The functor `X ↦ (A, X)` of the declaration of `inflist`. -/
abbrev inflistG (A : Type u) : Type u ⥤ (Fin 2 → Type u) :=
  rightE' inflist_valid (ξ.reduct afterInflist.hom) rfl ![A]

/-- `ξinflist(A)`. -/
abbrev inflist₁ (A : Type u) : Type u := Lobj (ξ.reduct afterInflist.hom) ![A]

/-- `ξhead : inflist(A) → A` and `ξtail : inflist(A) → inflist(A)`. -/
abbrev inflistAlpha (A : Type u) : ∀ i, inflist₁ ξ A ⟶ (inflistG ξ A).obj (inflist₁ ξ A) i :=
  rightAlpha inflist_valid (ξ.reduct afterInflist.hom) rfl inflist_dom ![A]

/-- `head s = s 0` and `tail s = (s 1, s 2, …)` on sequences. -/
def streamAlpha (A : Type u) : ∀ i, (ℕ → A) ⟶ (inflistG ξ A).obj (ℕ → A) i
  | 0 => TypeCat.ofHom fun s => s 0
  | 1 => TypeCat.ofHom fun s n => s (n + 1)

/-- Hagino, Prop 3.3.3 (proof): the sequences with `head` and `tail` are a terminal dialgebra;
`fold(f, g)(x) = (f(x), f(g(x)), …, f(gⁿ(x)), …)`. -/
theorem stream_universal (A B : Type u) (f : ∀ i, B ⟶ (inflistG ξ A).obj B i) :
    ∃! h : B ⟶ (ℕ → A), ∀ i, h ≫ streamAlpha ξ A i = f i ≫ (inflistG ξ A).map h i := by
  let f₀ : B → A := fun b => f 0 b
  let f₁ : B → B := fun b => f 1 b
  refine ⟨TypeCat.ofHom fun b n => f₀ (f₁^[n] b), fun i => ?_, fun h hh => ?_⟩
  · fin_cases i
    · rfl
    · ext b
      funext n
      exact congrArg f₀ (Function.iterate_succ_apply f₁ n b)
  · ext b n
    show h b n = f₀ (f₁^[n] b)
    induction n generalizing b with
    | zero => exact ConcreteCategory.congr_hom (hh 0) b
    | succ n ih => exact (congrFun (ConcreteCategory.congr_hom (hh 1) b) n).trans (ih (f₁ b))

/-- Hagino, Prop 3.3.3: in sets, `inflist(A)` is the set of infinite sequences of elements
of `A`. -/
noncomputable def inflistIso (A : Type u) : inflist₁ ξ A ≅ (ℕ → A) :=
  rightIsoOfUniversal (inflistG ξ A) (inflistAlpha ξ A) (streamAlpha ξ A)
    (right_universal _ inflist_valid _ rfl inflist_dom
      (DeclSeq.models_declEqs beforeInflist inflist inflist_valid afterInflist ξ hξ) ![A])
    (stream_universal ξ A)

/-- Hagino, Prop 3.3.3: in sets, `inflist(A)` is the set of infinite sequences of elements
of `A`. -/
noncomputable def inflistEquiv (A : Type u) : inflist₁ ξ A ≃ (ℕ → A) := (inflistIso ξ hξ A).toEquiv

theorem inflistEquiv_comm (A : Type u) (i : Fin 2) :
    (inflistIso ξ hξ A).hom ≫ streamAlpha ξ A i =
      inflistAlpha ξ A i ≫ (inflistG ξ A).map (inflistIso ξ hξ A).hom i :=
  rightIsoOfUniversal_comm (inflistG ξ A) (inflistAlpha ξ A) (streamAlpha ξ A)
    (right_universal _ inflist_valid _ rfl inflist_dom
      (DeclSeq.models_declEqs beforeInflist inflist inflist_valid afterInflist ξ hξ) ![A])
    (stream_universal ξ A) i

/-- `head x` is the first element of the sequence of `x`. -/
theorem inflistEquiv_head (A : Type u) (x : inflist₁ ξ A) :
    inflistEquiv ξ hξ A x 0 = inflistAlpha ξ A 0 x :=
  ConcreteCategory.congr_hom (inflistEquiv_comm ξ hξ A 0) x

/-- The sequence of `tail x` is that of `x` without its first element. -/
theorem inflistEquiv_tail (A : Type u) (x : inflist₁ ξ A) :
    inflistEquiv ξ hξ A (inflistAlpha ξ A 1 x) = fun n => inflistEquiv ξ hξ A x (n + 1) :=
  (ConcreteCategory.congr_hom (inflistEquiv_comm ξ hξ A 1) x).symm

end CPL.Examples.SetModel
