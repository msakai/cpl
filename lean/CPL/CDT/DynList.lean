module

public import CPL.CDT.Existence
public import CPL.CDT.ListAdjoint

/-!
# `dyn'(I, O) ≅ exp(list(I), O)` (Hagino, Example 3.5.6)

In a cartesian closed category with list objects (`CPL.ListObj`), `exp(list(I), O)` is a final
coalgebra of `T_{I,O} = exp(I, ·) × O`, with the structure

* `exp(list(I), O) → exp(I, exp(list(I), O))`: `h ↦ λ i. λ l. h(cons(i, l))`,
* `exp(list(I), O) → O`: `h ↦ h(nil)`.

Since `dyn'(I, O)` is a final `T_{I,O}`-coalgebra (`CPL.RightAt.isTerminal_dyn`), it is
isomorphic to `exp(list(I), O)` (`CPL.RightAt.isoDynList`), and `exp(list(I), O)` is
`dyn'(I, O)` (`CPL.rightAtDynList`).

The paper computes the limit `lim_n T_{I,O}ⁿ(1) ≅ exp(1 + I + I² + ⋯, O)`, which needs countable
coproducts and their distributivity. Instead, finality is proved directly from the universal
property of `list(I)` (`docs/deviations.md` D21): a morphism `h : A → exp(list(I), O)` is
transposed to `w : A × list(I) → O`, and both "`h` is a coalgebra morphism from `⟨A, ⟨δ, o⟩⟩`"
and "the transpose `list(I) → exp(A, O)` of `w` is the factorizer `prl` of
`curry(o)` and `λ (i, g). λ a. g(δ(a)(i))`" say that `w(a, nil) = o(a)` and
`w(a, cons(i, l)) = w(δ(a)(i), l)` (`coalgHom_iff`, `algNil_iff`, `algCons_iff`).
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits Opposite Endofunctor MonoidalCategory CartesianMonoidalCategory
  MonoidalClosed CCC

universe v u

variable {C : Type u} [Category.{v} C] [CartesianMonoidalCategory C] [MonoidalClosed C]

namespace DynList

variable (Ls : ListObj C) (A : Cᵒᵖ × C)

/-- The functor `T_{I,O} = exp(I, ·) × O`, for `A = ⟨I, O⟩`. -/
abbrev T : C ⥤ C := param (dynG (C := C)) A ⋙ dynK A.1.unop

theorem T_map {X Y : C} (h : X ⟶ Y) :
    (T A).map h = (ihom A.1.unop).map h ⊗ₘ 𝟙 A.2 := rfl

/-- `exp(list(I), O)`. -/
abbrev Z : C := (ihom (Ls.obj A.1.unop)).obj A.2

/-- `(i, h) ↦ λ l. h(cons(i, l)) : I × exp(list(I), O) → exp(list(I), O)`. -/
abbrev consZ : A.1.unop ⊗ Z Ls A ⟶ Z Ls A :=
  curry (lift (lift (snd _ _ ≫ fst _ _) (fst _ _) ≫ Ls.cons A.1.unop) (snd _ _ ≫ snd _ _) ≫
    ev (Ls.obj A.1.unop) A.2)

/-- `h ↦ h(nil) : exp(list(I), O) → O`. -/
abbrev nilZ : Z Ls A ⟶ A.2 :=
  lift (toUnit _ ≫ Ls.nil A.1.unop) (𝟙 _) ≫ ev (Ls.obj A.1.unop) A.2

/-- The final `T_{I,O}`-coalgebra `exp(list(I), O)`. -/
abbrev coalg : Coalgebra (T A) := ⟨Z Ls A, lift (curry (consZ Ls A)) (nilZ Ls A)⟩

variable {Ls A} (X : Coalgebra (T A))

/-- The structure of a `T_{I,O}`-coalgebra, with its codomain written out. -/
abbrev str : X.V ⟶ (ihom A.1.unop).obj X.V ⊗ A.2 := X.str

/-- The transition `δ : X → exp(I, X)` of a `T_{I,O}`-coalgebra. -/
abbrev δ : X.V ⟶ (ihom A.1.unop).obj X.V := str X ≫ fst _ _

/-- The output `o : X → O` of a `T_{I,O}`-coalgebra. -/
abbrev out : X.V ⟶ A.2 := str X ≫ snd _ _

/-- `curry(o) : 1 → exp(X, O)`, the `nil` part of the `list`-algebra `exp(X, O)`. -/
abbrev algNil : 𝟙_ C ⟶ (ihom X.V).obj A.2 := curry (fst _ _ ≫ out X)

/-- `(i, g) ↦ λ a. g(δ(a)(i)) : I × exp(X, O) → exp(X, O)`, the `cons` part. -/
abbrev algCons : A.1.unop ⊗ (ihom X.V).obj A.2 ⟶ (ihom X.V).obj A.2 :=
  curry (lift (lift (snd _ _ ≫ fst _ _) (fst _ _ ≫ δ X) ≫ ev A.1.unop X.V) (snd _ _ ≫ snd _ _) ≫
    ev X.V A.2)

/-- The morphism `X → exp(list(I), O)` with transpose `w : X × list(I) → O`. -/
abbrev ofW (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) : X.V ⟶ Z Ls A :=
  curry (lift (snd _ _) (fst _ _) ≫ w)

/-- `w(a, nil) = o(a)`. -/
abbrev N₁ (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) : Prop :=
  lift (𝟙 _) (toUnit _ ≫ Ls.nil A.1.unop) ≫ w = out X

/-- `w(a, cons(i, l)) = w(δ(a)(i), l)`. -/
abbrev N₂ (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) : Prop :=
  X.V ◁ Ls.cons A.1.unop ≫ w =
    lift (lift (snd _ _ ≫ fst _ _) (fst _ _ ≫ δ X) ≫ ev A.1.unop X.V) (snd _ _ ≫ snd _ _) ≫ w

variable {X}

theorem whiskerLeft_nil :
    X.V ◁ Ls.nil A.1.unop = fst X.V (𝟙_ C) ≫ lift (𝟙 _) (toUnit _ ≫ Ls.nil A.1.unop) := by
  ext
  · simp
  · simp only [whiskerLeft_snd, Category.assoc, lift_snd]
    rw [← Category.assoc, toUnit_unique (fst X.V (𝟙_ C) ≫ toUnit X.V) (snd _ _)]

/-- The `nil` condition of a `list`-algebra morphism `list(I) → exp(X, O)` is `N₁`. -/
theorem algNil_iff (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) :
    Ls.nil A.1.unop ≫ curry w = algNil X ↔ N₁ X w := by
  rw [← curry_natural_left, algNil, curry_injective.eq_iff, whiskerLeft_nil, Category.assoc]
  constructor
  · intro h
    have := congrArg (lift (𝟙 X.V) (toUnit X.V) ≫ ·) h
    simpa using this
  · intro h
    rw [h]

/-- The `cons` condition of a `list`-algebra morphism `list(I) → exp(X, O)` is `N₂`. -/
theorem algCons_iff (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) :
    Ls.cons A.1.unop ≫ curry w = A.1.unop ◁ curry w ≫ algCons X ↔ N₂ X w := by
  rw [← curry_natural_left, algCons, ← curry_natural_left, curry_injective.eq_iff, N₂]
  have : X.V ◁ (A.1.unop ◁ curry w) ≫
      lift (lift (snd _ _ ≫ fst _ _) (fst _ _ ≫ δ X) ≫ ev A.1.unop X.V) (snd _ _ ≫ snd _ _) ≫
        ev X.V A.2 =
      lift (lift (snd _ _ ≫ fst _ _) (fst _ _ ≫ δ X) ≫ ev A.1.unop X.V) (snd _ _ ≫ snd _ _) ≫
        w := by
    rw [← Category.assoc, comp_lift]
    simp only [← Category.assoc, comp_lift, whiskerLeft_fst, whiskerLeft_snd]
    simp only [Category.assoc, whiskerLeft_fst, whiskerLeft_snd]
    rw [← Category.assoc (snd _ _) (snd _ _) (curry w), beta]
  rw [this]

/-- The output condition of a coalgebra morphism `X → exp(list(I), O)` is `N₁`. -/
theorem coalgOut_iff (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) :
    out X = ofW X w ≫ nilZ Ls A ↔ N₁ X w := by
  have h : ofW X w ≫ nilZ Ls A = lift (𝟙 _) (toUnit _ ≫ Ls.nil A.1.unop) ≫ w := by
    have e : ofW X w ≫ nilZ Ls A =
        lift (toUnit X.V ≫ Ls.nil A.1.unop) (𝟙 X.V ≫ ofW X w) ≫ ev (Ls.obj A.1.unop) A.2 := by
      rw [nilZ, ← Category.assoc, comp_lift, ← Category.assoc,
        toUnit_unique (ofW X w ≫ toUnit _) (toUnit _), Category.comp_id, Category.id_comp]
    rw [e, ofW, beta, ← Category.assoc, comp_lift, lift_fst, lift_snd]
  rw [h, eq_comm]

omit [MonoidalClosed C] in
theorem snd_whiskerLeft {P Q R : C} (f : Q ⟶ R) :
    snd P (A.1.unop ⊗ Q) ≫ A.1.unop ◁ f = lift (snd _ _ ≫ fst _ _) (snd _ _ ≫ snd _ _ ≫ f) := by
  ext <;> simp

/-- The permutation `P × (Q × R) → R × (Q × P)`. -/
abbrev σ (P Q R : C) : P ⊗ (Q ⊗ R) ⟶ R ⊗ (Q ⊗ P) :=
  lift (snd _ _ ≫ snd _ _) (lift (snd _ _ ≫ fst _ _) (fst _ _))

omit [MonoidalClosed C] in
theorem σ_σ (P Q R : C) : σ P Q R ≫ σ R Q P = 𝟙 _ := by
  ext <;> simp

omit [CartesianMonoidalCategory C] [MonoidalClosed C] in
theorem comp_iff_comp_of_section {P Q R S : C} {s : P ⟶ Q} {t : Q ⟶ P} (hst : t ≫ s = 𝟙 Q)
    {a b : Q ⟶ R} {a' b' : P ⟶ R} (ha : s ≫ a = a') (hb : s ≫ b = b') (w : R ⟶ S) :
    a' ≫ w = b' ≫ w ↔ a ≫ w = b ≫ w := by
  subst ha hb
  constructor
  · intro h
    have h' := congrArg (t ≫ ·) h
    simp only [← Category.assoc, hst, Category.id_comp] at h'
    exact h'
  · intro h
    simp only [Category.assoc, h]

theorem σ_trans :
    σ (Ls.obj A.1.unop) A.1.unop X.V ≫
        lift (lift (snd _ _ ≫ fst _ _) (fst _ _ ≫ δ X) ≫ ev A.1.unop X.V) (snd _ _ ≫ snd _ _) =
      lift (snd _ _ ≫ uncurry (δ X)) (fst _ _) := by
  ext
  · simp only [comp_lift_assoc, Category.assoc, lift_fst]
    rw [lift_ev, uncurry_natural_left, uncurry_natural_left, ← Category.assoc, ← Category.assoc,
      lift_whiskerLeft, lift_whiskerLeft]
    congr 1
    ext <;> simp
  · simp

theorem σ_cons :
    σ (Ls.obj A.1.unop) A.1.unop X.V ≫ X.V ◁ Ls.cons A.1.unop =
      lift (snd _ _ ≫ snd _ _) (lift (snd _ _ ≫ fst _ _) (fst _ _) ≫ Ls.cons A.1.unop) := by
  ext <;> simp

/-- The transition condition of a coalgebra morphism `X → exp(list(I), O)` is `N₂`. -/
theorem coalgTrans_iff (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) :
    δ X ≫ (ihom A.1.unop).map (ofW X w) = ofW X w ≫ curry (consZ Ls A) ↔ N₂ X w := by
  have e₁ : δ X ≫ (ihom A.1.unop).map (ofW X w) = curry (uncurry (δ X) ≫ ofW X w) := by
    rw [curry_natural_right, curry_uncurry]
  rw [e₁, ← curry_natural_left (ofW X w) (consZ Ls A), curry_injective.eq_iff, ofW,
    ← curry_natural_left (uncurry (δ X)), consZ, ← curry_natural_left, curry_injective.eq_iff]
  simp only [← Category.assoc, comp_lift, whiskerLeft_fst, whiskerLeft_snd]
  simp only [Category.assoc, whiskerLeft_fst, whiskerLeft_snd]
  rw [← Category.assoc (snd _ _) (snd _ _) (curry _), beta, ← Category.assoc, comp_lift,
    lift_fst, lift_snd]
  exact (comp_iff_comp_of_section (σ_σ _ _ _) σ_trans σ_cons w).trans eq_comm

/-- A morphism `X → exp(list(I), O)` with transpose `w` is a coalgebra morphism iff
`w(a, nil) = o(a)` and `w(a, cons(i, l)) = w(δ(a)(i), l)`. -/
theorem coalgHom_iff (w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2) :
    str X ≫ ((ihom A.1.unop).map (ofW X w) ⊗ₘ 𝟙 A.2) =
        ofW X w ≫ lift (curry (consZ Ls A)) (nilZ Ls A) ↔ N₁ X w ∧ N₂ X w := by
  constructor
  · intro h
    have h₁ := congrArg (· ≫ fst _ _) h
    have h₂ := congrArg (· ≫ snd _ _) h
    simp only [Category.assoc, tensorHom_fst, lift_fst, tensorHom_snd, lift_snd,
      Category.comp_id] at h₁ h₂
    rw [← Category.assoc] at h₁
    exact ⟨(coalgOut_iff w).1 h₂, (coalgTrans_iff w).1 h₁⟩
  · rintro ⟨h₁, h₂⟩
    ext
    · simp only [Category.assoc, tensorHom_fst, lift_fst]
      rw [← Category.assoc]
      exact (coalgTrans_iff w).2 h₂
    · simp only [Category.assoc, tensorHom_snd, lift_snd, Category.comp_id]
      exact (coalgOut_iff w).2 h₁

variable (Ls A)

/-- Hagino, Example 3.5.6: `exp(list(I), O)` is a final `T_{I,O}`-coalgebra. -/
noncomputable def isTerminal : IsTerminal (coalg Ls A) :=
  IsTerminal.ofUniqueHom
    (fun X => ⟨ofW X (uncurry (Ls.prl (algNil X) (algCons X))),
      (coalgHom_iff _).2
        ⟨(algNil_iff _).1 (by rw [curry_uncurry]; exact Ls.nil_prl _ _),
          (algCons_iff _).1 (by rw [curry_uncurry]; exact Ls.cons_prl _ _)⟩⟩)
    (fun X m => by
      ext
      let w : X.V ⊗ Ls.obj A.1.unop ⟶ A.2 := lift (snd _ _) (fst _ _) ≫ uncurry m.f
      have hw : ofW X w = m.f := by
        rw [ofW, ← Category.assoc, comp_lift, lift_fst, lift_snd, lift_fst_snd,
          Category.id_comp, curry_uncurry]
      have hm := m.h
      rw [← hw] at hm
      obtain ⟨h₁, h₂⟩ := (coalgHom_iff w).1 hm
      have hp : curry w = Ls.prl (algNil X) (algCons X) :=
        Ls.prl_unique _ _ _ ((algNil_iff w).2 h₁) ((algCons_iff w).2 h₂)
      change m.f = ofW X (uncurry (Ls.prl (algNil X) (algCons X)))
      rw [← hp, uncurry_curry, hw])

end DynList

variable (Ls : ListObj C) (A : Cᵒᵖ × C)

/-- Hagino, Example 3.5.6: `exp(list(I), O)` is `dyn'(I, O)`. -/
noncomputable def rightAtDynList : RightAt dynF (dynG (C := C)) A :=
  rightAtOfTerminal_dyn (DynList.coalg Ls A) (DynList.isTerminal Ls A)

theorem rightAtDynList_obj :
    (rightAtDynList Ls A).obj = (ihom (Ls.obj A.1.unop)).obj A.2 := rfl

variable {Ls A}

/-- Hagino, Example 3.5.6: `dyn'(I, O) ≅ exp(list(I), O)`. -/
noncomputable def RightAt.isoDynList (R : RightAt dynF (dynG (C := C)) A) :
    R.obj ≅ (ihom (Ls.obj A.1.unop)).obj A.2 :=
  (Coalgebra.forget _).mapIso (R.isTerminal_dyn.uniqueUpToIso (DynList.isTerminal Ls A))


end CPL
