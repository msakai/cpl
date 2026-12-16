module

public import CPL.Category.CCC

/-!
# Natural number objects and primitive recursion (Hagino §3.3.4)

The CDT declaration

```
left object nat with pr is
  zero: 1 → nat
  succ: nat → nat
end object
```

says that `nat` is a natural number object: for `f : 1 → A` and `g : A → A` there is a unique
`pr(f, g) : nat → A` with `pr(f, g) ∘ zero = f` and `pr(f, g) ∘ succ = g ∘ pr(f, g)`.
This file states this universal property in a category with chosen finite products
(`CartesianMonoidalCategory`), as the structure `CPL.NNO`.

In a cartesian closed category (`CartesianMonoidalCategory` + `MonoidalClosed`) we prove
Prop 3.3.2: recursion with a parameter `A` and access to the predecessor (rule 8 of Def 3.3.1)
always has a solution, and the solution is unique. We follow the paper's proof: the recursion
is computed by `pr(g', h') : nat → prod(exp(A, Y), nat)`, which carries the curried function
together with the counter.

See `CPL/Category/CCC.lean` for how Mathlib's notation reads in the paper's.

We generalise the paper's rule 8 from codomain `nat` to any codomain `Y`.
-/

@[expose] public section

namespace CPL

open CategoryTheory MonoidalCategory CartesianMonoidalCategory MonoidalClosed CCC

universe v u

variable {C : Type u} [Category.{v} C] [CartesianMonoidalCategory C]

/-- Hagino §3.3.4: a natural number object, the semantics of the declaration of `nat`. -/
structure NNO (C : Type u) [Category.{v} C] [CartesianMonoidalCategory C] where
  /-- The object `nat`. -/
  N : C
  /-- `zero : 1 → nat`. -/
  zero : 𝟙_ C ⟶ N
  /-- `succ : nat → nat`. -/
  succ : N ⟶ N
  /-- The factorizer `pr`. -/
  pr : ∀ {A : C}, (𝟙_ C ⟶ A) → (A ⟶ A) → (N ⟶ A)
  zero_pr : ∀ {A : C} (f : 𝟙_ C ⟶ A) (g : A ⟶ A), zero ≫ pr f g = f
  succ_pr : ∀ {A : C} (f : 𝟙_ C ⟶ A) (g : A ⟶ A), succ ≫ pr f g = pr f g ≫ g
  pr_unique : ∀ {A : C} (f : 𝟙_ C ⟶ A) (g : A ⟶ A) (h : N ⟶ A),
    zero ≫ h = f → succ ≫ h = h ≫ g → h = pr f g

namespace NNO

attribute [reassoc (attr := simp)] zero_pr succ_pr

variable (n : NNO C)

/-- Two morphisms out of `nat` that satisfy the same recursion equations are equal. -/
theorem hom_ext {A : C} {a b : n.N ⟶ A} (g : A ⟶ A) (hz : n.zero ≫ a = n.zero ≫ b)
    (ha : n.succ ≫ a = a ≫ g) (hb : n.succ ≫ b = b ≫ g) : a = b :=
  (n.pr_unique _ g a rfl ha).trans (n.pr_unique _ g b hz.symm hb).symm

/-! ### Definition 3.3.1: primitive recursive morphisms -/

/-- Hagino, Def 3.3.1 rule 8: `f : prod(nat, A) → Y` is defined by primitive recursion from
`g : A → Y` and `h : prod(Y, prod(nat, A)) → Y`:
`f ∘ pair(zero ∘ !, I) = g` and `f ∘ pair(succ ∘ pi1, pi2) = h ∘ pair(f, I)`. -/
def IsRec {A Y : C} (g : A ⟶ Y) (h : Y ⊗ (n.N ⊗ A) ⟶ Y) (f : n.N ⊗ A ⟶ Y) : Prop :=
  lift (toUnit A ≫ n.zero) (𝟙 A) ≫ f = g ∧
    lift (fst n.N A ≫ n.succ) (snd n.N A) ≫ f = lift f (𝟙 _) ≫ h

section CCC

variable [MonoidalClosed C]

variable {A Y : C} (g : A ⟶ Y) (h : Y ⊗ (n.N ⊗ A) ⟶ Y)

/-- The initial value `g' = pair(curry(g ∘ pi2), zero)` of the proof of Prop 3.3.2. -/
def recInit : 𝟙_ C ⟶ (ihom A).obj Y ⊗ n.N :=
  lift (curry (fst A (𝟙_ C) ≫ g)) n.zero

/-- The body of the step `h'` of the proof of Prop 3.3.2, before currying:
`(a, (φ, m)) ↦ h(φ(a), (m, a))`. -/
def recBody : A ⊗ ((ihom A).obj Y ⊗ n.N) ⟶ Y :=
  lift (lift (fst _ _) (snd _ _ ≫ fst _ _) ≫ ev A Y) (lift (snd _ _ ≫ snd _ _) (fst _ _)) ≫ h

/-- The step `h' = pair(curry(…), succ ∘ pi2)` of the proof of Prop 3.3.2. -/
def recStep : (ihom A).obj Y ⊗ n.N ⟶ (ihom A).obj Y ⊗ n.N :=
  lift (curry (n.recBody h)) (snd _ _ ≫ n.succ)

/-- `k = pr(g', h') : nat → prod(exp(A, Y), nat)`. -/
def recAux : n.N ⟶ (ihom A).obj Y ⊗ n.N := n.pr (n.recInit g) (n.recStep h)

/-- The morphism defined by primitive recursion: `f = eval ∘ prod(pi1 ∘ k, I)` (with the
arguments of `eval` in Mathlib's order). -/
def primRec : n.N ⊗ A ⟶ Y := lift (snd _ _) (fst _ _ ≫ n.recAux g h ≫ fst _ _) ≫ ev A Y

theorem recAux_snd : n.recAux g h ≫ snd _ _ = 𝟙 n.N := by
  refine n.hom_ext n.succ ?_ ?_ (by simp)
  · simp [recAux, recInit]
  · simp [recAux, recStep]

@[reassoc]
theorem zero_recAux_fst : n.zero ≫ n.recAux g h ≫ fst _ _ = curry (fst A (𝟙_ C) ≫ g) := by
  simp [recAux, recInit]

@[reassoc]
theorem succ_recAux_fst : n.succ ≫ n.recAux g h ≫ fst _ _ = n.recAux g h ≫ curry (n.recBody h) := by
  simp [recAux, recStep]

/-- Hagino, Prop 3.3.2 (existence): `f = eval ∘ prod(pi1 ∘ k, I)` satisfies the equations of
rule 8 of Def 3.3.1. -/
theorem primRec_isRec : n.IsRec g h (n.primRec g h) := by
  constructor
  · -- f ∘ pair(zero ∘ !, I) = g
    rw [primRec, ← Category.assoc, comp_lift]
    simp only [lift_snd, lift_fst_assoc, Category.assoc]
    rw [zero_recAux_fst, beta]
    simp
  · -- f ∘ pair(succ ∘ pi1, pi2) = h ∘ pair(f, I)
    rw [primRec, ← Category.assoc, comp_lift]
    simp only [lift_snd, lift_fst_assoc, Category.assoc]
    rw [succ_recAux_fst, ← Category.assoc (fst _ _), beta, recBody]
    simp only [comp_lift_assoc, comp_lift, lift_fst, lift_snd_assoc,
      Category.assoc, recAux_snd, Category.comp_id, lift_fst_snd]

/-- `k' = pair(curry(f ∘ swap), I)`, built from a solution `f` of rule 8. -/
def recAuxOf (f : n.N ⊗ A ⟶ Y) : n.N ⟶ (ihom A).obj Y ⊗ n.N :=
  lift (curry (lift (snd _ _) (fst _ _) ≫ f)) (𝟙 _)

/-- Any solution `f` of rule 8 gives the same `k`. -/
theorem recAuxOf_eq {f : n.N ⊗ A ⟶ Y} (hf : n.IsRec g h f) : n.recAuxOf f = n.recAux g h := by
  obtain ⟨hz, hs⟩ := hf
  refine n.pr_unique _ _ _ ?_ ?_
  · ext
    · simp only [recAuxOf, recInit, comp_lift, lift_fst]
      rw [← curry_natural_left, ← hz, ← Category.assoc, ← Category.assoc]
      congr 2
      ext <;> simp [toUnit_unique (snd A (𝟙_ C)) (toUnit _)]
    · simp [recAuxOf, recInit]
  · ext
    · simp only [recAuxOf, recStep, comp_lift, lift_fst]
      rw [← curry_natural_left, ← curry_natural_left]
      congr 1
      have e1 : A ◁ n.succ ≫ lift (snd A n.N) (fst A n.N) =
          lift (snd A n.N) (fst A n.N) ≫ lift (fst n.N A ≫ n.succ) (snd n.N A) := by
        ext <;> simp
      rw [← Category.assoc, e1, Category.assoc, hs, recBody, ← Category.assoc,
        ← Category.assoc, comp_lift]
      congr 1
      ext
      · simp only [lift_fst, comp_lift_assoc, comp_lift, whiskerLeft_fst, whiskerLeft_snd_assoc,
          Category.comp_id]
        rw [beta]
        simp
      all_goals simp
    · simp [recAuxOf, recStep]

/-- Hagino, Prop 3.3.2: in a cartesian closed category with a natural number object, rule 8 of
Def 3.3.1 has a solution, and only one. -/
theorem primRec_existsUnique : ∃! f : n.N ⊗ A ⟶ Y, n.IsRec g h f := by
  refine ⟨n.primRec g h, n.primRec_isRec g h, fun f hf => ?_⟩
  rw [primRec, ← n.recAuxOf_eq g h hf, recAuxOf, lift_fst, beta]
  have e : lift (snd n.N A) (fst n.N A) ≫ lift (snd A n.N) (fst A n.N) = 𝟙 _ := by
    ext <;> simp
  rw [← Category.assoc, e, Category.id_comp]

/-- Hagino, Def 3.3.1: the primitive recursive morphisms `X → nat`. Rule 8 takes the unique
solution of Prop 3.3.2 (`primRec`); `IsPrimRec.of_isRec` shows that any morphism satisfying the
equations of rule 8 is primitive recursive, as in the paper. -/
inductive IsPrimRec : {X : C} → (X ⟶ n.N) → Prop
  | id : IsPrimRec (𝟙 n.N)
  | zero : IsPrimRec n.zero
  | succ : IsPrimRec n.succ
  | fst : IsPrimRec (fst n.N n.N)
  | snd : IsPrimRec (snd n.N n.N)
  | comp_lift {X : C} {g : n.N ⊗ n.N ⟶ n.N} {h k : X ⟶ n.N} :
      IsPrimRec g → IsPrimRec h → IsPrimRec k → IsPrimRec (lift h k ≫ g)
  | comp_tensorHom {X X' : C} {g : n.N ⊗ n.N ⟶ n.N} {h : X ⟶ n.N} {k : X' ⟶ n.N} :
      IsPrimRec g → IsPrimRec h → IsPrimRec k → IsPrimRec ((h ⊗ₘ k) ≫ g)
  | primRec {X : C} {g : X ⟶ n.N} {h : n.N ⊗ (n.N ⊗ X) ⟶ n.N} :
      IsPrimRec g → IsPrimRec h → IsPrimRec (n.primRec g h)

/-- Rule 8 of Def 3.3.1 as the paper states it: a morphism satisfying the recursion equations for
primitive recursive `g` and `h` is primitive recursive. -/
theorem IsPrimRec.of_isRec {X : C} {g : X ⟶ n.N} {h : n.N ⊗ (n.N ⊗ X) ⟶ n.N}
    {f : n.N ⊗ X ⟶ n.N} (hg : n.IsPrimRec g) (hh : n.IsPrimRec h) (hf : n.IsRec g h f) :
    n.IsPrimRec f := by
  obtain ⟨_, _, hu⟩ := n.primRec_existsUnique g h
  have e : f = n.primRec g h := (hu f hf).trans (hu _ (n.primRec_isRec g h)).symm
  exact e ▸ IsPrimRec.primRec hg hh

/-! ### Addition (§3.3.4) -/

/-- Hagino §3.3.4: addition `add(0, y) = y`, `add(x + 1, y) = add(x, y) + 1`, defined by
rule 8 of Def 3.3.1. -/
def add : n.N ⊗ n.N ⟶ n.N := n.primRec (𝟙 n.N) (fst _ _ ≫ n.succ)

theorem add_zero : lift (toUnit n.N ≫ n.zero) (𝟙 n.N) ≫ n.add = 𝟙 n.N :=
  (n.primRec_isRec _ _).1

theorem add_succ : lift (fst n.N n.N ≫ n.succ) (snd n.N n.N) ≫ n.add = n.add ≫ n.succ := by
  rw [add, (n.primRec_isRec _ _).2, lift_fst_assoc]

theorem isPrimRec_add : n.IsPrimRec n.add := by
  -- `succ ∘ pi1 = pi1 ∘ prod(succ, pi2)` is primitive recursive by rule 7.
  have e : fst n.N (n.N ⊗ n.N) ≫ n.succ = (n.succ ⊗ₘ snd n.N n.N) ≫ fst n.N n.N := by simp
  rw [add, e]
  exact .primRec .id (.comp_tensorHom .fst .succ .snd)

end CCC

end NNO

end CPL
