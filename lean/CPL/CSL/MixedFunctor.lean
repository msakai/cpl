module

public import CPL.CSL.FExp
public import CPL.Category.VarianceCat
public import Mathlib.Algebra.BigOperators.Group.Finset.Basic
public import Mathlib.Data.Finset.Lattice.Fold

/-!
# Mixed variant functors and the meaning of functorial expressions (Hagino, Section 2.1)

A mixed variant functor of varity `v₁ … vₙ` on `C` is a functor `C^{v₁} × ⋯ × C^{vₙ} → C`
(Def 2.1.8). Here it is a Mathlib functor out of the `Pi` category `∀ i, VarCat C (vs i)`.

Main definitions:

* `MixedFunctor.coerce`: the coercion `F|_{w}` to a larger varity (Def 2.1.13).
* `MixedFunctor.argFunctor`: `Gᵘ|_{w}`, the functor `C^{w₁} × ⋯ × C^{wₙ} → C^u` that an argument
  `G` of variance `u` contributes to a composite (Def 2.1.9 and 2.1.14).
* `MixedFunctor.comp`: the composite `F[G₁, …, Gₙ]` (Def 2.1.14).
* `FExp.interp`: the functor `ξ(K)` denoted by a closed functorial expression `K`.

`comp` takes the varity `w` of the composite as a parameter, required only to be above the
varity `u ᵥ* V` computed in Def 2.1.14; this is `F[G₁, …, Gₙ]` followed by a coercion. Working at
a given target varity, instead of the computed one, avoids type-level casts between `VarCat C v`
and `VarCat C v'` for `v = v'` that only hold propositionally: the variance algebra is then
only needed in proofs of `≤`.

The four cases of an argument of variance `u` follow Def 2.1.9 and 2.1.14:

* `u = +`: the argument's functor is used as is;
* `u = −`: the argument's functor `G` is turned into `G⁻`, using `C^{− • wⱼ}` for its inputs;
* `u = ⊤`: only the object part of the argument matters (`G^⊤`);
* `u = ⊥`: the argument is ignored (`G^⊥` goes to the one-point category).

The functor laws (Prop 2.1.16, 2.1.18) are in `CPL.CSL.MixedFunctorLaws`.
-/

@[expose] public section

namespace CPL

open CategoryTheory Matrix

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-- Hagino, Def 2.1.8: a mixed variant functor on `C` of varity `vs`. -/
abbrev MixedFunctor (C : Type u₁) [Category.{v₁} C] {n : ℕ} (vs : Fin n → Var) :=
  (∀ i, VarCat C (vs i)) ⥤ C

namespace Var

/-- In `Var`, a finite sum is a finite supremum. -/
theorem sum_eq_sup {ι : Type*} (s : Finset ι) (f : ι → Var) : ∑ i ∈ s, f i = s.sup f := by
  classical
  induction s using Finset.induction_on with
  | empty => rfl
  | insert a s ha ih => rw [Finset.sum_insert ha, Finset.sup_insert, ih]; rfl

/-- Each term of a vector–matrix product over `Var` is below the product. -/
theorem le_vecMul {m n : ℕ} (u : Fin m → Var) (V : Matrix (Fin m) (Fin n) Var) (k : Fin m)
    (j : Fin n) : u k * V k j ≤ (u ᵥ* V) j := by
  change _ ≤ ∑ i, u i * V i j
  rw [sum_eq_sup]
  exact Finset.le_sup (f := fun i => u i * V i j) (Finset.mem_univ k)

/-- A vector–matrix product over `Var` is below `w` as soon as each term is. -/
theorem vecMul_le {m n : ℕ} (u : Fin m → Var) (V : Matrix (Fin m) (Fin n) Var) (w : Fin n → Var)
    (h : ∀ k j, u k * V k j ≤ w j) : u ᵥ* V ≤ w := fun j => by
  change ∑ i, u i * V i j ≤ w j
  rw [sum_eq_sup]
  exact Finset.sup_le fun k _ => h k j

end Var

namespace VarCat

/-- `C^v → C` for `+ ⊑ v`: the composite of `e_{+,v}` and `C^+ = C`. -/
def toC (v : Var) (h : 1 ≤ v) : VarCat C v ⥤ C :=
  embed .pos v h ⋙ posEquiv.functor

end VarCat

namespace MixedFunctor

variable {n m : ℕ}

/-- `e_{v₁,w₁} × ⋯ × e_{vₙ,wₙ}`: the functor along which a functor of varity `V` is coerced to
varity `w` (Def 2.1.13). -/
def coerceF (V w : Fin n → Var) (h : V ≤ w) : (∀ j, VarCat C (w j)) ⥤ (∀ j, VarCat C (V j)) :=
  Functor.pi fun j => VarCat.embed (V j) (w j) (h j)

/-- Hagino, Def 2.1.13: the coercion `G|_{w}` of a functor of varity `V` to a varity `w ⊒ V`. -/
def coerce {V : Fin n → Var} (G : MixedFunctor C V) (w : Fin n → Var) (h : V ≤ w) :
    MixedFunctor C w :=
  coerceF V w h ⋙ G

/-- `∏ⱼ Dⱼᵒᵖ → (∏ⱼ Dⱼ)ᵒᵖ`. -/
def piOp (D : Fin n → Type*) [∀ j, Category (D j)] : (∀ j, (D j)ᵒᵖ) ⥤ (∀ j, D j)ᵒᵖ where
  obj X := Opposite.op fun j => (X j).unop
  map f := Quiver.Hom.op fun j => (f j).unop

/-- The functor `∏ⱼ C^{wⱼ} → (∏ⱼ C^{− • wⱼ})ᵒᵖ`, componentwise `VarCat.negF`. -/
def negPi (w : Fin n → Var) : (∀ j, VarCat C (w j)) ⥤ (∀ j, VarCat C (.neg * w j))ᵒᵖ :=
  Functor.pi (fun j => VarCat.negF (w j)) ⋙ piOp _

/-- `G ↦ G⁻` (Def 2.1.9) for an argument in contravariant position: from a functor out of
`∏ⱼ C^{− • wⱼ}`, a functor `∏ⱼ C^{wⱼ} → C^−`. -/
def negate (w : Fin n → Var) (G : MixedFunctor C (fun j => .neg * w j)) :
    (∀ j, VarCat C (w j)) ⥤ VarCat C .neg :=
  negPi w ⋙ G.op ⋙ VarCat.negEquivOp.inverse

/-- A functor into `C` out of a category whose morphisms are all equalities, seen as a functor
into `C^⊤`. -/
def fixLift {D : Type*} [Category D] (hD : ∀ {X Y : D}, (X ⟶ Y) → X = Y) (G : D ⥤ C) :
    D ⥤ VarCat C .fixed where
  obj X := (G.obj X : C)
  map f := ⟨⟨congrArg G.obj (hD f)⟩⟩
  map_id _ := VarCat.fixed_hom_ext _ _
  map_comp _ _ := VarCat.fixed_hom_ext _ _

/-- `∏ⱼ C^{collapse wⱼ}` is discrete: a morphism is an equality. -/
theorem collapse_pi_hom_eq (w : Fin n → Var) {X Y : ∀ j, VarCat C (Var.collapse (w j))}
    (f : X ⟶ Y) : X = Y :=
  funext fun j => VarCat.collapse_hom_eq (w j) (f j)

/-- `∏ⱼ C^{collapse wⱼ}` has at most one morphism between two objects. -/
theorem collapse_pi_hom_ext (w : Fin n → Var) {X Y : ∀ j, VarCat C (Var.collapse (w j))}
    (f g : X ⟶ Y) : f = g :=
  funext fun j => VarCat.collapse_hom_ext (w j) (f j) (g j)

/-- `G ↦ G^⊤` (Def 2.1.9) for an argument in fixed-variant position: from a functor out of
`∏ⱼ C^{collapse wⱼ}`, a functor `∏ⱼ C^{wⱼ} → C^⊤`. -/
def fix (w : Fin n → Var) (G : MixedFunctor C (fun j => Var.collapse (w j))) :
    (∀ j, VarCat C (w j)) ⥤ VarCat C .fixed :=
  coerceF _ w (fun j => Var.collapse_le (w j)) ⋙ fixLift (collapse_pi_hom_eq w) G

/-- The constant functor to the one-point category `C^⊥`. -/
def toFree (D : Type*) [Category D] : D ⥤ VarCat C .free where
  obj _ := PUnit.unit
  map _ := PUnit.unit

/-- The functor `∏ⱼ C^{wⱼ} → C^u` contributed by an argument `G` of varity `V` in a position of
variance `u`: Hagino's `Gᵘ|_{w₁ … wₙ}` in Def 2.1.14. -/
def argFunctor {V : Fin n → Var} (G : MixedFunctor C V) :
    (u : Var) → (w : Fin n → Var) → (∀ j, u * V j ≤ w j) →
      (∀ j, VarCat C (w j)) ⥤ VarCat C u
  | .pos, w, h => G.coerce w (fun j => Var.le_of_pos_mul_le (h j)) ⋙ VarCat.posEquiv.inverse
  | .neg, w, h => negate w (G.coerce _ (fun j => Var.le_neg_mul_of_neg_mul_le (h j)))
  | .fixed, w, h => fix w (G.coerce _ (fun j => Var.le_collapse_of_fixed_mul_le (h j)))
  | .free, _, _ => toFree _

/-- Hagino, Def 2.1.14: the composite `F[G₁, …, Gₘ]` of a functor `F` of varity `u₁ … uₘ` with
functors `Gₖ` of varity `Vₖ`, at a varity `w` above `u ᵥ* V`. -/
def comp {u : Fin m → Var} (F : MixedFunctor C u) {V : Fin m → Fin n → Var}
    (G : ∀ k, MixedFunctor C (V k)) (w : Fin n → Var) (h : u ᵥ* Matrix.of V ≤ w) :
    MixedFunctor C w :=
  Functor.pi' (fun k => argFunctor (G k) (u k) w
    (fun j => (Var.le_vecMul u (Matrix.of V) k j).trans (h j))) ⋙ F

end MixedFunctor

/-- An assignment of a mixed variant functor of varity `v` to each functor symbol of varity `v`
(Hagino, Def 2.3.1(1)). -/
abbrev FSig.Assignment (Γ : FSig) (C : Type u₁) [Category.{v₁} C] : Type _ :=
  ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, Γ.Sym k v → MixedFunctor C v

namespace FExp

open MixedFunctor

variable {Γ : FSig} {n : ℕ}

theorem one_le_varity_var (i : Fin n) : 1 ≤ (var i : FExp Γ n).varity i := by
  simp

/-- Hagino, Section 2.1 (the extension of `ξ` to `CFE(Γ)`): the mixed variant functor `ξ(K)`
denoted by a closed functorial expression `K`, given an assignment `ξ` of mixed variant functors to
the functor symbols. A variable `Xᵢ` denotes the projection `Πⁿᵢ`, and
`ξ(F(E₁, …, Eₖ)) = ξF[ξE₁, …, ξEₖ]`. -/
def interp (ξ : Γ.Assignment C) : (K : FExp Γ n) → MixedFunctor C K.varity
  | var i => Pi.eval _ i ⋙ VarCat.toC _ (one_le_varity_var i)
  | app F E => comp (ξ F) (fun k => interp ξ (E k)) _ le_rfl

@[simp] theorem interp_app (ξ : Γ.Assignment C) {k : ℕ} {v : Fin k → Var} (F : Γ.Sym k v)
    (E : Fin k → FExp Γ n) :
    (app F E).interp ξ = comp (ξ F) (fun k => (E k).interp ξ) _ le_rfl := rfl

end FExp

end CPL
