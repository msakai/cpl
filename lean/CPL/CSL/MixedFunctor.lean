module

public import CPL.CSL.FExp
public import CPL.Category.VarianceCat
public import Mathlib.Algebra.BigOperators.Group.Finset.Basic
public import Mathlib.Data.Finset.Lattice.Fold

/-!
# Mixed variant functors and the meaning of functorial expressions (Hagino, Section 2.1)

A mixed variant functor of varity `v₁ … vₙ` on `C` is a functor `C^{v₁} × ⋯ × C^{vₙ} → C`
(Def 2.1.8). Here it is a Mathlib functor out of the `Pi` category `∀ i, VarCat C (vs i)`.

The paper interprets a closed functorial expression `K` as a functor of varity `varity K`
(Def 2.1.14 and the definition of `ξ` on `CFE(Γ)`). We interpret `K` at **any** varity `w`
above `varity K` (`FExp.interp`). Taking a target varity as a parameter, instead of computing
it in the type, avoids type-level casts between `VarCat C (u • v)` and `VarCat C (v • u)` and
the like: the variance algebra is only needed in proofs of `≤`. The paper's interpretation is the
case `w = varity K` (`FExp.interp'`); larger `w` are the coercions `F|_{w}` of Def 2.1.13.

The four cases of an argument of variance `u` in `F(E₁, …, Eₖ)` follow Def 2.1.9 and 2.1.14:

* `u = +`: the argument's functor is used as is;
* `u = −`: the argument's functor `G` is turned into `G⁻`, using `C^{v • −}` for its inputs;
* `u = ⊤`: only the object part of the argument matters (`G^⊤`);
* `u = ⊥`: the argument is ignored (`G^⊥` goes to the one-point category).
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

/-- Collapse a variance to `⊤` or `⊥`: used for arguments of fixed variance, where only the
positions that a functor really depends on matter. -/
def collapse : Var → Var
  | .fixed => .fixed
  | _ => .free

theorem le_of_pos_mul_le {a b : Var} (h : pos * a ≤ b) : a ≤ b := by revert a b; decide
theorem le_neg_mul_of_neg_mul_le {a b : Var} (h : neg * a ≤ b) : a ≤ neg * b := by
  revert a b; decide
theorem le_collapse_of_fixed_mul_le {a b : Var} (h : fixed * a ≤ b) : a ≤ collapse b := by
  revert a b; decide

end Var

namespace VarCat

/-- `C^v → C` for `+ ⊑ v`: the composite of `e_{+,v}` and `C^+ = C`. -/
def toC (v : Var) (h : 1 ≤ v) : VarCat C v ⥤ C :=
  embed .pos v h ⋙ posEquiv.functor

/-- Objects of `C^v` seen as objects of `C^{− • v}`. -/
def negObj : (v : Var) → VarCat C v → VarCat C (.neg * v)
  | .pos, X => (X : C)
  | .neg, X => (X : C)
  | .free, _ => PUnit.unit
  | .fixed, X => (X : C)

/-- A morphism of `C^v` is a morphism of `C^{− • v}` in the opposite direction. -/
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

/-- Objects of `C^v` seen in `C^{collapse v}`: only the `⊤` positions are kept. -/
def collapseObj : (v : Var) → VarCat C v → VarCat C (Var.collapse v)
  | .fixed, X => X
  | .pos, _ => PUnit.unit
  | .neg, _ => PUnit.unit
  | .free, _ => PUnit.unit

theorem collapseObj_eq : (v : Var) → {X Y : VarCat C v} → (X ⟶ Y) →
    collapseObj v X = collapseObj v Y
  | .fixed, _, _, f => fixed_eq f
  | .pos, _, _, _ => rfl
  | .neg, _, _, _ => rfl
  | .free, _, _, _ => rfl

end VarCat

namespace MixedFunctor

variable {n : ℕ}

/-- The functor `∏ⱼ C^{wⱼ} → (∏ⱼ C^{− • wⱼ})ᵒᵖ`, componentwise `negObj`/`negMap`. -/
def negPi (w : Fin n → Var) : (∀ j, VarCat C (w j)) ⥤ (∀ j, VarCat C (.neg * w j))ᵒᵖ where
  obj X := Opposite.op (fun j => VarCat.negObj (w j) (X j))
  map f := Quiver.Hom.op (fun j => VarCat.negMap (w j) (f j))
  map_id X := by
    apply Quiver.Hom.unop_inj
    funext j
    exact VarCat.negMap_id (w j) (X j)
  map_comp f g := by
    apply Quiver.Hom.unop_inj
    funext j
    exact VarCat.negMap_comp (w j) (f j) (g j)

/-- `G ↦ G⁻` (Def 2.1.9) for an argument of contravariant position: from a functor out of
`∏ⱼ C^{− • wⱼ}`, a functor `∏ⱼ C^{wⱼ} → C^−`. -/
def negate (w : Fin n → Var) (G : MixedFunctor C (fun j => .neg * w j)) :
    (∀ j, VarCat C (w j)) ⥤ VarCat C .neg :=
  negPi w ⋙ G.op ⋙ VarCat.negEquivOp.inverse

/-- `G ↦ G^⊤` (Def 2.1.9) for an argument of fixed-variant position: from a functor out of
`∏ⱼ C^{collapse wⱼ}`, a functor `∏ⱼ C^{wⱼ} → C^⊤`. -/
def fix (w : Fin n → Var) (G : MixedFunctor C (fun j => Var.collapse (w j))) :
    (∀ j, VarCat C (w j)) ⥤ VarCat C .fixed where
  obj X := (G.obj (fun j => VarCat.collapseObj (w j) (X j)) : C)
  map f := ⟨⟨congrArg G.obj (funext fun j => VarCat.collapseObj_eq (w j) (f j))⟩⟩
  map_id _ := VarCat.fixed_hom_ext _ _
  map_comp _ _ := VarCat.fixed_hom_ext _ _

/-- The constant functor to the one-point category `C^⊥`. -/
def toFree (D : Type*) [Category D] : D ⥤ VarCat C .free where
  obj _ := PUnit.unit
  map _ := PUnit.unit

/-- The functor `∏ⱼ C^{wⱼ} → C^u` used for an argument of variance `u`: Hagino's
`Gᵘ|_{w₁ … wₘ}` in Def 2.1.14. `G w' h` gives the argument's functor at any varity `w'` above its
varity `V`. -/
def argFunctor (V : Fin n → Var) (G : (w' : Fin n → Var) → V ≤ w' → MixedFunctor C w') :
    (u : Var) → (w : Fin n → Var) → (∀ j, u * V j ≤ w j) →
      (∀ j, VarCat C (w j)) ⥤ VarCat C u
  | .pos, w, h => G w (fun j => Var.le_of_pos_mul_le (h j)) ⋙ VarCat.posEquiv.inverse
  | .neg, w, h => negate w (G _ (fun j => Var.le_neg_mul_of_neg_mul_le (h j)))
  | .fixed, w, h => fix w (G _ (fun j => Var.le_collapse_of_fixed_mul_le (h j)))
  | .free, _, _ => toFree _

end MixedFunctor

namespace FExp

open MixedFunctor

variable {Γ : FSig} {n : ℕ}

theorem one_le_of_varity_var_le {i : Fin n} {w : Fin n → Var}
    (h : (var i : FExp Γ n).varity ≤ w) : 1 ≤ w i := by
  simpa using h i

/-- Hagino, Section 2.1 (the extension of `ξ` to `CFE(Γ)`, via Def 2.1.14): the mixed variant
functor denoted by a closed functorial expression, given an assignment `ξ` of mixed variant
functors to the functor symbols. It is defined at any varity `w` above `K.varity`. -/
def interp (ξ : (F : Γ.Sym) → MixedFunctor C (Γ.varity F)) :
    (K : FExp Γ n) → (w : Fin n → Var) → K.varity ≤ w → MixedFunctor C w
  | var i, w, h => Pi.eval _ i ⋙ VarCat.toC (w i) (one_le_of_varity_var_le h)
  | app F E, w, h =>
    Functor.pi' (fun k =>
      argFunctor (E k).varity (fun w' h' => interp ξ (E k) w' h') (Γ.varity F k) w
        (fun j => (Var.le_vecMul _ _ k j).trans (h j))) ⋙ ξ F

/-- The interpretation at the expression's own varity, as in the paper. -/
abbrev interp' (ξ : (F : Γ.Sym) → MixedFunctor C (Γ.varity F)) (K : FExp Γ n) :
    MixedFunctor C K.varity :=
  interp ξ K K.varity le_rfl

end FExp

end CPL
