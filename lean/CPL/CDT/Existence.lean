module

public import CPL.CDT.ExistenceAdj
public import CPL.Category.Adamek
public import CPL.Category.CCC
public import Mathlib.CategoryTheory.Limits.Preserves.Shapes.Terminal

/-!
# Existence of `Left` and `Right` (Hagino, Section 3.5)

Theorems 3.5.2 and 3.5.5 combine the two halves proved before:

* `CPL/CDT/ExistenceAdj.lean`: if `G_A` has a left adjoint `H_A`, an initial
  `H_A ∘ F_A`-algebra is `Left[F, G](A)` (dually, if `F_A` has a right adjoint `K_A`, a final
  `K_A ∘ G_A`-coalgebra is `Right[F, G](A)`);
* `CPL/Category/Adamek.lean`: Adámek's theorem (Prop 3.5.1) and its dual, which build that
  initial algebra as `colim_n (H_A ∘ F_A)ⁿ(0)` (the final coalgebra as `lim_n (K_A ∘ G_A)ⁿ(1)`).

As in Prop 3.5.1, the category needs an initial (terminal) object, which the paper leaves
implicit (`docs/deviations.md` D21). The paper's limit `(K_A ∘ F_A)ⁿ(1)` in Thm 3.5.5 is read
as `(K_A ∘ G_A)ⁿ(1)` (D21). The equalities `Left[F, G](A) = colim_n …` and
`Right[F, G](A) = lim_n …` hold by definition (`rfl`) for the objects built here.

Example 3.5.6 is formalized in its abstract part: for `dyn'(I, O)` (`dyn0` in
`CPL/CDT/Library.lean`) in a cartesian closed category, `F_{I,O}` has the right adjoint
`(D, E) ↦ exp(I, D) × E`, so `dyn'(I, O)` is the final coalgebra of `exp(I, ·) × O`. The
computation `lim_n T_{I,O}ⁿ(1) ≅ exp(1 + I + I² + ⋯, O)` is not formalized (`PLAN.md` §6).
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits Opposite Endofunctor

universe v₁ v₂ v₃ u₁ u₂ u₃

variable {C : Type u₁} [Category.{v₁} C] {D : Type u₂} [Category.{v₂} D]
variable {E : Type u₃} [Category.{v₃} E]

/-! ## Theorem 3.5.2 -/

section Left

variable {F : C × D ⥤ E} {G : C × Dᵒᵖ ⥤ E} [HasInitial C]

/-- Hagino, Thm 3.5.2 at one object `A`: if `G_A` has a left adjoint `H_A` and the colimit of
the chain `0 → T_A(0) → T_A²(0) → ⋯` for `T_A = H_A ∘ F_A` exists and is preserved by `T_A`,
then `Left[F, G](A)` exists, with `Left[F, G](A) = colim_n T_Aⁿ(0)` (`leftAtOfColimit_obj`). -/
noncomputable def leftAtOfColimit {A : D} {H : E ⥤ C} (adj : H ⊣ param G (op A))
    [HasColimit (Adamek.initialChain (param F A ⋙ H))]
    [PreservesColimit (Adamek.initialChain (param F A ⋙ H)) (param F A ⋙ H)] :
    LeftAt F G A :=
  leftAtOfInitial adj (Adamek.initialAlgebra _) (Adamek.initialAlgebra_isInitial _)

theorem leftAtOfColimit_obj {A : D} {H : E ⥤ C} (adj : H ⊣ param G (op A))
    [HasColimit (Adamek.initialChain (param F A ⋙ H))]
    [PreservesColimit (Adamek.initialChain (param F A ⋙ H)) (param F A ⋙ H)] :
    (leftAtOfColimit (F := F) adj).obj = colimit (Adamek.initialChain (param F A ⋙ H)) :=
  rfl

omit [HasInitial C] in
/-- `T_A = H_A ∘ F_A` is ω-cocontinuous if `F_A` is: `H_A` is a left adjoint. -/
theorem preservesColimitsOfShape_leftT {A : D} {H : E ⥤ C} (adj : H ⊣ param G (op A))
    [PreservesColimitsOfShape ℕ (param F A)] : PreservesColimitsOfShape ℕ (param F A ⋙ H) :=
  haveI := adj.leftAdjoint_preservesColimits
  inferInstance

/-- Hagino, Thm 3.5.2: if `C` is ω-cocomplete (and has an initial object), each `G_A` has a left
adjoint `H_A` and each `F_A` is ω-cocontinuous, then `Left[F, G](A)` exists for every `A`. -/
noncomputable def leftAt [HasColimitsOfShape ℕ C] {H : D → E ⥤ C}
    (adj : ∀ A, H A ⊣ param G (op A)) [∀ A, PreservesColimitsOfShape ℕ (param F A)] (A : D) :
    LeftAt F G A :=
  haveI := preservesColimitsOfShape_leftT (F := F) (adj A)
  leftAtOfColimit (F := F) (adj A)

/-- Hagino, Thm 3.5.2: `Left[F, G](A) = colim_n (H_A ∘ F_A)ⁿ(0)`, here for the functor
`Left[F, G] : D → C` of Prop 3.1.4. -/
theorem leftFunctor_leftAt_obj [HasColimitsOfShape ℕ C] {H : D → E ⥤ C}
    (adj : ∀ A, H A ⊣ param G (op A)) [∀ A, PreservesColimitsOfShape ℕ (param F A)] (A : D) :
    (leftFunctor (leftAt (F := F) adj)).obj A = colimit (Adamek.initialChain (param F A ⋙ H A)) :=
  rfl

end Left

/-! ## Theorem 3.5.5 -/

section Right

variable {F : C × Dᵒᵖ ⥤ E} {G : C × D ⥤ E} [HasTerminal C]

/-- Hagino, Thm 3.5.5 at one object `A`: if `F_A` has a right adjoint `K_A` and the limit of the
chain `1 ← T_A(1) ← T_A²(1) ← ⋯` for `T_A = K_A ∘ G_A` exists and is preserved by `T_A`, then
`Right[F, G](A)` exists, with `Right[F, G](A) = lim_n T_Aⁿ(1)` (`rightAtOfLimit_obj`). -/
noncomputable def rightAtOfLimit {A : D} {K : E ⥤ C} (adj : param F (op A) ⊣ K)
    [HasLimit (Adamek.terminalChain (param G A ⋙ K))]
    [PreservesLimit (Adamek.terminalChain (param G A ⋙ K)) (param G A ⋙ K)] :
    RightAt F G A :=
  rightAtOfTerminal adj (Adamek.terminalCoalgebra _) (Adamek.terminalCoalgebra_isTerminal _)

theorem rightAtOfLimit_obj {A : D} {K : E ⥤ C} (adj : param F (op A) ⊣ K)
    [HasLimit (Adamek.terminalChain (param G A ⋙ K))]
    [PreservesLimit (Adamek.terminalChain (param G A ⋙ K)) (param G A ⋙ K)] :
    (rightAtOfLimit (G := G) adj).obj = limit (Adamek.terminalChain (param G A ⋙ K)) :=
  rfl

omit [HasTerminal C] in
/-- `T_A = K_A ∘ G_A` is ω-continuous if `G_A` is: `K_A` is a right adjoint. -/
theorem preservesLimitsOfShape_rightT {A : D} {K : E ⥤ C} (adj : param F (op A) ⊣ K)
    [PreservesLimitsOfShape ℕᵒᵖ (param G A)] : PreservesLimitsOfShape ℕᵒᵖ (param G A ⋙ K) :=
  haveI := adj.rightAdjoint_preservesLimits
  inferInstance

/-- Hagino, Thm 3.5.5: if `C` is ω-complete (and has a terminal object), each `F_A` has a right
adjoint `K_A` and each `G_A` is ω-continuous, then `Right[F, G](A)` exists for every `A`. -/
noncomputable def rightAt [HasLimitsOfShape ℕᵒᵖ C] {K : D → E ⥤ C}
    (adj : ∀ A, param F (op A) ⊣ K A) [∀ A, PreservesLimitsOfShape ℕᵒᵖ (param G A)] (A : D) :
    RightAt F G A :=
  haveI := preservesLimitsOfShape_rightT (G := G) (adj A)
  rightAtOfLimit (G := G) (adj A)

/-- Hagino, Thm 3.5.5: `Right[F, G](A) = lim_n (K_A ∘ G_A)ⁿ(1)` (the paper writes `K_A ∘ F_A`,
see D21), here for the functor `Right[F, G] : D → C` of Prop 3.1.4 (dual). -/
theorem rightFunctor_rightAt_obj [HasLimitsOfShape ℕᵒᵖ C] {K : D → E ⥤ C}
    (adj : ∀ A, param F (op A) ⊣ K A) [∀ A, PreservesLimitsOfShape ℕᵒᵖ (param G A)] (A : D) :
    (rightFunctor (rightAt (G := G) adj)).obj A = limit (Adamek.terminalChain (param G A ⋙ K A)) :=
  rfl

end Right

/-! ## Example 3.5.6 (the abstract part) -/

section Dyn

open MonoidalCategory CartesianMonoidalCategory MonoidalClosed

variable {C : Type u₁} [Category.{v₁} C] [CartesianMonoidalCategory C] [MonoidalClosed C]

/-- The functor `F(A, I, O) = ⟨prod(I, A), A⟩ : C × (C⁻ × C)⁻ → C × C` of `dyn'` (Example 3.5.6,
with the parameter object `⟨I, O⟩` in `C⁻ × C`, so that `F` is covariant in `I`). The paper
writes `A × I`; the product is taken in the order `I ⊗ A` of Mathlib's `curry`. -/
def dynF : C × (Cᵒᵖ × C)ᵒᵖ ⥤ C × C where
  obj p := (p.2.unop.1.unop ⊗ p.1, p.1)
  map f := (f.2.unop.1.unop ⊗ₘ f.1, f.1)
  map_id _ := _root_.Prod.ext (id_tensorHom_id _ _) rfl
  map_comp _ _ := _root_.Prod.ext (tensorHom_comp_tensorHom _ _ _ _).symm rfl

/-- The functor `G(A, I, O) = ⟨A, O⟩ : C × (C⁻ × C) → C × C` of `dyn'` (Example 3.5.6). -/
abbrev dynG : C × (Cᵒᵖ × C) ⥤ C × C :=
  (CategoryTheory.Prod.fst C (Cᵒᵖ × C)).prod'
    (CategoryTheory.Prod.snd C (Cᵒᵖ × C) ⋙ CategoryTheory.Prod.snd Cᵒᵖ C)

/-- The right adjoint `K_{I,O}(D, E) = exp(I, D) × E` of `F_{I,O}` (Example 3.5.6, where it is
called `H_{I,O}`). -/
def dynK (I : C) : C × C ⥤ C where
  obj q := (ihom I).obj q.1 ⊗ q.2
  map f := (ihom I).map f.1 ⊗ₘ f.2
  map_id q := by
    change (ihom I).map (𝟙 q.1) ⊗ₘ 𝟙 q.2 = _
    rw [(ihom I).map_id, id_tensorHom_id]
  map_comp f g := by
    change (ihom I).map (f.1 ≫ g.1) ⊗ₘ (f.2 ≫ g.2) = _
    rw [(ihom I).map_comp, tensorHom_comp_tensorHom]

/-- The bijection `(prod(I, X) → D) × (X → E) ≅ (X → exp(I, D) × E)` behind `dynAdjunction`. -/
def dynHomEquiv (I X D E : C) : ((I ⊗ X ⟶ D) × (X ⟶ E)) ≃ (X ⟶ (ihom I).obj D ⊗ E) where
  toFun f := lift (curry f.1) f.2
  invFun g := (uncurry (g ≫ fst _ _), g ≫ snd _ _)
  left_inv f := by
    change (uncurry (lift (curry f.1) f.2 ≫ fst _ _), lift (curry f.1) f.2 ≫ snd _ _) = f
    rw [lift_fst, lift_snd, uncurry_curry]
  right_inv g := by
    change lift (curry (uncurry (g ≫ fst _ _))) (g ≫ snd _ _) = g
    rw [curry_uncurry, lift_comp_fst_snd]

theorem dynHomEquiv_naturality_left_symm (I : C) {X' X D E : C} (f : X' ⟶ X)
    (g : X ⟶ (ihom I).obj D ⊗ E) :
    (dynHomEquiv I X' D E).symm (f ≫ g) =
      ((I ◁ f) ≫ ((dynHomEquiv I X D E).symm g).1, f ≫ ((dynHomEquiv I X D E).symm g).2) := by
  change (uncurry ((f ≫ g) ≫ fst _ _), (f ≫ g) ≫ snd _ _) =
    ((I ◁ f) ≫ uncurry (g ≫ fst _ _), f ≫ g ≫ snd _ _)
  rw [Category.assoc, Category.assoc, uncurry_natural_left]

theorem dynHomEquiv_naturality_right (I : C) {X D E D' E' : C} (f : (I ⊗ X ⟶ D) × (X ⟶ E))
    (g₁ : D ⟶ D') (g₂ : E ⟶ E') :
    dynHomEquiv I X D' E' (f.1 ≫ g₁, f.2 ≫ g₂) =
      dynHomEquiv I X D E f ≫ ((ihom I).map g₁ ⊗ₘ g₂) := by
  change lift (curry (f.1 ≫ g₁)) (f.2 ≫ g₂) = lift (curry f.1) f.2 ≫ ((ihom I).map g₁ ⊗ₘ g₂)
  rw [lift_map, curry_natural_right]

/-- Hagino, Example 3.5.6: `F_{I,O} = F(·, I, O)` has the right adjoint `K_{I,O}`, by currying
in the first component. -/
def dynAdjunction (A : Cᵒᵖ × C) : param (dynF (C := C)) (op A) ⊣ dynK A.1.unop :=
  Adjunction.mkOfHomEquiv
    { homEquiv X Y := dynHomEquiv A.1.unop X Y.1 Y.2
      homEquiv_naturality_left_symm := by
        intro X' X Y f g
        refine (dynHomEquiv_naturality_left_symm A.1.unop f g).trans
          (_root_.Prod.ext ?_ rfl)
        exact congrArg (· ≫ _) (id_tensorHom _ f).symm
      homEquiv_naturality_right := by
        intro X Y Y' f g
        exact dynHomEquiv_naturality_right A.1.unop f g.1 g.2 }

/-- Hagino, Example 3.5.6: `T_{I,O}(A) = K_{I,O}(G_{I,O}(A)) = exp(I, A) × O`. -/
theorem dynT_obj (A : Cᵒᵖ × C) (X : C) :
    (param (dynG (C := C)) A ⋙ dynK A.1.unop).obj X = (ihom A.1.unop).obj X ⊗ A.2 :=
  rfl

/-- Hagino, Example 3.5.6: `dyn'(I, O)` is a final `T_{I,O}`-coalgebra, for
`T_{I,O}(A) = exp(I, A) × O`. -/
noncomputable def RightAt.isTerminal_dyn {A : Cᵒᵖ × C} (R : RightAt dynF (dynG (C := C)) A) :
    IsTerminal (Dialgebra.toCoalgebra (dynAdjunction A) R.alg) :=
  R.isTerminal_toCoalgebra (dynAdjunction A)

/-- Hagino, Example 3.5.6, conversely (Thm 3.5.5 without ω-chains): a final `T_{I,O}`-coalgebra
is `dyn'(I, O)`. -/
noncomputable def rightAtOfTerminal_dyn {A : Cᵒᵖ × C}
    (Z : Coalgebra (param (dynG (C := C)) A ⋙ dynK A.1.unop)) (hZ : IsTerminal Z) :
    RightAt dynF (dynG (C := C)) A :=
  rightAtOfTerminal (dynAdjunction A) Z hZ

end Dyn

end CPL
