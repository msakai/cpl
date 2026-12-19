module

public import CPL.CDT.Dialgebra
public import Mathlib.CategoryTheory.Adjunction.Basic
public import Mathlib.CategoryTheory.Adjunction.Limits
public import Mathlib.CategoryTheory.Endofunctor.Algebra
public import Mathlib.CategoryTheory.Limits.Preserves.Shapes.Terminal
public import Mathlib.CategoryTheory.Limits.Shapes.BinaryProducts.BinaryProducts

/-!
# `Left` and `Right` as initial algebras and final coalgebras (Hagino, Section 3.5)

The part of the proofs of Thm 3.5.2 and Thm 3.5.5 that does not involve ω-chains.

* If `G₀ : C ⥤ E` has a left adjoint `H`, then `DAlg(F₀, G₀)` is equivalent to the category of
  algebras of `T = H ∘ F₀` (`Dialgebra.algebraEquiv`): a dialgebra `f : F₀(B) → G₀(B)`
  corresponds to the algebra `ψ⁻¹(f) : H(F₀(B)) → B`. Dually, if `F₀` has a right adjoint `K`,
  then `DAlg(F₀, G₀)` is equivalent to the category of coalgebras of `K ∘ G₀`
  (`Dialgebra.coalgebraEquiv`).
* Hence, if `G_A = G(·, A)` has a left adjoint `H_A`, an initial `H_A ∘ F_A`-algebra gives
  `Left[F, G](A)` (`leftAtOfInitial`), and `Left[F, G](A)` is an initial `H_A ∘ F_A`-algebra
  (`LeftAt.isInitial_toAlgebra`). Dually for `Right` (`rightAtOfTerminal`,
  `RightAt.isTerminal_toCoalgebra`); there the paper's `(K_A ∘ F_A)` must read `(K_A ∘ G_A)`
  (`docs/deviations.md`, D21).
* Examples 3.5.3 (`G` is the projection, `T_A = F_A`) and 3.5.4 (`G_A` is the diagonal,
  `T_A(B) = F'_A(B) + F''_A(B)`).
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits Opposite Prod Endofunctor

universe v₁ v₂ v₃ u₁ u₂ u₃

variable {C : Type u₁} [Category.{v₁} C] {D : Type u₂} [Category.{v₂} D]
variable {E : Type u₃} [Category.{v₃} E]

/-- The isomorphism `⟨B, a⟩ ≅ ⟨B, b⟩` of algebras for `a = b`. -/
def algIsoOfStrEq {T : C ⥤ C} (B : C) {a b : T.obj B ⟶ B} (h : a = b) :
    (⟨B, a⟩ : Algebra T) ≅ ⟨B, b⟩ :=
  Algebra.isoMk (Iso.refl B)
    (by rw [Iso.refl_hom, T.map_id, Category.id_comp, Category.comp_id, h])

/-- The isomorphism `⟨B, c⟩ ≅ ⟨B, d⟩` of coalgebras for `c = d`. -/
def coalgIsoOfStrEq {T : C ⥤ C} (B : C) {c d : B ⟶ T.obj B} (h : c = d) :
    (⟨B, c⟩ : Coalgebra T) ≅ ⟨B, d⟩ :=
  Coalgebra.isoMk (Iso.refl B)
    (by rw [Iso.refl_hom, T.map_id, Category.id_comp, Category.comp_id, h])

namespace Dialgebra

/-- The isomorphism `⟨B, f⟩ ≅ ⟨B, g⟩` of dialgebras for `f = g`. -/
@[simps]
def isoOfStrEq {F₀ G₀ : C ⥤ E} (B : C) {f g : F₀.obj B ⟶ G₀.obj B} (h : f = g) :
    (⟨B, f⟩ : Dialgebra F₀ G₀) ≅ ⟨B, g⟩ where
  hom := homMk (𝟙 B) (by rw [G₀.map_id, F₀.map_id, Category.comp_id, Category.id_comp, h])
  inv := homMk (𝟙 B) (by rw [G₀.map_id, F₀.map_id, Category.comp_id, Category.id_comp, h])
  hom_inv_id := by ext; exact Category.comp_id _
  inv_hom_id := by ext; exact Category.comp_id _

/-! ## Dialgebras and algebras -/

section Algebra

variable {F₀ G₀ : C ⥤ E} {H : E ⥤ C} (adj : H ⊣ G₀)

/-- The `H ∘ F₀`-algebra `ψ⁻¹(f) : H(F₀(B)) → B` of a dialgebra `f : F₀(B) → G₀(B)`. -/
abbrev toAlgebra (X : Dialgebra F₀ G₀) : Algebra (F₀ ⋙ H) :=
  ⟨X.carrier, (adj.homEquiv _ _).symm X.str⟩

/-- The dialgebra `ψ(a) : F₀(B) → G₀(B)` of an `H ∘ F₀`-algebra `a : H(F₀(B)) → B`. -/
abbrev ofAlgebra (I : Algebra (F₀ ⋙ H)) : Dialgebra F₀ G₀ :=
  ⟨I.a, adj.homEquiv _ _ I.str⟩

/-- The two commutation conditions agree: diagram (∗) of the proof of Thm 3.5.2 commutes iff
diagram (∗∗) does. -/
theorem toAlgebra_comm_iff {X Y : Dialgebra F₀ G₀} (h : X.carrier ⟶ Y.carrier) :
    H.map (F₀.map h) ≫ (adj.homEquiv _ _).symm Y.str = (adj.homEquiv _ _).symm X.str ≫ h ↔
      X.str ≫ G₀.map h = F₀.map h ≫ Y.str := by
  rw [adj.homEquiv_naturality_right_square_iff, eq_comm]

/-- `DAlg(F₀, G₀) ⥤ Alg(H ∘ F₀)`. -/
@[simps]
def toAlgebraFunctor : Dialgebra F₀ G₀ ⥤ Algebra (F₀ ⋙ H) where
  obj X := toAlgebra adj X
  map {X Y} f := ⟨f.hom, (toAlgebra_comm_iff adj (X := X) (Y := Y) f.hom).2 f.comm⟩

/-- `Alg(H ∘ F₀) ⥤ DAlg(F₀, G₀)`. -/
@[simps!]
def ofAlgebraFunctor : Algebra (F₀ ⋙ H) ⥤ Dialgebra F₀ G₀ where
  obj I := ofAlgebra adj I
  map {I J} f := ⟨f.f, (toAlgebra_comm_iff adj (X := ofAlgebra adj I) (Y := ofAlgebra adj J) f.f).1
    (by rw [Equiv.symm_apply_apply, Equiv.symm_apply_apply]; exact f.h)⟩

/-- Hagino, proof of Thm 3.5.2: for `H ⊣ G₀`, `DAlg(F₀, G₀)` is equivalent to the category of
`H ∘ F₀`-algebras. -/
def algebraEquiv : Dialgebra F₀ G₀ ≌ Algebra (F₀ ⋙ H) :=
  CategoryTheory.Equivalence.mk (toAlgebraFunctor adj) (ofAlgebraFunctor adj)
    (NatIso.ofComponents
    (fun X => isoOfStrEq X.carrier ((adj.homEquiv _ _).apply_symm_apply _).symm)
    (fun f => by ext; exact (Category.comp_id _).trans (Category.id_comp _).symm))
    (NatIso.ofComponents
    (fun I => algIsoOfStrEq I.a ((adj.homEquiv _ _).symm_apply_apply I.str))
    (fun f => by ext; exact (Category.comp_id _).trans (Category.id_comp _).symm))

end Algebra

/-! ## Dialgebras and coalgebras -/

section Coalgebra

variable {F₀ G₀ : C ⥤ E} {K : E ⥤ C} (adj : F₀ ⊣ K)

/-- The `K ∘ G₀`-coalgebra `ψ(f) : B → K(G₀(B))` of a dialgebra `f : F₀(B) → G₀(B)`. -/
abbrev toCoalgebra (X : Dialgebra F₀ G₀) : Coalgebra (G₀ ⋙ K) :=
  ⟨X.carrier, adj.homEquiv _ _ X.str⟩

/-- The dialgebra `ψ⁻¹(c) : F₀(B) → G₀(B)` of a `K ∘ G₀`-coalgebra `c : B → K(G₀(B))`. -/
abbrev ofCoalgebra (V : Coalgebra (G₀ ⋙ K)) : Dialgebra F₀ G₀ :=
  ⟨V.V, (adj.homEquiv _ _).symm V.str⟩

/-- The commutation conditions of coalgebra and dialgebra morphisms agree. -/
theorem toCoalgebra_comm_iff {X Y : Dialgebra F₀ G₀} (h : X.carrier ⟶ Y.carrier) :
    adj.homEquiv _ _ X.str ≫ K.map (G₀.map h) = h ≫ adj.homEquiv _ _ Y.str ↔
      X.str ≫ G₀.map h = F₀.map h ≫ Y.str := by
  rw [eq_comm, adj.homEquiv_naturality_left_square_iff, eq_comm]

/-- `DAlg(F₀, G₀) ⥤ CoAlg(K ∘ G₀)`. -/
@[simps]
def toCoalgebraFunctor : Dialgebra F₀ G₀ ⥤ Coalgebra (G₀ ⋙ K) where
  obj X := toCoalgebra adj X
  map {X Y} f := ⟨f.hom, (toCoalgebra_comm_iff adj (X := X) (Y := Y) f.hom).2 f.comm⟩

/-- `CoAlg(K ∘ G₀) ⥤ DAlg(F₀, G₀)`. -/
@[simps!]
def ofCoalgebraFunctor : Coalgebra (G₀ ⋙ K) ⥤ Dialgebra F₀ G₀ where
  obj V := ofCoalgebra adj V
  map {V W} f := ⟨f.f, (toCoalgebra_comm_iff adj (X := ofCoalgebra adj V)
    (Y := ofCoalgebra adj W) f.f).1
      (by rw [Equiv.apply_symm_apply, Equiv.apply_symm_apply]; exact f.h)⟩

/-- Hagino, Thm 3.5.5 (dual of the proof of Thm 3.5.2): for `F₀ ⊣ K`, `DAlg(F₀, G₀)` is
equivalent to the category of `K ∘ G₀`-coalgebras. -/
def coalgebraEquiv : Dialgebra F₀ G₀ ≌ Coalgebra (G₀ ⋙ K) :=
  CategoryTheory.Equivalence.mk (toCoalgebraFunctor adj) (ofCoalgebraFunctor adj)
    (NatIso.ofComponents
    (fun X => isoOfStrEq X.carrier ((adj.homEquiv _ _).symm_apply_apply _).symm)
    (fun f => by ext; exact (Category.comp_id _).trans (Category.id_comp _).symm))
    (NatIso.ofComponents
    (fun V => coalgIsoOfStrEq V.V ((adj.homEquiv _ _).apply_symm_apply V.str))
    (fun f => by ext; exact (Category.comp_id _).trans (Category.id_comp _).symm))

end Coalgebra

end Dialgebra

open Dialgebra

/-! ## `Left` from initial algebras -/

section Left

variable {F : C × D ⥤ E} {G : C × Dᵒᵖ ⥤ E} {A : D}

/-- Hagino, Thm 3.5.2 (the part without ω-chains): if `G_A = G(·, A)` has a left adjoint `H_A`,
an initial `H_A ∘ F_A`-algebra `⟨I, ι⟩` gives `⟨Left[F, G](A), η_A⟩ = ⟨I, ψ(ι)⟩`. -/
noncomputable def leftAtOfInitial {H : E ⥤ C} (adj : H ⊣ param G (op A))
    (I : Algebra (param F A ⋙ H)) (hI : IsInitial I) : LeftAt F G A where
  alg := ofAlgebra adj I
  isInitial := hI.isInitialObj (algebraEquiv adj).inverse

@[simp]
theorem leftAtOfInitial_obj {H : E ⥤ C} (adj : H ⊣ param G (op A))
    (I : Algebra (param F A ⋙ H)) (hI : IsInitial I) : (leftAtOfInitial adj I hI).obj = I.a :=
  rfl

@[simp]
theorem leftAtOfInitial_eta {H : E ⥤ C} (adj : H ⊣ param G (op A))
    (I : Algebra (param F A ⋙ H)) (hI : IsInitial I) :
    (leftAtOfInitial adj I hI).eta = adj.homEquiv _ _ I.str :=
  rfl

/-- Hagino, Section 3.5 (before Thm 3.5.2): if `G_A` has a left adjoint `H_A`, then
`⟨Left[F, G](A), ψ⁻¹(η_A)⟩` is an initial `H_A ∘ F_A`-algebra. -/
noncomputable def LeftAt.isInitial_toAlgebra (L : LeftAt F G A) {H : E ⥤ C}
    (adj : H ⊣ param G (op A)) : IsInitial (toAlgebra adj L.alg) :=
  L.isInitial.isInitialObj (algebraEquiv adj).functor

end Left

/-! ## `Right` from final coalgebras -/

section Right

variable {F : C × Dᵒᵖ ⥤ E} {G : C × D ⥤ E} {A : D}

/-- Hagino, Thm 3.5.5 (the part without ω-chains): if `F_A = F(·, A)` has a right adjoint `K_A`,
a final `K_A ∘ G_A`-coalgebra `⟨Z, ζ⟩` gives `⟨Right[F, G](A), ε_A⟩ = ⟨Z, ψ⁻¹(ζ)⟩`. -/
noncomputable def rightAtOfTerminal {K : E ⥤ C} (adj : param F (op A) ⊣ K)
    (Z : Coalgebra (param G A ⋙ K)) (hZ : IsTerminal Z) : RightAt F G A where
  alg := ofCoalgebra adj Z
  isTerminal := hZ.isTerminalObj (coalgebraEquiv adj).inverse

@[simp]
theorem rightAtOfTerminal_obj {K : E ⥤ C} (adj : param F (op A) ⊣ K)
    (Z : Coalgebra (param G A ⋙ K)) (hZ : IsTerminal Z) : (rightAtOfTerminal adj Z hZ).obj = Z.V :=
  rfl

@[simp]
theorem rightAtOfTerminal_eps {K : E ⥤ C} (adj : param F (op A) ⊣ K)
    (Z : Coalgebra (param G A ⋙ K)) (hZ : IsTerminal Z) :
    (rightAtOfTerminal adj Z hZ).eps = (adj.homEquiv _ _).symm Z.str :=
  rfl

/-- Hagino, Thm 3.5.5 (dual of the remark before Thm 3.5.2): if `F_A` has a right adjoint `K_A`,
then `⟨Right[F, G](A), ψ(ε_A)⟩` is a final `K_A ∘ G_A`-coalgebra. -/
noncomputable def RightAt.isTerminal_toCoalgebra (R : RightAt F G A) {K : E ⥤ C}
    (adj : param F (op A) ⊣ K) : IsTerminal (toCoalgebra adj R.alg) :=
  R.isTerminal.isTerminalObj (coalgebraEquiv adj).functor

end Right

/-! ## Examples 3.5.3 and 3.5.4 -/

section Examples

variable {F : C × D ⥤ C} {A : D}

/-- `G(·, A)` is the identity functor when `G` is the projection `C × D⁻ → C`. -/
def fstAdjunction (A : D) : 𝟭 C ⊣ param (CategoryTheory.Prod.fst C Dᵒᵖ) (op A) :=
  Adjunction.id

/-- Hagino, Example 3.5.3: when `G` is the projection, `H_A` is the identity and
`Left[F, G](A)` is an initial `F_A`-algebra. -/
noncomputable def leftAtOfInitial_fst (I : Algebra (param F A)) (hI : IsInitial I) :
    LeftAt F (CategoryTheory.Prod.fst C Dᵒᵖ) A :=
  leftAtOfInitial (fstAdjunction A) I hI

variable [HasBinaryCoproducts C]

/-- The binary coproduct functor `C × C ⥤ C`. -/
@[simps]
noncomputable def coprodFunctor : C × C ⥤ C where
  obj X := X.1 ⨿ X.2
  map f := coprod.map f.1 f.2

/-- The diagonal functor `G = Δ ∘ π₁ : C × D⁻ → C × C` of Example 3.5.4. -/
abbrev diagG : C × Dᵒᵖ ⥤ C × C :=
  CategoryTheory.Prod.fst C Dᵒᵖ ⋙ Functor.diag C

/-- The binary coproduct is left adjoint to the diagonal `G(·, A)`. -/
noncomputable def coprodAdjunction (A : D) : coprodFunctor ⊣ param (diagG (C := C)) (op A) :=
  Adjunction.mkOfHomEquiv
    { homEquiv X Y :=
        { toFun f := (coprod.inl ≫ f, coprod.inr ≫ f)
          invFun g := coprod.desc g.1 g.2
          left_inv f := (coprod.hom_ext (coprod.inl_desc _ _) (coprod.inr_desc _ _) :
            coprod.desc (coprod.inl ≫ f) (coprod.inr ≫ f) = f)
          right_inv g := _root_.Prod.ext (coprod.inl_desc _ _) (coprod.inr_desc _ _) }
      homEquiv_naturality_left_symm := by
        intro X' X Y f g
        exact (coprod.map_desc _ _ _ _).symm
      homEquiv_naturality_right := by
        intro X Y Y' f g
        exact _root_.Prod.ext (Category.assoc _ _ _).symm (Category.assoc _ _ _).symm }

/-- Hagino, Example 3.5.4: when `E = C × C` and `G_A` is the diagonal, `Left[F, G](A)` is given
by an initial `T_A`-algebra for `T_A(B) = F'_A(B) + F''_A(B)`, where `F_A = ⟨F'_A, F''_A⟩`. -/
noncomputable def leftAtOfInitial_diag {F : C × D ⥤ C × C}
    (I : Algebra (param F A ⋙ coprodFunctor)) (hI : IsInitial I) : LeftAt F diagG A :=
  leftAtOfInitial (coprodAdjunction A) I hI

end Examples

end CPL
