module

public import Mathlib.CategoryTheory.Endofunctor.Algebra
public import Mathlib.CategoryTheory.Functor.OfSequence
public import Mathlib.CategoryTheory.Limits.Preserves.Basic
public import Mathlib.CategoryTheory.Limits.Shapes.IsTerminal
public import Mathlib.CategoryTheory.Limits.Shapes.Terminal

/-!
# Initial algebras as colimits of ω-chains (Hagino, Prop 3.5.1; Adámek's theorem)

For an endofunctor `T : C ⥤ C` of a category with an initial object `0`:

* `Adamek.initialChain T` is the ω-chain `0 → T(0) → T²(0) → ⋯` (the first morphism is the unique
  one out of `0`, the others are its images under `Tⁿ`).
* If `c` is a colimit cocone of this chain and `T` maps it to a colimit cocone, then `c.pt` with
  the morphism `T(colim) ≅ colim_n Tⁿ⁺¹(0) → colim` is an initial `T`-algebra
  (`Adamek.algebra`, `Adamek.algebra_isInitial`).
* `Adamek.initialAlgebra` states it as in the paper: if the chain has a colimit and `T`
  preserves it, then `colimit (initialChain T)` carries an initial `T`-algebra.
  Under the paper's hypotheses, `[HasColimitsOfShape ℕ C]` (ω-cocomplete) and
  `[PreservesColimitsOfShape ℕ T]` (ω-cocontinuous), the instances it needs are found
  automatically.

Dually, for a terminal object `1`, the limit of `1 ← T(1) ← T²(1) ← ⋯` is a final `T`-coalgebra
when `T` preserves it (`Adamek.terminalChain`, `Adamek.coalgebra_isTerminal`,
`Adamek.terminalCoalgebra`).

The paper assumes only that `C` has colimits of ω-chains. The construction also needs the initial
object `0` (dually the terminal object `1`); see `docs/deviations.md`, D21.
-/

@[expose] public section

namespace CPL.Adamek

open CategoryTheory Limits Endofunctor

universe v u

variable {C : Type u} [Category.{v} C] (T : C ⥤ C)

/-! ## Initial algebras -/

section Initial

variable [HasInitial C]

/-- `Tⁿ(0)`. -/
noncomputable def iterObj : ℕ → C
  | 0 => ⊥_ C
  | n + 1 => T.obj (iterObj n)

/-- `Tⁿ(!) : Tⁿ(0) → Tⁿ⁺¹(0)`. -/
noncomputable def iterMap : (n : ℕ) → iterObj T n ⟶ iterObj T (n + 1)
  | 0 => initial.to _
  | n + 1 => T.map (iterMap n)

/-- Hagino, Prop 3.5.1: the ω-chain `0 → T(0) → T²(0) → ⋯`. -/
noncomputable abbrev initialChain : ℕ ⥤ C :=
  Functor.ofSequence (iterMap T)

variable {T}

/-- The cocone `c` with its first leg dropped, as a cocone over `T` applied to the chain:
its legs are `c.ι_{n+1} : T(Tⁿ(0)) → c.pt`. -/
noncomputable def shiftCocone (c : Cocone (initialChain T)) : Cocone (initialChain T ⋙ T) where
  pt := c.pt
  ι := NatTrans.ofSequence (fun n => c.ι.app (n + 1)) (fun n => by
    have h := c.w (homOfLE (Nat.le_add_right (n + 1) 1))
    rw [Functor.ofSequence_map_homOfLE_succ] at h
    rw [CategoryTheory.Functor.comp_map, Functor.ofSequence_map_homOfLE_succ,
      Functor.const_obj_map]
    exact h.trans (Category.comp_id _).symm)

variable {c : Cocone (initialChain T)}

/-- The structure morphism `T(colim) → colim`. Since `T` preserves the colimit, `T(c.pt)` is a
colimit of the shifted chain `n ↦ Tⁿ⁺¹(0)`; the shifted chain's colimit maps back to `c.pt`
via the legs `ιₙ₊₁` (`shiftCocone`), and `str` is the induced morphism, characterised by
`T(ιₙ) ≫ str = ιₙ₊₁` (`map_ι_str`). -/
noncomputable def str (hT : IsColimit (T.mapCocone c)) : T.obj c.pt ⟶ c.pt :=
  hT.desc (shiftCocone c)

@[reassoc]
theorem map_ι_str (hT : IsColimit (T.mapCocone c)) (n : ℕ) :
    T.map (c.ι.app n) ≫ str hT = c.ι.app (n + 1) :=
  hT.fac (shiftCocone c) n

/-- Hagino, Prop 3.5.1: the `T`-algebra on the colimit of the chain. -/
noncomputable def algebra (hT : IsColimit (T.mapCocone c)) : Algebra T :=
  ⟨c.pt, str hT⟩

/-- The legs `Tⁿ(0) → B` of the cocone of an algebra `⟨B, b⟩`: `!` and `b ∘ T(fₙ)`. -/
noncomputable def toAlgebraApp (B : Algebra T) : (n : ℕ) → iterObj T n ⟶ B.a
  | 0 => initial.to _
  | n + 1 => T.map (toAlgebraApp B n) ≫ B.str

theorem iterMap_toAlgebraApp (B : Algebra T) :
    ∀ n, iterMap T n ≫ toAlgebraApp B (n + 1) = toAlgebraApp B n
  | 0 => initial.hom_ext _ _
  | n + 1 => by
    change T.map (iterMap T n) ≫ T.map (toAlgebraApp B (n + 1)) ≫ B.str =
      T.map (toAlgebraApp B n) ≫ B.str
    rw [← T.map_comp_assoc, iterMap_toAlgebraApp B n]

/-- The cocone of the chain on the carrier of an algebra. -/
noncomputable def toAlgebraCocone (B : Algebra T) : Cocone (initialChain T) where
  pt := B.a
  ι := NatTrans.ofSequence (toAlgebraApp B) (fun n => by
    rw [Functor.ofSequence_map_homOfLE_succ, Functor.const_obj_map]
    exact (iterMap_toAlgebraApp B n).trans (Category.comp_id _).symm)

/-- The morphism out of the colimit given by the cocone of an algebra. -/
noncomputable def descHom (hc : IsColimit c) (B : Algebra T) : c.pt ⟶ B.a :=
  hc.desc (toAlgebraCocone B)

theorem ι_descHom (hc : IsColimit c) (B : Algebra T) (n : ℕ) :
    c.ι.app n ≫ descHom hc B = toAlgebraApp B n :=
  hc.fac (toAlgebraCocone B) n

/-- The morphism of algebras out of the colimit. -/
noncomputable def desc (hc : IsColimit c) (hT : IsColimit (T.mapCocone c)) (B : Algebra T) :
    algebra hT ⟶ B where
  f := descHom hc B
  h := hT.hom_ext fun n => by
    change T.map (c.ι.app n) ≫ T.map (descHom hc B) ≫ B.str =
      T.map (c.ι.app n) ≫ str hT ≫ descHom hc B
    exact (T.map_comp_assoc _ _ _).symm.trans
      ((congrArg (fun x => T.map x ≫ B.str) (ι_descHom hc B n)).trans
        ((ι_descHom hc B (n + 1)).symm.trans
          ((congrArg (· ≫ descHom hc B) (map_ι_str hT n)).symm.trans (Category.assoc _ _ _))))

/-- A morphism of algebras out of the colimit agrees with the cocone of the algebra. -/
theorem ι_comp_hom (hT : IsColimit (T.mapCocone c)) {B : Algebra T} (g : algebra hT ⟶ B) :
    ∀ n, c.ι.app n ≫ g.f = toAlgebraApp B n
  | 0 => initial.hom_ext _ _
  | n + 1 => by
    have hg : T.map g.f ≫ B.str = str hT ≫ g.f := g.h
    change c.ι.app (n + 1) ≫ g.f = T.map (toAlgebraApp B n) ≫ B.str
    exact (congrArg (· ≫ g.f) (map_ι_str hT n)).symm.trans
      ((Category.assoc _ _ _).trans ((congrArg (T.map (c.ι.app n) ≫ ·) hg).symm.trans
        ((T.map_comp_assoc _ _ _).symm.trans
          (congrArg (fun x => T.map x ≫ B.str) (ι_comp_hom hT g n)))))

/-- Hagino, Prop 3.5.1 (Adámek's theorem): if `c` is a colimit of `0 → T(0) → T²(0) → ⋯` and `T`
maps it to a colimit, then `⟨c.pt, str⟩` is an initial `T`-algebra. -/
noncomputable def algebra_isInitial (hc : IsColimit c) (hT : IsColimit (T.mapCocone c)) :
    IsInitial (algebra hT) :=
  IsInitial.ofUniqueHom (desc hc hT) fun B g =>
    Algebra.Hom.ext (hc.uniq (toAlgebraCocone B) g.f (ι_comp_hom hT g))

variable (T)

/-- Hagino, Prop 3.5.1: if the chain `0 → T(0) → T²(0) → ⋯` has a colimit and `T` preserves it,
the colimit carries an initial `T`-algebra. -/
noncomputable def initialAlgebra [HasColimit (initialChain T)]
    [PreservesColimit (initialChain T) T] : Algebra T :=
  algebra (isColimitOfPreserves T (colimit.isColimit (initialChain T)))

@[simp]
theorem initialAlgebra_a [HasColimit (initialChain T)] [PreservesColimit (initialChain T) T] :
    (initialAlgebra T).a = colimit (initialChain T) :=
  rfl

/-- Hagino, Prop 3.5.1: `initialAlgebra T` is initial. -/
noncomputable def initialAlgebra_isInitial [HasColimit (initialChain T)]
    [PreservesColimit (initialChain T) T] : IsInitial (initialAlgebra T) :=
  algebra_isInitial (colimit.isColimit _) _

end Initial

/-! ## Final coalgebras -/

section Terminal

variable [HasTerminal C]

/-- `Tⁿ(1)`. -/
noncomputable def coiterObj : ℕ → C
  | 0 => ⊤_ C
  | n + 1 => T.obj (coiterObj n)

/-- `Tⁿ(!) : Tⁿ⁺¹(1) → Tⁿ(1)`. -/
noncomputable def coiterMap : (n : ℕ) → coiterObj T (n + 1) ⟶ coiterObj T n
  | 0 => terminal.from _
  | n + 1 => T.map (coiterMap n)

/-- Hagino, Thm 3.5.5 (dual of Prop 3.5.1): the ω-chain `1 ← T(1) ← T²(1) ← ⋯`. -/
noncomputable abbrev terminalChain : ℕᵒᵖ ⥤ C :=
  Functor.ofOpSequence (coiterMap T)

variable {T}

/-- The cone `c` with its first leg dropped, as a cone over `T` applied to the chain. -/
noncomputable def shiftCone (c : Cone (terminalChain T)) : Cone (terminalChain T ⋙ T) where
  pt := c.pt
  π := NatTrans.ofOpSequence (fun n => c.π.app ⟨n + 1⟩) (fun n => by
    have h := c.w (homOfLE (Nat.le_add_right (n + 1) 1)).op
    rw [Functor.ofOpSequence_map_homOfLE_succ] at h
    rw [CategoryTheory.Functor.comp_map, Functor.ofOpSequence_map_homOfLE_succ,
      Functor.const_obj_map]
    exact (Category.id_comp _).trans h.symm)

variable {c : Cone (terminalChain T)}

/-- The structure morphism `lim → T(lim)`. -/
noncomputable def costr (hT : IsLimit (T.mapCone c)) : c.pt ⟶ T.obj c.pt :=
  hT.lift (shiftCone c)

@[reassoc]
theorem costr_map_π (hT : IsLimit (T.mapCone c)) (n : ℕ) :
    costr hT ≫ T.map (c.π.app ⟨n⟩) = c.π.app ⟨n + 1⟩ :=
  hT.fac (shiftCone c) ⟨n⟩

/-- Hagino, Thm 3.5.5 (dual of Prop 3.5.1): the `T`-coalgebra on the limit of the chain. -/
noncomputable def coalgebra (hT : IsLimit (T.mapCone c)) : Coalgebra T :=
  ⟨c.pt, costr hT⟩

/-- The legs `B → Tⁿ(1)` of the cone of a coalgebra `⟨B, b⟩`: `!` and `T(fₙ) ∘ b`. -/
noncomputable def ofCoalgebraApp (B : Coalgebra T) : (n : ℕ) → B.V ⟶ coiterObj T n
  | 0 => terminal.from _
  | n + 1 => B.str ≫ T.map (ofCoalgebraApp B n)

theorem ofCoalgebraApp_coiterMap (B : Coalgebra T) :
    ∀ n, ofCoalgebraApp B (n + 1) ≫ coiterMap T n = ofCoalgebraApp B n
  | 0 => terminal.hom_ext _ _
  | n + 1 => by
    change (B.str ≫ T.map (ofCoalgebraApp B (n + 1))) ≫ T.map (coiterMap T n) =
      B.str ≫ T.map (ofCoalgebraApp B n)
    rw [Category.assoc, ← T.map_comp, ofCoalgebraApp_coiterMap B n]

/-- The cone of the chain on the carrier of a coalgebra. -/
noncomputable def ofCoalgebraCone (B : Coalgebra T) : Cone (terminalChain T) where
  pt := B.V
  π := NatTrans.ofOpSequence (ofCoalgebraApp B) (fun n => by
    rw [Functor.ofOpSequence_map_homOfLE_succ, Functor.const_obj_map]
    exact (Category.id_comp _).trans (ofCoalgebraApp_coiterMap B n).symm)

/-- The morphism into the limit given by the cone of a coalgebra. -/
noncomputable def liftHom (hc : IsLimit c) (B : Coalgebra T) : B.V ⟶ c.pt :=
  hc.lift (ofCoalgebraCone B)

theorem liftHom_π (hc : IsLimit c) (B : Coalgebra T) (n : ℕ) :
    liftHom hc B ≫ c.π.app ⟨n⟩ = ofCoalgebraApp B n :=
  hc.fac (ofCoalgebraCone B) ⟨n⟩

/-- The morphism of coalgebras into the limit. -/
noncomputable def lift (hc : IsLimit c) (hT : IsLimit (T.mapCone c)) (B : Coalgebra T) :
    B ⟶ coalgebra hT where
  f := liftHom hc B
  h := hT.hom_ext fun n => by
    change (B.str ≫ T.map (liftHom hc B)) ≫ T.map (c.π.app ⟨n.unop⟩) =
      (liftHom hc B ≫ costr hT) ≫ T.map (c.π.app ⟨n.unop⟩)
    exact (Category.assoc _ _ _).trans ((congrArg (B.str ≫ ·) (T.map_comp _ _).symm).trans
      ((congrArg (fun x => B.str ≫ T.map x) (liftHom_π hc B n.unop)).trans
        ((liftHom_π hc B (n.unop + 1)).symm.trans
          ((congrArg (liftHom hc B ≫ ·) (costr_map_π hT n.unop)).symm.trans
            (Category.assoc _ _ _).symm))))

/-- A morphism of coalgebras into the limit agrees with the cone of the coalgebra. -/
theorem hom_comp_π (hT : IsLimit (T.mapCone c)) {B : Coalgebra T} (g : B ⟶ coalgebra hT) :
    ∀ n, g.f ≫ c.π.app ⟨n⟩ = ofCoalgebraApp B n
  | 0 => terminal.hom_ext _ _
  | n + 1 => by
    have hg : B.str ≫ T.map g.f = g.f ≫ costr hT := g.h
    change g.f ≫ c.π.app ⟨n + 1⟩ = B.str ≫ T.map (ofCoalgebraApp B n)
    exact (congrArg (g.f ≫ ·) (costr_map_π hT n)).symm.trans
      ((Category.assoc _ _ _).symm.trans ((congrArg (· ≫ T.map (c.π.app ⟨n⟩)) hg).symm.trans
        ((Category.assoc _ _ _).trans ((congrArg (B.str ≫ ·) (T.map_comp _ _)).symm.trans
          (congrArg (fun x => B.str ≫ T.map x) (hom_comp_π hT g n))))))

/-- Hagino, Thm 3.5.5 (dual of Prop 3.5.1): if `c` is a limit of `1 ← T(1) ← T²(1) ← ⋯` and `T`
maps it to a limit, then `⟨c.pt, costr⟩` is a final `T`-coalgebra. -/
noncomputable def coalgebra_isTerminal (hc : IsLimit c) (hT : IsLimit (T.mapCone c)) :
    IsTerminal (coalgebra hT) :=
  IsTerminal.ofUniqueHom (lift hc hT) fun B g =>
    Coalgebra.Hom.ext (hc.uniq (ofCoalgebraCone B) g.f fun n => hom_comp_π hT g n.unop)

variable (T)

/-- Hagino, Thm 3.5.5 (dual of Prop 3.5.1): if the chain `1 ← T(1) ← T²(1) ← ⋯` has a limit and
`T` preserves it, the limit carries a final `T`-coalgebra. -/
noncomputable def terminalCoalgebra [HasLimit (terminalChain T)]
    [PreservesLimit (terminalChain T) T] : Coalgebra T :=
  coalgebra (isLimitOfPreserves T (limit.isLimit (terminalChain T)))

@[simp]
theorem terminalCoalgebra_V [HasLimit (terminalChain T)] [PreservesLimit (terminalChain T) T] :
    (terminalCoalgebra T).V = limit (terminalChain T) :=
  rfl

/-- Hagino, Thm 3.5.5 (dual of Prop 3.5.1): `terminalCoalgebra T` is final. -/
noncomputable def terminalCoalgebra_isTerminal [HasLimit (terminalChain T)]
    [PreservesLimit (terminalChain T) T] : IsTerminal (terminalCoalgebra T) :=
  coalgebra_isTerminal (limit.isLimit _) _

end Terminal

end CPL.Adamek
