module

public import Mathlib.CategoryTheory.Endofunctor.Algebra
public import Mathlib.CategoryTheory.Limits.Shapes.IsTerminal
public import Mathlib.CategoryTheory.Limits.Shapes.Preorder.WellOrderContinuous
public import Mathlib.CategoryTheory.Limits.Shapes.Preorder.PrincipalSeg
public import Mathlib.Order.SuccPred.Limit
public import Mathlib.CategoryTheory.Limits.Creates
public import Mathlib.CategoryTheory.Limits.Preserves.Shapes.Preorder
public import Mathlib.CategoryTheory.SmallObject.TransfiniteIteration
public import Mathlib.CategoryTheory.Limits.Shapes.Terminal

/-!
# The transfinite initial chain (Hagino, footnote 10 of Prop 3.5.1)

When `T` is not ω-cocontinuous, the chain `0 → T(0) → T²(0) → ⋯` of Prop 3.5.1
(`CPL/Category/Adamek.lean`) may not converge at `ω`. Footnote 10 extends it along the ordinals:
`T^{α+1}(0) = T(T^α(0))` and `T^β(0) = colim_{α<β} T^α(0)` for a limit ordinal `β`.

Following Mathlib (`CategoryTheory.SmallObject`), ordinals are replaced by a well-ordered type `J`
with a bottom element and a successor function, and limit ordinals by `Order.IsSuccLimit`.
The chain is a functor `J ⥤ Coalgebra T`: the map `T^α(0) → T^{α+1}(0)` is a `T`-coalgebra
structure on `T^α(0)`, and the maps of the chain are coalgebra morphisms. `InitialChain T J`
describes such a chain up to isomorphism (bottom initial, successors `T` of the previous stage,
colimits at limit elements).

* `InitialChain.isInitial_algebra`: if the chain converges at `j`, i.e. the map
  `T^j(0) → T^{j+1}(0)` (the coalgebra structure of the `j`th stage) is an isomorphism, then its
  inverse makes `T^j(0)` an initial `T`-algebra. The proof shows by transfinite induction that
  every stage is a recursive coalgebra (`compat_exists`, `compat_unique`, see `Compat`).
* `initialChain`: the chain exists when `C` has an initial object and the colimits of shape `J`
  and `Set.Iio j` (`HasIterationOfShape J C`). It is Mathlib's transfinite iteration
  (`SmallObject.SuccStruct.iterationFunctor`) of the successor structure `⟨X, x⟩ ↦ ⟨T(X), T(x)⟩`
  on `T`-coalgebras, whose colimits are created by the forgetful functor (`createsColimit`).
* `isInitial_of_converges`: the two combined.

Prop 3.5.1 is the case of the chain up to `ω` (`J` is `ℕ` with a top element added), where
convergence at `ω` follows from the ω-cocontinuity of `T` (`CPL/Category/Adamek.lean`).

The chain need not converge: in `Type`, the covariant power set functor has no initial algebra
(by Lambek's lemma and Cantor's theorem), so its chain never converges, although `Type` has all
colimits. Convergence holds, for example, at a regular cardinal `κ` when `T` preserves colimits
of `κ`-chains; this is not formalized (`PLAN.md` §8).
-/

@[expose] public section

namespace CPL.Transfinite

open CategoryTheory Limits Endofunctor

universe w v u

variable {C : Type u} [Category.{v} C] (T : C ⥤ C)
variable (J : Type w) [LinearOrder J] [OrderBot J] [SuccOrder J]

/-- Hagino, footnote 10 of Prop 3.5.1: the transfinite chain `T^α(0)` indexed by a well-ordered
type `J`, given up to isomorphism as a functor into `T`-coalgebras: the structure of the stage
`T^α(0)` is the map `T^α(0) → T^{α+1}(0)`. -/
structure InitialChain where
  /-- The stages `T^α(0)` with their maps to the next stage. -/
  W : J ⥤ Coalgebra T
  /-- `T^⊥(0)` is initial. -/
  isInitial : IsInitial (W.obj ⊥).V
  /-- `T^{α+1}(0) ≅ T(T^α(0))`. -/
  succIso (j : J) (hj : ¬IsMax j) : T.obj (W.obj j).V ≅ (W.obj (Order.succ j)).V
  /-- The map `T^α(0) → T^{α+1}(0)` is the structure of the stage `T^α(0)`. -/
  map_succ (j : J) (hj : ¬IsMax j) :
    (W.map (homOfLE (Order.le_succ j))).f = (W.obj j).str ≫ (succIso j hj).hom
  /-- The structure of `T^{α+1}(0)` is `T` applied to that of `T^α(0)`. -/
  str_succ (j : J) (hj : ¬IsMax j) :
    T.map (W.obj j).str ≫ T.map (succIso j hj).hom =
      (succIso j hj).hom ≫ (W.obj (Order.succ j)).str
  /-- At a limit element `β`, `T^β(0) = colim_{α<β} T^α(0)`. -/
  isWellOrderContinuous : (W ⋙ Coalgebra.forget T).IsWellOrderContinuous

namespace InitialChain

variable {T J} (c : InitialChain T J)

/-- The map `T^i(0) → T^j(0)` of the chain, for `i ≤ j`. -/
abbrev w {i j : J} (h : i ≤ j) : (c.W.obj i).V ⟶ (c.W.obj j).V :=
  (c.W.map (homOfLE h)).f

@[reassoc]
theorem str_w {i j : J} (h : i ≤ j) :
    (c.W.obj i).str ≫ T.map (c.w h) = c.w h ≫ (c.W.obj j).str :=
  (c.W.map (homOfLE h)).h

theorem str_succ_eq (j : J) (hj : ¬IsMax j) :
    (c.W.obj (Order.succ j)).str =
      (c.succIso j hj).inv ≫ T.map (c.W.obj j).str ≫ T.map (c.succIso j hj).hom :=
  (Iso.eq_inv_comp _).2 (c.str_succ j hj).symm

/-- The limit stage `T^β(0)` is the colimit of the earlier stages. -/
noncomputable def isColimit (j : J) (hj : Order.IsSuccLimit j) :
    IsColimit ((Set.principalSegIio j).cocone (c.W ⋙ Coalgebra.forget T)) :=
  haveI := c.isWellOrderContinuous
  (c.W ⋙ Coalgebra.forget T).isColimitOfIsWellOrderContinuous j hj

variable (B : Algebra T)

/-- A morphism `f : T^j(0) → B` compatible with the algebra `B`: `f = b ∘ T(f) ∘ w_j`, where
`w_j : T^j(0) → T^{j+1}(0)`. These form a cocone over the chain (`compat_unique`).

In other words, `f` is a coalgebra-to-algebra morphism from the coalgebra `⟨T^j(0), w_j⟩` to
`B`. `compat_unique` and `compat_exists` together say that every stage of the chain is a
*recursive coalgebra*: it has a unique coalgebra-to-algebra morphism to every algebra (Osius,
"Categorical set theory: a characterization of the category of sets", J. Pure Appl. Algebra 4,
1974; Taylor, *Practical Foundations of Mathematics*, Cambridge University Press, 1999, Ch. 6).
This is Example 7.4.3(5) of Adámek, Milius and Moss, *Initial Algebras and Terminal Coalgebras:
The Theory of Fixed Points of Functors*, Cambridge University Press, 2025, which derives it from
the closure of recursive coalgebras under `T` and under colimits; here it is proved directly by
transfinite induction. A recursive coalgebra whose structure is an isomorphism is the inverse of
an initial algebra (Capretta, Uustalu and Vene, "Recursive coalgebras from comonads", Inform. and
Comput. 204(4), 2006, Prop 7(a); Adámek, Milius and Moss, Prop 7.4.2(2)), since its
coalgebra-to-algebra morphisms are the algebra morphisms out of the inverse (`compat_iff`); this
is `isInitial_algebra`. -/
def Compat (j : J) (f : (c.W.obj j).V ⟶ B.a) : Prop :=
  (c.W.obj j).str ≫ T.map f ≫ B.str = f

theorem Compat.restrict {i j : J} (h : i ≤ j) {f : (c.W.obj j).V ⟶ B.a} (hf : c.Compat B j f) :
    c.Compat B i (c.w h ≫ f) := by
  unfold Compat at hf ⊢
  rw [T.map_comp, Category.assoc, c.str_w_assoc, hf]

theorem Compat.eq_succ {j : J} (hj : ¬IsMax j) {f : (c.W.obj (Order.succ j)).V ⟶ B.a}
    (hf : c.Compat B (Order.succ j) f) :
    f = (c.succIso j hj).inv ≫ T.map (c.w (Order.le_succ j) ≫ f) ≫ B.str := by
  calc f = (c.W.obj (Order.succ j)).str ≫ T.map f ≫ B.str := hf.symm
    _ = (c.succIso j hj).inv ≫ T.map ((c.W.obj j).str ≫ (c.succIso j hj).hom ≫ f) ≫ B.str := by
      rw [c.str_succ_eq j hj, T.map_comp, T.map_comp]
      simp only [Category.assoc]
    _ = _ := by rw [show c.w (Order.le_succ j) = _ from c.map_succ j hj, Category.assoc]

variable [WellFoundedLT J]

/-- A compatible morphism `T^j(0) → B` is unique (uniqueness for the recursive coalgebra
`⟨T^j(0), w_j⟩`, see `Compat`). -/
theorem compat_unique (j : J) (f g : (c.W.obj j).V ⟶ B.a) (hf : c.Compat B j f)
    (hg : c.Compat B j g) : f = g := by
  induction j using SuccOrder.limitRecOn with
  | isMin j hj =>
    obtain rfl := hj.eq_bot
    exact c.isInitial.hom_ext f g
  | succ j hj ih =>
    rw [hf.eq_succ c B hj, hg.eq_succ c B hj,
      ih _ _ (hf.restrict c B (Order.le_succ j)) (hg.restrict c B (Order.le_succ j))]
  | isSuccLimit j hj ih =>
    refine (c.isColimit j hj).hom_ext fun i => ?_
    exact ih i.1 i.2 _ _ (hf.restrict c B i.2.le) (hg.restrict c B i.2.le)

/-- A compatible morphism `T^j(0) → B` exists, by transfinite induction on `j` (existence for
the recursive coalgebra `⟨T^j(0), w_j⟩`, see `Compat`). -/
theorem compat_exists (j : J) : ∃ f, c.Compat B j f := by
  induction j using SuccOrder.limitRecOn with
  | isMin j hj =>
    obtain rfl := hj.eq_bot
    exact ⟨c.isInitial.to B.a, c.isInitial.hom_ext _ _⟩
  | succ j hj ih =>
    obtain ⟨f, hf⟩ := ih
    refine ⟨(c.succIso j hj).inv ≫ T.map f ≫ B.str, ?_⟩
    have e : T.map (c.succIso j hj).hom ≫ T.map ((c.succIso j hj).inv ≫ T.map f ≫ B.str) =
        T.map (T.map f ≫ B.str) := by
      rw [← T.map_comp, Iso.hom_inv_id_assoc]
    calc (c.W.obj (Order.succ j)).str ≫ T.map ((c.succIso j hj).inv ≫ T.map f ≫ B.str) ≫ B.str
        = (c.succIso j hj).inv ≫ T.map (c.W.obj j).str ≫ (T.map (c.succIso j hj).hom ≫
            T.map ((c.succIso j hj).inv ≫ T.map f ≫ B.str)) ≫ B.str := by
          rw [c.str_succ_eq j hj]
          simp only [Category.assoc]
      _ = (c.succIso j hj).inv ≫ T.map ((c.W.obj j).str ≫ T.map f ≫ B.str) ≫ B.str := by
          rw [e, T.map_comp (c.W.obj j).str (T.map f ≫ B.str)]
          simp only [Category.assoc]
      _ = _ := by rw [hf]
  | isSuccLimit j hj ih =>
    choose fs hfs using ih
    let s : Cocone ((Set.principalSegIio j).monotone.functor ⋙ c.W ⋙ Coalgebra.forget T) :=
      { pt := B.a
        ι :=
          { app i := fs i.1 i.2
            naturality i i' h := by
              exact (c.compat_unique B i.1 _ _ ((hfs i'.1 i'.2).restrict c B (leOfHom h))
                (hfs i.1 i.2)).trans (Category.comp_id _).symm } }
    obtain ⟨d, hd⟩ : ∃ d : (c.W.obj j).V ⟶ B.a, ∀ i : Set.Iio j, c.w i.2.le ≫ d = fs i.1 i.2 :=
      ⟨(c.isColimit j hj).desc s, (c.isColimit j hj).fac s⟩
    refine ⟨d, (c.isColimit j hj).hom_ext fun i => ?_⟩
    change c.w i.2.le ≫ _ = c.w i.2.le ≫ d
    have hT : T.map (c.w i.2.le) ≫ T.map d = T.map (fs i.1 i.2) := by
      rw [← T.map_comp, hd i]
    rw [hd i, ← Category.assoc, ← c.str_w, Category.assoc, reassoc_of% hT]
    exact hfs i.1 i.2

variable (j : J) [IsIso (c.W.obj j).str]

/-- If the chain converges at `j` (the map `T^j(0) → T^{j+1}(0)` is an isomorphism), the inverse
makes `T^j(0)` a `T`-algebra. -/
noncomputable def algebra : Algebra T :=
  ⟨(c.W.obj j).V, inv (c.W.obj j).str⟩

omit [WellFoundedLT J] in
theorem compat_iff (f : (c.W.obj j).V ⟶ B.a) :
    c.Compat B j f ↔ T.map f ≫ B.str = inv (c.W.obj j).str ≫ f :=
  (IsIso.eq_inv_comp _).symm

/-- Hagino, footnote 10 of Prop 3.5.1: if the transfinite chain converges at `j`, then `T^j(0)`
is an initial `T`-algebra. -/
noncomputable def isInitial_algebra : IsInitial (c.algebra j) :=
  IsInitial.ofUniqueHom
    (fun B => ⟨(c.compat_exists B j).choose,
      (c.compat_iff B j _).1 (c.compat_exists B j).choose_spec⟩)
    (fun B g => Algebra.Hom.ext
      (c.compat_unique B j _ _ ((c.compat_iff B j _).2 g.h) (c.compat_exists B j).choose_spec))

end InitialChain

/-! ## Colimits of coalgebras

The forgetful functor `Coalgebra T ⥤ C` creates colimits: the colimit of the carriers carries a
unique coalgebra structure making the coprojections coalgebra morphisms. -/

section Colimits

variable {T}

/-- A clean-typed form of the naturality of `strCocone`. -/
theorem str_comp_map {X Y P : C} (sx : X ⟶ T.obj X) (sy : Y ⟶ T.obj Y) (g : X ⟶ Y)
    (hg : sx ≫ T.map g = g ≫ sy) (ιx : X ⟶ P) (ιy : Y ⟶ P) (w : g ≫ ιy = ιx) :
    g ≫ sy ≫ T.map ιy = sx ≫ T.map ιx := by
  rw [← Category.assoc, ← hg, Category.assoc, ← T.map_comp, w]

/-- A clean-typed form of the condition on the morphism out of the colimit coalgebra. -/
theorem str_comp_desc {X P Q : C} (sx : X ⟶ T.obj X) (sP : P ⟶ T.obj P) (sQ : Q ⟶ T.obj Q)
    (ι : X ⟶ P) (hι : ι ≫ sP = sx ≫ T.map ι) (d : P ⟶ Q) (φ : X ⟶ Q) (hd : ι ≫ d = φ)
    (hφ : sx ≫ T.map φ = φ ≫ sQ) : ι ≫ sP ≫ T.map d = ι ≫ d ≫ sQ := by
  rw [← Category.assoc, hι, Category.assoc, ← T.map_comp, hd, ← Category.assoc, hd, hφ]

variable {K : Type*} [Category K] (D : K ⥤ Coalgebra T)

/-- The cocone `T(D(k)) → T(colim)` that induces the structure of the colimit. -/
@[simps]
def strCocone (c : Cocone (D ⋙ Coalgebra.forget T)) : Cocone (D ⋙ Coalgebra.forget T) where
  pt := T.obj c.pt
  ι :=
    { app k := (D.obj k).str ≫ T.map (c.ι.app k)
      naturality _ _ f :=
        (str_comp_map _ _ _ (D.map f).h _ _ (c.w f)).trans (Category.comp_id _).symm }

variable {c : Cocone (D ⋙ Coalgebra.forget T)} (hc : IsColimit c)

/-- The coalgebra structure of the colimit. -/
noncomputable def colimitCoalgebra : Coalgebra T :=
  ⟨c.pt, hc.desc (strCocone D c)⟩

theorem ι_str (k : K) :
    c.ι.app k ≫ (colimitCoalgebra D hc).str = (D.obj k).str ≫ T.map (c.ι.app k) :=
  hc.fac (strCocone D c) k

/-- The lifted cocone of coalgebras. -/
@[simps]
noncomputable def liftedCocone : Cocone D where
  pt := colimitCoalgebra D hc
  ι :=
    { app k := ⟨c.ι.app k, (ι_str D hc k).symm⟩
      naturality _ _ f := Coalgebra.Hom.ext ((c.w f).trans (Category.comp_id _).symm) }

/-- The lifted cocone is a colimit. -/
noncomputable def isColimitLiftedCocone : IsColimit (liftedCocone D hc) where
  desc s :=
    { f := hc.desc ((Coalgebra.forget T).mapCocone s)
      h := hc.hom_ext fun k => str_comp_desc _ _ _ _ (ι_str D hc k) _ _
        (hc.fac ((Coalgebra.forget T).mapCocone s) k) (s.ι.app k).h }
  fac s k := Coalgebra.Hom.ext (hc.fac ((Coalgebra.forget T).mapCocone s) k)
  uniq s m hm := Coalgebra.Hom.ext (hc.uniq ((Coalgebra.forget T).mapCocone s) m.f
    fun k => congrArg Coalgebra.Hom.f (hm k))

noncomputable instance createsColimit : CreatesColimit D (Coalgebra.forget T) :=
  createsColimitOfReflectsIso fun _ hc =>
    { liftedCocone := liftedCocone D hc
      validLift := Cocone.ext (Iso.refl _) fun _ => Category.comp_id _
      makesColimit := isColimitLiftedCocone D hc }

noncomputable instance (K : Type*) [Category K] :
    CreatesColimitsOfShape K (Coalgebra.forget T) where

end Colimits

/-! ## The chain exists -/

section Existence

variable [HasInitial C]

/-- The successor structure on `T`-coalgebras that iterates `T` from `0`: the successor of
`⟨X, x⟩` is `⟨T(X), T(x)⟩`, reached by `x` itself. -/
@[simps]
noncomputable def succStruct : SmallObject.SuccStruct (Coalgebra T) where
  X₀ := ⟨⊥_ C, initial.to _⟩
  succ X := ⟨T.obj X.V, T.map X.str⟩
  toSucc X := ⟨X.str, rfl⟩

variable [WellFoundedLT J] [HasIterationOfShape J C]

instance hasIterationOfShape : HasIterationOfShape J (Coalgebra T) where
  hasColimitsOfShape_of_isSuccLimit j hj :=
    haveI := hasColimitsOfShape_of_isSuccLimit C j hj
    hasColimitsOfShape_of_hasColimitsOfShape_createsColimitsOfShape (Coalgebra.forget T)
  hasColimitsOfShape :=
    hasColimitsOfShape_of_hasColimitsOfShape_createsColimitsOfShape (Coalgebra.forget T)

instance : PreservesWellOrderContinuousOfShape J (Coalgebra.forget T) where
  preservesColimitsOfShape j hj :=
    haveI := hasColimitsOfShape_of_isSuccLimit C j hj
    inferInstance

/-- Hagino, footnote 10 of Prop 3.5.1: the transfinite chain `T^α(0)` exists in a category with
an initial object and colimits of the chains indexed by `J` and by its initial segments below
limit elements. It is built with Mathlib's transfinite iteration of a successor structure. -/
noncomputable def initialChain : InitialChain T J where
  W := (succStruct T).iterationFunctor J
  isInitial := initialIsInitial.ofIso
    ((Coalgebra.forget T).mapIso ((succStruct T).iterationFunctorObjBotIso J)).symm
  succIso j hj :=
    ((Coalgebra.forget T).mapIso ((succStruct T).iterationFunctorObjSuccIso j hj)).symm
  map_succ j hj := congrArg Coalgebra.Hom.f ((succStruct T).iterationFunctor_map_succ j hj)
  str_succ j hj := ((succStruct T).iterationFunctorObjSuccIso j hj).inv.h
  isWellOrderContinuous := inferInstance

/-- Hagino, footnote 10 of Prop 3.5.1: if the transfinite chain converges at `j`, then
`T^j(0)` is an initial `T`-algebra. -/
noncomputable def isInitial_of_converges (j : J) [IsIso ((initialChain T J).W.obj j).str] :
    IsInitial ((initialChain T J).algebra j) :=
  (initialChain T J).isInitial_algebra j

/-- The hypotheses can be met: the chain indexed by `ℕ` exists in `Type` for any `T`. -/
noncomputable example (T : Type ⥤ Type) : InitialChain T ℕ :=
  initialChain T ℕ

end Existence

end CPL.Transfinite
