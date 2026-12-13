module

public import CPL.CSL.FreeModel

/-!
# Initiality of the free structure (Hagino, Thm 2.6.9)

For every CSL structure `⟨D, ζ⟩` satisfying `Θ` there is exactly one structure morphism from the
free structure `⟨C, ξ⟩`: the functor `T(K) = ζK`, `T(⟨e⟩) = ζe`. It is well defined by the
soundness of `≡` (`FreeCat.Rel.sound`).

Main definitions:

* `FreeCat.lift`: the structure morphism `T : ⟨C, ξ⟩ → ⟨D, ζ⟩`.

Main results:

* `FreeCat.lift_unique`: every structure morphism `⟨C, ξ⟩ → ⟨D, ζ⟩` is `T`.
* `FreeCat.initial`: Hagino, Thm 2.6.9.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp

universe v u v₁ u₁

namespace VarCat

variable {C : Type u₁} [Category.{v₁} C] {D : Type u} [Category.{v} D]

/-- `T^v(ofHom f) = ofHom (T f)`. -/
theorem map_ofHom (T : C ⥤ D) (v : Var) {X Y : C} (f : v.src X Y ⟶ v.tgt X Y)
    (h : v = .fixed → X = Y) :
    (VarCat.map T v).map (VarCat.ofHom v f h) ≍
      VarCat.ofHom v (X := T.obj X) (Y := T.obj Y)
        (eqToHom (Var.src_map T.obj _ _ _).symm ≫ T.map f ≫ eqToHom (Var.tgt_map T.obj _ _ _))
        (fun hv => congrArg T.obj (h hv)) := by
  have key : ∀ {X' Y' : D} (p : X' = X') (q : Y' = Y') (g : X' ⟶ Y'),
      g = eqToHom p ≫ g ≫ eqToHom q := by
    intros; simp
  cases v with
  | pos => exact heq_of_eq (key _ _ (T.map f))
  | neg => exact heq_of_eq (key _ _ (T.map f))
  | free => rfl
  | fixed =>
    obtain rfl := h rfl
    exact heq_of_eq (Subsingleton.elim _ _)

end VarCat

namespace FreeCat

variable {S : CSig} {Θ : CTheory S} {D : Type u} [Category.{v} D]

theorem toObj_eq_of_fixed (v : Var) (hv : v ≠ .free) {X Y : VarCat (FreeCat Θ) v} (g : X ⟶ Y)
    (hfx : v = .fixed) : toObj v hv X = toObj v hv Y := by
  subst hfx; exact VarCat.fixed_eq (C := FreeCat Θ) g

theorem mapObj_eq (T : FreeCat Θ ⥤ D) (v : Var) (hv : v ≠ .free) (X : VarCat (FreeCat Θ) v) :
    (VarCat.map T v).obj X = VarCat.ofC v (T.obj (toObj v hv X)) := by
  cases v <;> rfl

theorem ofC_toObj (v : Var) (hv : v ≠ .free) (X : VarCat (FreeCat Θ) v) :
    VarCat.ofC v (toObj v hv X) = X := by
  cases v <;> rfl

/-- A morphism of `C^v` is `ofHom` of its representative. -/
theorem ofHom_repV (v : Var) (hv : v ≠ .free) {X Y : VarCat (FreeCat Θ) v} (g : X ⟶ Y) :
    VarCat.ofHom v (X := toObj v hv X) (Y := toObj v hv Y) (mk (repV v hv g).1 (repV v hv g).2)
      (toObj_eq_of_fixed v hv g) ≍ g := by
  cases v with
  | pos => exact heq_of_eq (mk_rep (VarCat.homPos g))
  | neg => exact heq_of_eq (mk_rep (VarCat.homNeg g))
  | fixed => exact heq_of_eq (Subsingleton.elim _ _)
  | free => exact absurd rfl hv

/-- `T^v(g) = ofHom (T⟨e⟩)` for the representative `e` of `g`. -/
theorem map_repV (T : FreeCat Θ ⥤ D) (v : Var) (hv : v ≠ .free) {X Y : VarCat (FreeCat Θ) v}
    (g : X ⟶ Y) :
    (VarCat.map T v).map g ≍
      VarCat.ofHom v (X := T.obj (toObj v hv X)) (Y := T.obj (toObj v hv Y))
        (eqToHom (Var.src_map T.obj _ _ _).symm ≫ T.map (mk (repV v hv g).1 (repV v hv g).2) ≫
          eqToHom (Var.tgt_map T.obj _ _ _))
        (fun hfx => congrArg T.obj (toObj_eq_of_fixed v hv g hfx)) := by
  refine (Functor.map_heq_of_heq _ (ofC_toObj v hv X).symm (ofC_toObj v hv Y).symm
    (ofHom_repV v hv g).symm).trans ?_
  exact VarCat.map_ofHom T v _ _

variable (hS : S.Γ.NoFree) (Y : CStruct.{v, u} S)

/-- The empty sequence of objects. -/
def A₀ : Fin 0 → Y.carrier := Fin.elim0

/-- The empty morphism variable assignment. -/
def ω₀ : MorAssignment Y.ξ (Ctx.empty S 0) (A₀ Y) := fun f => f.elim

/-- The functor `T(K) = ζK`, `T(⟨e⟩) = ζe` (proof of Hagino, Thm 2.6.9). -/
noncomputable def liftFunctor (hY : Y.Models Θ) : FreeCat Θ ⥤ Y.carrier where
  obj K := K.expr.obj Y.ξ.fn (A₀ Y)
  map {K L} f := Quotient.lift (s := homSetoid Θ K L)
    (fun e => den Y.ξ (A₀ Y) (ω₀ Y) e.1 K.expr L.expr e.2)
    (fun a b r => Rel.sound hY (A₀ Y) (ω₀ Y) r a.2 b.2) f
  map_id _ := rfl
  map_comp {K M L} f g := Quotient.inductionOn₂ (s₁ := homSetoid Θ K M) (s₂ := homSetoid Θ M L)
    f g fun a b => den_comp Y.ξ (A₀ Y) (ω₀ Y) b.2 a.2

theorem liftFunctor_obj (hY : Y.Models Θ) (K : FreeCat Θ) :
    (liftFunctor Y hY).obj K = K.expr.obj Y.ξ.fn (A₀ Y) := rfl

theorem liftFunctor_map_mk (hY : Y.Models Θ) {K L : FreeCat Θ} (e : GExp S)
    (h : HasType (Ctx.empty S 0) e K.expr L.expr) :
    (liftFunctor Y hY).map (mk (Θ := Θ) e h) = den Y.ξ (A₀ Y) (ω₀ Y) e K.expr L.expr h := rfl

theorem den_heq {D : Type u₁} [Category.{v₁} D] (ζ : S.Assignment D) (A : Fin 0 → D)
    (ω : MorAssignment ζ (Ctx.empty S 0) A) {e : GExp S} {K L K' L' : GFExp S} (hK : K = K')
    (hL : L = L') (h : HasType (Ctx.empty S 0) e K L) (h' : HasType (Ctx.empty S 0) e K' L') :
    den ζ A ω e K L h ≍ den ζ A ω e K' L' h' := by
  subst hK hL; rfl

/-- `T` commutes with the functors `ξF` and `ζF` (Hagino, Def 2.3.3 (1)). -/
theorem liftFunctor_map_fn (hY : Y.Models Θ) {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) :
    (assignment (Θ := Θ) hS).fn F ⋙ liftFunctor Y hY =
      Functor.pi (fun j => VarCat.map (liftFunctor Y hY) (v j)) ⋙ Y.ξ.fn F := by
  refine Functor.hext (fun X => ?_) (fun X X' g => ?_)
  · change (FExp.app F _).obj Y.ξ.fn (A₀ Y) = _
    rw [FExp.obj_app]
    exact congrArg (Y.ξ.fn F).obj
      (funext fun j => (mapObj_eq (liftFunctor Y hY) (v j) (hS F j) (X j)).symm)
  · change (liftFunctor Y hY).map (mk _ (fnMap_ty hS F g)) ≍ _
    rw [liftFunctor_map_mk, den_fn Y.ξ (A₀ Y) (ω₀ Y) F _ _ _
      (fun j => (repV (v j) (hS F j) (g j)).2) (fun j hv => repV_fixed (v j) (hS F j) _ hv)]
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    refine Functor.map_heq_of_heq _
      (funext fun j => (mapObj_eq (liftFunctor Y hY) (v j) (hS F j) (X j)).symm)
      (funext fun j => (mapObj_eq (liftFunctor Y hY) (v j) (hS F j) (X' j)).symm)
      (pi_hom_heq (fun j => (mapObj_eq (liftFunctor Y hY) (v j) (hS F j) (X j)).symm)
        (fun j => (mapObj_eq (liftFunctor Y hY) (v j) (hS F j) (X' j)).symm) fun j => ?_)
    exact HEq.symm (map_repV (liftFunctor Y hY) (v j) (hS F j) (g j))

/-- The structure morphism `T : ⟨C, ξ⟩ → ⟨D, ζ⟩` (proof of Hagino, Thm 2.6.9). -/
noncomputable def lift (hY : Y.Models Θ) : CStruct.Hom (struct Θ hS) Y where
  functor := liftFunctor Y hY
  map_fn _ _ F := liftFunctor_map_fn hS Y hY F
  map_nt α A := by
    apply eq_of_heq
    refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
    change den Y.ξ (A₀ Y) (ω₀ Y) _ _ _ _ ≍ _
    refine (den_heq Y.ξ _ _ (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) _ (.nt α _)).trans ?_
    rw [den_nt]
    exact (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 HEq.rfl)
  map_fac ψ A f := by
    apply eq_of_heq
    refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
    change den Y.ξ (A₀ Y) (ω₀ Y) _ _ _ _ ≍ _
    refine (den_heq Y.ξ _ _ (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) _ (.fac ψ _ _ fun i =>
      hasType_cast (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) (rep (f i)).2)).trans ?_
    rw [den_fac Y.ξ (A₀ Y) (ω₀ Y) ψ _ _ fun i =>
      hasType_cast (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) (rep (f i)).2]
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    refine Y.ξ.fac_heq ψ rfl fun i => ?_
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
    refine HEq.trans ?_ (heq_of_eq (congrArg (liftFunctor Y hY).map (mk_rep (f i))))
    exact (den_heq Y.ξ _ _ (obj_fnAssign hS _ _).symm (obj_fnAssign hS _ _).symm _ _).trans
      (heq_of_eq (liftFunctor_map_mk Y hY _ _).symm)

/-- Every structure morphism `⟨C, ξ⟩ → ⟨D, ζ⟩` is `T` (Hagino, Thm 2.6.9, uniqueness). -/
theorem lift_unique (hY : Y.Models Θ) (T : CStruct.Hom (struct Θ hS) Y) : T = lift hS Y hY := by
  have hobj : ∀ K : FreeCat Θ, T.functor.obj K = (liftFunctor Y hY).obj K := fun K => by
    have h := FExp.obj_map T.functor (assignment hS).fn Y.ξ.fn T.map_fn K.expr Fin.elim0
    rw [show K.expr.obj (assignment hS).fn Fin.elim0 = K from
      (obj_fnAssign hS _ _).trans (by
        rw [show (fun j : Fin 0 => (Fin.elim0 j : FreeCat Θ).expr) = FExp.var from
          funext fun j => j.elim0]
        exact FExp.subst_var _)] at h
    exact h.trans (congrArg _ (Subsingleton.elim _ _))
  have hmap : ∀ {K L : GFExp S} {e : GExp S} (h : HasType (Ctx.empty S 0) e K L),
      T.functor.map (mk (Θ := Θ) (K := of Θ K) (L := of Θ L) e h) ≍
        den Y.ξ (A₀ Y) (ω₀ Y) e K L h := by
    intro K L e h
    induction h with
    | id K =>
      rw [← id_def, T.functor.map_id]
      exact congr_arg_heq (fun X => 𝟙 X) (hobj K)
    | @comp e₁ e₂ K₁ K' L₁ h₁ h₂ ih₁ ih₂ =>
      rw [den_comp Y.ξ (A₀ Y) (ω₀ Y) h₁ h₂]
      refine HEq.trans (heq_of_eq ?_) (heq_comp (hobj _) (hobj _) (hobj _) ih₂ ih₁)
      exact (congrArg T.functor.map (mk_comp (Θ := Θ) (K := of Θ K₁) (M := of Θ K')
        (L := of Θ L₁) h₁ h₂).symm).trans (T.functor.map_comp _ _)
    | nt α Ks =>
      have hnt : HasType (Ctx.empty S 0) (.nt α fun j => (of Θ (Ks j)).expr)
          ((S.ntDom α).obj (fnAssign hS) fun j => of Θ (Ks j)).expr
          ((S.ntCod α).obj (fnAssign hS) fun j => of Θ (Ks j)).expr :=
        hasType_cast (obj_fnAssign hS _ _).symm (obj_fnAssign hS _ _).symm (.nt α _)
      refine (Functor.map_heq_of_heq T.functor (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm
        (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm (mk_heq rfl
          (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm
          (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm _ hnt)).trans ?_
      change T.functor.map ((assignment hS).nt α fun j => of Θ (Ks j)) ≍ _
      rw [T.map_nt, den_nt]
      refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
      refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
      exact Y.ξ.nt_heq α (funext fun j => hobj _)
    | fac ψ Ks es hs ih =>
      have hs' : ∀ i, HasType (Ctx.empty S 0) (es i)
          ((S.facPremDom ψ i).obj (fnAssign hS) (fun j => of Θ (Ks j))).expr
          ((S.facPremCod ψ i).obj (fnAssign hS) (fun j => of Θ (Ks j))).expr := fun i =>
        hasType_cast (obj_fnAssign hS _ _).symm (obj_fnAssign hS _ _).symm (hs i)
      have := fac_mk hS ψ (fun j => of Θ (Ks j)) (fun i => mk (Θ := Θ) (es i) (hs' i)) es hs'
        fun _ => rfl
      refine (Functor.map_heq_of_heq T.functor (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm
        (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm ((mk_heq rfl
          (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm
          (obj_fnAssign hS _ (fun j => of Θ (Ks j))).symm _ _).trans
            (heq_of_eq this.symm))).trans ?_
      refine (heq_of_eq (T.map_fac ψ _ _)).trans ?_
      rw [den_fac Y.ξ (A₀ Y) (ω₀ Y) ψ Ks es hs]
      refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
      refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
      refine Y.ξ.fac_heq ψ (funext fun j => hobj _) fun i => ?_
      refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
      refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
      exact (Functor.map_heq_of_heq T.functor (obj_fnAssign hS _ (fun j => of Θ (Ks j)))
        (obj_fnAssign hS _ (fun j => of Θ (Ks j))) (mk_heq rfl
          (obj_fnAssign hS _ (fun j => of Θ (Ks j)))
          (obj_fnAssign hS _ (fun j => of Θ (Ks j))) _ (hs i))).trans (ih i)
    | @fn k v F es Ks Ls hs hfix ih =>
      have hXY : ∀ i, v i = .fixed → of Θ (Ks i) = of Θ (Ls i) := fun i hv => by
        have := (hs i).eq_type
        rw [hfix i hv, hv] at this
        exact (congrArg Prod.fst this).trans (congrArg Prod.snd this).symm
      have hm := fnMap_ofHom hS F es (fun i => of Θ (Ks i)) (fun i => of Θ (Ls i)) hs hfix hXY
      refine (Functor.map_heq_of_heq T.functor
        (congrArg (FExp.app F) (funext fun i => (toObj_ofC _ _ _).symm))
        (congrArg (FExp.app F) (funext fun i => (toObj_ofC _ _ _).symm)) hm.symm).trans ?_
      refine (heq_of_eq (Functor.congr_hom (T.map_fn F) _)).trans ?_
      rw [den_fn Y.ξ (A₀ Y) (ω₀ Y) F es Ks Ls hs hfix]
      refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
      refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
      refine HEq.trans (heq_of_eq (Functor.comp_map _ _ _)) ?_
      refine Functor.map_heq_of_heq _ (funext fun i => ?_) (funext fun i => ?_)
        (pi_hom_heq (fun i => ?_) (fun i => ?_) fun i => ?_)
      · exact (VarCat.map_obj_ofC _ _ _).trans (congrArg _ (hobj _))
      · exact (VarCat.map_obj_ofC _ _ _).trans (congrArg _ (hobj _))
      · exact (VarCat.map_obj_ofC _ _ _).trans (congrArg _ (hobj _))
      · exact (VarCat.map_obj_ofC _ _ _).trans (congrArg _ (hobj _))
      refine (VarCat.map_ofHom T.functor (v i) _ _).trans ?_
      refine VarCat.ofHom_heq _ (hobj _) (hobj _) ?_ _ _
      refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
      refine (heq_eqToHom_comp_iff _ _ _).2 ((heq_comp_eqToHom_iff _ _ _).2 ?_)
      exact ih i
    | var f => exact f.elim
  refine CStruct.Hom.ext (Functor.hext hobj fun K L f => ?_)
  rw [← mk_rep f]
  exact hmap (rep f).2

/-- Hagino, Thm 2.6.9: the free structure `⟨C, ξ⟩` is initial among the CSL structures
satisfying `Θ`: from it there is exactly one structure morphism to each of them. -/
noncomputable abbrev initial (hY : Y.Models Θ) : Unique (CStruct.Hom (struct Θ hS) Y) where
  default := lift hS Y hY
  uniq := lift_unique hS Y hY

end FreeCat

end CPL
