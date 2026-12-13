module

public import CPL.CSL.FreeStruct

/-!
# The free structure is a model of its theory (Hagino, Prop 2.6.8)

In the free structure `⟨C, ξ⟩`, the denotation of an annotated expression `e` at objects
`K₁, …, Kₗ` under `ω` is the class `⟨(e[K₁, …, Kₗ])[σ/f]⟩` of an instance of `e`, where `σ(f)` is
a representative of `ω(f)` (`FreeCat.den_free`). An equation therefore holds in `⟨C, ξ⟩` exactly
when its instance is in `≡`, and rule (6) of Def 2.6.5 makes `⟨C, ξ⟩` satisfy `Θ`.

Main results:

* `FreeCat.den_free`: the denotation in the free structure.
* `FreeCat.models`: Hagino, Prop 2.6.8.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp

namespace FreeCat

variable {S : CSig} {Θ : CTheory S}

theorem Rel.cast {K L K' L' : GFExp S} {e e' : GExp S} (hK : K = K') (hL : L = L')
    (h : Rel Θ K L e e') : Rel Θ K' L' e e' :=
  hK ▸ hL ▸ h

variable (hS : S.Γ.NoFree)

/-- `ξF(ofHom ⟨e₁⟩, …, ofHom ⟨eₖ⟩) = ⟨F(e₁, …, eₖ)⟩`. -/
theorem fnMap_ofHom {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) (es : Fin k → GExp S)
    (X Y : Fin k → FreeCat Θ)
    (hs : ∀ i, HasType (Ctx.empty S 0) (es i) ((v i).src (X i) (Y i)).expr
      ((v i).tgt (X i) (Y i)).expr)
    (hfix : ∀ i, v i = .fixed → es i = .id (X i).expr) (hXY : ∀ i, v i = .fixed → X i = Y i) :
    (fnFunctor hS F).map (X := fun i => VarCat.ofC (v i) (X i))
        (Y := fun i => VarCat.ofC (v i) (Y i))
        (fun i => VarCat.ofHom (v i) (mk (Θ := Θ) (es i) (hs i)) (hXY i)) ≍
      mk (Θ := Θ) (K := of Θ (FExp.app F fun i => (X i).expr))
        (L := of Θ (FExp.app F fun i => (Y i).expr))
        (.fn F es) (.fn F es _ _ hs hfix) := by
  have hX : fnObj hS F (fun i => VarCat.ofC (v i) (X i)) = FExp.app F fun i => (X i).expr :=
    congrArg (FExp.app F) (funext fun i => toObj_ofC _ _ _)
  have hY : fnObj hS F (fun i => VarCat.ofC (v i) (Y i)) = FExp.app F fun i => (Y i).expr :=
    congrArg (FExp.app F) (funext fun i => toObj_ofC _ _ _)
  have r : Rel Θ (fnObj hS F fun i => VarCat.ofC (v i) (X i)).expr
      (fnObj hS F fun i => VarCat.ofC (v i) (Y i)).expr
      (.fn F fun j => (repV (v j) (hS F j) (VarCat.ofHom (v j) (mk (Θ := Θ) (es j) (hs j))
        (hXY j))).1) (.fn F es) :=
    Rel.fn F (fun i => repV_ofHom (v i) (hS F i) (es i) (hs i) (hfix i) (hXY i))
      (fun i hv => repV_fixed (v i) (hS F i) _ hv)
      (fun i hv => (hfix i hv).trans (by rw [toObj_ofC]))
  exact (heq_of_eq (mk_sound r _ (r.typed.2))).trans (mk_heq rfl hX hY _ _)

/-- `ξψ_B(⟨e₁⟩, …, ⟨eₘ⟩) = ⟨ψ[B](e₁, …, eₘ)⟩`. -/
theorem fac_mk {n m : ℕ} (ψ : S.Fac n m) (B : Fin n → FreeCat Θ)
    (g : ∀ i, (S.facPremDom ψ i).obj (fnAssign hS) B ⟶ (S.facPremCod ψ i).obj (fnAssign hS) B)
    (es : Fin m → GExp S)
    (hs : ∀ i, HasType (Ctx.empty S 0) (es i) ((S.facPremDom ψ i).obj (fnAssign hS) B).expr
      ((S.facPremCod ψ i).obj (fnAssign hS) B).expr)
    (hg : ∀ i, g i = mk (Θ := Θ) (es i) (hs i)) :
    (assignment hS).fac ψ B g =
      mk (Θ := Θ) (.fac ψ (fun j => (B j).expr) es)
        (hasType_cast (obj_fnAssign hS _ _).symm (obj_fnAssign hS _ _).symm
          (.fac ψ _ _ fun i =>
            hasType_cast (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) (hs i))) :=
  mk_sound (Rel.cast (obj_fnAssign hS _ _).symm (obj_fnAssign hS _ _).symm
    (Rel.fac ψ _ fun i => Rel.cast (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) (by
      rw [hg i]; exact rep_mk _ _))) _ _

/-- A representative `σ(f)` of `ω(f)`, for each morphism variable `f`. -/
noncomputable def σOf {V : Type} {l : ℕ} {ρ : Ctx S V l} {A : Fin l → FreeCat Θ}
    (ω : MorAssignment (assignment hS) ρ A) : V → GExp S :=
  fun f => (rep (ω f)).1

theorem σOf_ty {V : Type} {l : ℕ} {ρ : Ctx S V l} {A : Fin l → FreeCat Θ}
    (ω : MorAssignment (assignment hS) ρ A) (f : V) :
    HasType (Ctx.empty S 0) (σOf hS ω f) ((ρ.subst fun j => (A j).expr) f).1
      ((ρ.subst fun j => (A j).expr) f).2 :=
  hasType_cast (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) (rep (ω f)).2

theorem obj_subst_free {n l : ℕ} (K : FExp S.Γ n) (Ks : Fin n → FExp S.Γ l)
    (A : Fin l → FreeCat Θ) :
    K.obj (fnAssign hS) (fun j => (Ks j).obj (fnAssign hS) A) =
      (K.subst Ks).subst fun j => (A j).expr := by
  rw [obj_fnAssign, FExp.subst_subst]
  exact congrArg K.subst (funext fun j => obj_fnAssign hS _ _)

/-- In the free structure, the denotation of `e` at `K₁, …, Kₗ` under `ω` is
`⟨(e[K₁, …, Kₗ])[σ/f]⟩`, where `σ(f)` represents `ω(f)`. -/
theorem den_free {V : Type} {l : ℕ} {ρ : Ctx S V l} (A : Fin l → FreeCat Θ)
    (ω : MorAssignment (assignment hS) ρ A) {e : AExp S V l} {K L : FExp S.Γ l}
    (h : HasType ρ e K L) :
    den (assignment hS) A ω e K L h ≍
      mk (Θ := Θ) (K := of Θ (K.subst fun j => (A j).expr))
        (L := of Θ (L.subst fun j => (A j).expr))
        ((e.subst fun j => (A j).expr).bind (σOf hS ω))
        ((h.subst _).bind (σOf_ty hS ω)) := by
  induction h with
  | id K =>
    rw [den_id]
    exact (congr_arg_heq (fun X => 𝟙 X) (obj_fnAssign hS K A)).trans (heq_of_eq (id_def _))
  | comp h₁ h₂ ih₁ ih₂ =>
    rw [den_comp _ A ω h₁ h₂]
    exact (heq_comp (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) ih₂ ih₁).trans
      (heq_of_eq (mk_comp _ _))
  | nt α Ks =>
    rw [den_nt]
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    exact mk_heq (congrArg (AExp.nt α) (funext fun j => obj_fnAssign hS _ _))
      (obj_subst_free hS _ _ _) (obj_subst_free hS _ _ _) _ _
  | fac ψ Ks es hs ih =>
    rw [den_fac]
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    have hs' : ∀ i, HasType (Ctx.empty S 0) (((es i).subst fun j => (A j).expr).bind (σOf hS ω))
        ((S.facPremDom ψ i).obj (fnAssign hS) fun j => (Ks j).obj (fnAssign hS) A).expr
        ((S.facPremCod ψ i).obj (fnAssign hS) fun j => (Ks j).obj (fnAssign hS) A).expr :=
      fun i => hasType_cast (obj_subst_free hS _ _ _).symm (obj_subst_free hS _ _ _).symm
        (((hs i).subst _).bind (σOf_ty hS ω))
    refine (heq_of_eq (fac_mk hS ψ _ _ _ hs' fun i => ?_)).trans
      (mk_heq (congrArg (fun Bs => AExp.fac ψ Bs _) (funext fun j => obj_fnAssign hS _ _))
        (obj_subst_free hS _ _ _) (obj_subst_free hS _ _ _) _ _)
    apply eq_of_heq
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    exact (ih i).trans (mk_heq rfl (obj_subst_free hS _ _ _).symm
      (obj_subst_free hS _ _ _).symm _ _)
  | @fn k v F es Ks Ls hs hfix ih =>
    rw [den_fn _ A ω F es Ks Ls hs hfix]
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    set A' : Fin l → GFExp S := fun j => (A j).expr
    have hs'' : ∀ i, HasType (Ctx.empty S 0) (((es i).subst A').bind (σOf hS ω))
        ((v i).src ((Ks i).subst A') ((Ls i).subst A'))
        ((v i).tgt ((Ks i).subst A') ((Ls i).subst A')) := fun i =>
      hasType_cast (Var.src_map (FExp.subst · A') _ _ _) (Var.tgt_map (FExp.subst · A') _ _ _)
        (((hs i).subst A').bind (σOf_ty hS ω))
    have hfix'' : ∀ i, v i = .fixed → ((es i).subst A').bind (σOf hS ω) =
        .id ((Ks i).subst A') := fun i hv => by
      rw [hfix i hv]; rfl
    have hXY : ∀ i, v i = .fixed → (Ks i).subst A' = (Ls i).subst A' := fun i hv => by
      have := (hs i).eq_type
      rw [hfix i hv, hv] at this
      exact congrArg (FExp.subst · A')
        ((congrArg Prod.fst this).trans (congrArg Prod.snd this).symm)
    refine HEq.trans ?_ (fnMap_ofHom hS F _ (fun i => of Θ ((Ks i).subst A'))
      (fun i => of Θ ((Ls i).subst A')) hs'' hfix'' hXY)
    refine Functor.map_heq_of_heq _ (funext fun i => ?_) (funext fun i => ?_)
      (pi_hom_heq (fun i => ?_) (fun i => ?_) fun i => ?_)
    · exact congrArg (VarCat.ofC _) (obj_fnAssign hS _ _)
    · exact congrArg (VarCat.ofC _) (obj_fnAssign hS _ _)
    · exact congrArg (VarCat.ofC _) (obj_fnAssign hS _ _)
    · exact congrArg (VarCat.ofC _) (obj_fnAssign hS _ _)
    refine VarCat.ofHom_heq _ (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) ?_ _ _
    refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)
    exact (ih i).trans (mk_heq rfl (Var.src_map (FExp.subst · A') _ _ _)
      (Var.tgt_map (FExp.subst · A') _ _ _) _ _)
  | var f =>
    rw [den_var]
    exact (heq_of_eq (mk_rep (ω f))).symm.trans
      (mk_heq rfl (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) _ _)

/-- An equation holds in the free structure at `K₁, …, Kₗ` under `ω` iff its instance
`(e[K₁, …, Kₗ])[σ/f] ≡ (e'[K₁, …, Kₗ])[σ/f]`. -/
theorem holds_iff {V : Type} {l : ℕ} {ρ : Ctx S V l} (E : TEq ρ) (A : Fin l → FreeCat Θ)
    (ω : MorAssignment (assignment hS) ρ A) :
    E.Holds (assignment hS) A ω ↔
      Rel Θ (E.inst (fun j => (A j).expr) (σOf hS ω) (σOf_ty hS ω)).dom
        (E.inst (fun j => (A j).expr) (σOf hS ω) (σOf_ty hS ω)).cod
        (E.inst (fun j => (A j).expr) (σOf hS ω) (σOf_ty hS ω)).lhs
        (E.inst (fun j => (A j).expr) (σOf hS ω) (σOf_ty hS ω)).rhs := by
  have hl := den_free hS A ω E.lhs_ty
  have hr := den_free hS A ω E.rhs_ty
  constructor
  · intro h
    exact (mk_eq_mk _ _).1 (eq_of_heq (hl.symm.trans ((heq_of_eq h).trans hr)))
  · intro r
    exact eq_of_heq (hl.trans ((heq_of_eq ((mk_eq_mk _ _).2 r)).trans hr.symm))

/-- Hagino, Prop 2.6.8: the free structure `⟨C, ξ⟩` is a model of `Θ`. -/
theorem models (Θ : CTheory S) (hS : S.Γ.NoFree) : (assignment (Θ := Θ) hS).Models Θ :=
  fun _ hφ A ω hprem =>
    (holds_iff hS _ A ω).2 (Rel.inst hφ _ _ _ fun i => (holds_iff hS _ A ω).1 (hprem i))

/-- Hagino, Prop 2.6.8: the free structure `⟨C, ξ⟩` is a model of `Θ`. -/
theorem struct_models (Θ : CTheory S) (hS : S.Γ.NoFree) : (struct Θ hS).Models Θ :=
  models Θ hS

end FreeCat

end CPL
