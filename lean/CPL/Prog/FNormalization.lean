module

public import CPL.Prog.FNormProd
public import CPL.Prog.Normalization

/-!
# The normalization theorem for FULL (Hagino, Thm 4.5.4)

For a computable sequence of declarations starting from the empty signature, whose `T` is a
terminal object, as for LAZY (CPL/Prog/Normalization.lean):

* every declared functor has the properties of `F̃` (`DeclSeq.fgoodAt`), by
  `DeclSeq.RedSys.goodAt_of` with the FULL-specific parts `DeclSeq.ffunctAt_right` and
  `DeclSeq.fdestAt`;
* Lemma 4.3.15 for FULL (`DeclSeq.fcalc_fac_right`); the new case is an unconditioned right object
  (FULL-C-FACT, `DeclSeq.fcalc_fac_right_u`);
* Thm 4.3.16 for FULL: every expression `e : A → B` is calculable with respect to `Ω_A → Ω_B`, the
  computable unconditioned canonical elements (`DeclSeq.fcalc_of_hasType`);
* every unconditioned canonical element is computable (`DeclSeq.ucan_mem_fomega`);
* Hagino, Thm 4.5.4 (`DeclSeq.full_normalization`): for an unconditioned canonical element `p`
  and an expression `e` with `e ∘ p` an element of `K`, `⟨e, p⟩ ⇒⇒ p'` for an unconditioned
  canonical element `p'` of `K`;
* every element equals an unconditioned canonical element in the theory of the sequence
  (`DeclSeq.exists_ucan`).

The paper justifies Thm 4.5.4 by "a FULL reduction is nothing but the repeated application of
LAZY reductions". The proof here is Tait's method again (`docs/deviations.md` D19).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

open RedSys

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-- Every declared functor has the properties of `F̃` used in the normalization proof, for FULL. -/
theorem fgoodAt (hC : ds.Computable) (hT : ds.IsTerminal T) (i : Fin ds.length) :
    ds.full.GoodAt T i :=
  goodAt_of hC (fun _ hprev hr => ffunctAt_right hprev hC hr) (fun _ hprev => fdestAt hprev hC hT) i

/-- Every functorial expression of the final signature is built from symbols satisfying
`GoodAt`, for FULL. -/
theorem fallGood (hC : ds.Computable) (hT : ds.IsTerminal T) {n : ℕ} (E : FExp S'.Γ n) :
    ds.full.AllGood T E :=
  allGood_of (fgoodAt hC hT) E

section

variable (hC : ds.Computable) (hT : ds.IsTerminal T)
include hC hT

private theorem fhprev (i : Fin ds.length) (j : Fin (ds.entry i).D.m) :
    ds.full.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
      ds.full.AllGood T (S'.facPremCod (ds.entry i).fac j) :=
  ⟨fallGood hC hT _, fallGood hC hT _⟩

/-! ### Lemma 4.3.15 -/

/-- Hagino, Lemma 4.3.15 for a right object that is not unconditioned: as for LAZY. -/
theorem fcalc_fac_right_nu {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (hnu : ¬ ds.IsUncond i)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.full.Calc T (es j) (ds.full.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.full.Omega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.full.Calc T (.fac (ds.entry i).fac Ks es) (ds.full.Omega T (Ks 0))
      (ds.full.Omega T (.app (ds.entry i).sym fun p => Ks p.succ)) := by
  have fhprev := fhprev hC hT i
  set Ψ := AExp.fac (ds.entry i).fac Ks es with hΨdef
  have hΨ : HasType (Ctx.empty S' 0) Ψ (Ks 0) (.app (ds.entry i).sym fun p => Ks p.succ) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ Ks es hes
    rwa [facDom_entry hr, facCod_entry ds hr] at this
  have hKs : (Fin.cons (Ks 0) fun p => Ks p.succ) = Ks := Fin.cons_self_tail Ks
  have hRC : ∀ j, (S'.facPremDom (ds.entry i).fac j).Productive ds.productive 0 := fun j => by
    have h := computable_entry ds _ hC i
    unfold Decl.Computable at h
    rw [hr] at h
    exact (productive_facPremDom i j 0).2 (h j)
  set ΩK : Fin (ds.entry i).D.n → Set (GExp S') := fun p => ds.full.Omega T (Ks p.succ)
  let X : Set (GExp S') := {d | ∃ c ∈ ds.full.Omega T (Ks 0), d = .comp Ψ c}
  have hX : X ⊆ ds.full.rightStep T i (fun p => Ks p.succ) ΩK X := by
    rintro d ⟨c, hc, rfl⟩
    have hcCE := omega_sub_CE _ hc
    refine ⟨⟨.rfac hr hnu _ _ hcCE.1, .comp hΨ hcCE.2⟩, fun j c₀ hc₀ => ?_⟩
    obtain ⟨c₁, hD, hc₁⟩ := destGood _ (fhprev j).1 (hRC j) i hr Ks es c
      (Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ) (Fin.cons ∅ ΩK)
      rfl c₀ (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    have hc₁' : c₁ ∈ ds.full.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks) := by
      rw [← hKs, omega_cons]
      exact sem_cons_mono _ (fhprev j).1 (varity_facPremDom_zero i j) _ _
        (Set.singleton_subset_iff.2 hc) hc₁
    obtain ⟨c₂, r₂, hc₂⟩ := hcalc j c₁ hc₁'
    rw [← hKs, omega_cons] at hc₂
    obtain ⟨c₃, r₃, hc₃⟩ := mapE_calc (S'.facPremCod (ds.entry i).fac j) (fhprev j).2
      (K := Fin.cons (Ks 0) fun p => Ks p.succ)
      (L := Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ)
      (Cs := Fin.cons (ds.full.Omega T (Ks 0)) ΩK) (Cs' := Fin.cons X ΩK)
      (es := Fin.cons Ψ fun p => .id (Ks p.succ)) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
        rcases varity_facPremCod_zero i j with hv | hv
        · exact .inr (.inr ⟨.inl hv, by rw [hv]; exact hΨ⟩)
        · exact .inl hv)
      (fun x => by
        refine Fin.cases ?_ (fun p => ArgCalc.id_self _ _ _) x
        rcases varity_facPremCod_zero i j with hv | hv <;>
          simp only [Fin.cons_zero, hv, Var.pos_mul]
        · exact fun c' hc' => ⟨_, .rfact hr hnu _ _ c', c', hc', rfl⟩
        · trivial) c₂ hc₂
    exact ⟨c₃, .rnat hr hD (.comp r₂ r₃), hc₃⟩
  intro c hc
  refine ⟨_, .rfact hr hnu _ _ c, ?_⟩
  rw [omega_app, symI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, rfl⟩

/-- Hagino, Lemma 4.3.15 for an unconditioned right object: FULL-C-FACT. -/
theorem fcalc_fac_right_u {i : Fin ds.length} (hu : ds.IsUncond i)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.full.Calc T (es j) (ds.full.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.full.Omega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.full.Calc T (.fac (ds.entry i).fac Ks es) (ds.full.Omega T (Ks 0))
      (ds.full.Omega T (.app (ds.entry i).sym fun p => Ks p.succ)) := by
  have hr := hu.1
  have hprev := fhprev hC hT i
  set Ψ := AExp.fac (ds.entry i).fac Ks es with hΨdef
  have hΨ : HasType (Ctx.empty S' 0) Ψ (Ks 0) (.app (ds.entry i).sym fun p => Ks p.succ) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ Ks es hes
    rwa [facDom_entry hr, facCod_entry ds hr] at this
  have hKs : (Fin.cons (Ks 0) fun p => Ks p.succ) = Ks := Fin.cons_self_tail Ks
  have hRC : ∀ j, (S'.facPremDom (ds.entry i).fac j).Productive ds.productive 0 := fun j => by
    have h := computable_entry ds _ hC i
    unfold Decl.Computable at h
    rw [hr] at h
    exact (productive_facPremDom i j 0).2 (h j)
  have hU := hu.facPremCod
  set ΩK : Fin (ds.entry i).D.n → Set (GExp S') := fun p => ds.full.Omega T (Ks p.succ)
  set Ω₀ := ds.full.Omega T (Ks 0) with hΩ₀
  -- `⟨eⱼ, c₂⟩` for `c₂` built around `c ∈ Ω_{K₀}`
  have hesCalc : ∀ c ∈ Ω₀, ∀ k, ∀ c₂ ∈ ds.full.sem T (S'.facPremDom (ds.entry i).fac k)
      (Fin.cons (Ks 0) fun p => Ks p.succ) (Fin.cons {c} ΩK),
      ∃ c₄, ds.FRed T (es k) c₂ c₄ ∧ c₄ ∈ ds.full.sem T (S'.facPremCod (ds.entry i).fac k)
        (Fin.cons (Ks 0) fun p => Ks p.succ) (Fin.cons Ω₀ ΩK) := by
    intro c hc k c₂ hc₂
    have hc₂' : c₂ ∈ ds.full.Omega T ((S'.facPremDom (ds.entry i).fac k).subst Ks) := by
      rw [← hKs, omega_cons]
      exact sem_cons_mono _ (hprev k).1 (varity_facPremDom_zero i k) _ _
        (Set.singleton_subset_iff.2 hc) hc₂
    obtain ⟨c₄, r₄, hc₄⟩ := hcalc k c₂ hc₂'
    rw [← hKs, omega_cons] at hc₄
    exact ⟨c₄, r₄, hc₄⟩
  -- `⟨Ψ, c⟩ ⇒⇒ ψR(e⃗') ∘ I`
  have hres : ∀ c ∈ Ω₀, ∃ d, ds.FRed T Ψ c d := by
    intro c hc
    have hex : ∀ k, (S'.facPremDom (ds.entry i).fac k).IsVar 0 →
        ∃ c₄, ds.FRed T (es k) c c₄ := fun k hk => by
      obtain ⟨c₄, r, -⟩ := hesCalc c hc k c (by rw [FExp.isVar_iff.1 hk]; rfl)
      exact ⟨c₄, r⟩
    classical
    refine ⟨_, FRed.cfact hu (es' := fun k => if hk : (S'.facPremDom (ds.entry i).fac k).IsVar 0
      then (hex k hk).choose else (ds.entry i).cfactArg T Ks es c k)
      (fun k hk => ?_) (fun k hk => ?_)⟩
    · simp only [hk, ↓reduceDIte]
      exact (hex k hk).choose_spec
    · simp only [hk, ↓reduceDIte]
  let X : Set (GExp S') := {d | ∃ c ∈ Ω₀, ds.FRed T Ψ c d}
  have hX : X ⊆ ds.full.rightStep T i (fun p => Ks p.succ) ΩK X := by
    rintro d ⟨c, hc, hred⟩
    have hcCE := omega_sub_CE _ hc
    obtain ⟨hdU, hdT, -⟩ := FRed.sound hC hred hcCE.1 (.comp hΨ hcCE.2)
    refine ⟨⟨hdU, hdT⟩, fun j c₀ hc₀ => ?_⟩
    rcases FRed.fac_inv hred with ⟨-, hnu, -⟩ | ⟨-, es', hs, hs', rfl⟩ | ⟨hl, -⟩
    · exact (hnu hu).elim
    swap
    · rw [hr] at hl; cases hl
    obtain ⟨c₁, hD, hc₁⟩ := destGood _ (hprev j).1 (hRC j) i hr
      (Fin.cons T fun q => Ks q.succ) es' (.id T)
      (Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ) (Fin.cons ∅ ΩK)
      rfl c₀ (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero, Fin.cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    have hj : ∃ c₄, ds.FRed T (es' j) c₁ c₄ ∧ c₄ ∈ ds.full.sem T (S'.facPremCod (ds.entry i).fac j)
        (Fin.cons (Ks 0) fun p => Ks p.succ) (Fin.cons Ω₀ ΩK) := by
      by_cases hk : (S'.facPremDom (ds.entry i).fac j).IsVar 0
      · have hj0 := FExp.isVar_iff.1 hk
        rw [hj0] at hc₁
        obtain rfl : c₁ = .id T := hc₁
        obtain ⟨c₄, r, hc₄⟩ := hesCalc c hc j c (by rw [hj0]; rfl)
        have he := FRed.det (hs j hk) r
        have hty := hdT.comp_inv.1.fac_inv' j
        rw [hj0] at hty
        refine ⟨es' j, ucan_fred_id (hdU.cfac_arg hu hk) hty, ?_⟩
        rw [he]; exact hc₄
      · rw [hs' j hk]
        have hcT := hcCE.2
        rcases (ds.entry i).cfactArg_cases T Ks es c j with ⟨K₀, rfl, he⟩ | he
        · rw [he]
          obtain ⟨hK, hT'⟩ := HasType.unique (.id K₀) hcT
          have e₁ : T = Ks 0 := hK.symm.trans hT'
          have hc₁' : c₁ ∈ ds.full.sem T (S'.facPremDom (ds.entry i).fac j)
              (Fin.cons (Ks 0) fun p => Ks p.succ) (Fin.cons {AExp.id K₀} ΩK) := by
            rw [hK, ← e₁]; exact hc₁
          exact hesCalc _ hc j c₁ hc₁'
        · rw [he]
          obtain ⟨c₂, r₂, hc₂⟩ := mapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
            (K := Fin.cons T fun p => Ks p.succ) (L := Fin.cons (Ks 0) fun p => Ks p.succ)
            (Cs := Fin.cons {(AExp.id T : GExp S')} ΩK) (Cs' := Fin.cons {c} ΩK)
            (es := Fin.cons c fun p => .id (Ks p.succ)) (u := .pos) (.inl rfl)
            (fun x => by
              refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
              rcases varity_facPremDom_zero i j with hv | hv
              · exact .inr (.inr ⟨.inl hv, by rw [hv]; exact hcT⟩)
              · exact .inl hv)
            (fun x => by
              refine Fin.cases ?_ (fun p => ArgCalc.id_self _ _ _) x
              rcases varity_facPremDom_zero i j with hv | hv <;>
                simp only [Fin.cons_zero, hv, Var.pos_mul]
              · rintro _ rfl
                exact ⟨c, ucan_fred_id hcCE.1 hcT, rfl⟩
              · trivial) c₁ hc₁
          obtain ⟨c₄, r₄, hc₄⟩ := hesCalc c hc j c₂ hc₂
          exact ⟨c₄, .comp r₂ r₄, hc₄⟩
    obtain ⟨c₄, r₄, hc₄⟩ := hj
    have hc₄' : c₄ ∈ ds.full.sem T (S'.facPremCod (ds.entry i).fac j)
        (Fin.cons T fun p => Ks p.succ) (Fin.cons Ω₀ ΩK) := by
      convert hc₄ using 1
      exact sem_congr _ fun y hy => by
        revert hy
        exact Fin.cases (fun h => (hU j h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
    obtain ⟨c₅, r₅, hc₅⟩ := mapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
      (K := Fin.cons T fun p => Ks p.succ) (L := Fin.cons T fun p => Ks p.succ)
      (Cs := Fin.cons Ω₀ ΩK) (Cs' := Fin.cons X ΩK)
      (es := Fin.cons (.fac (ds.entry i).fac (Fin.cons T fun p => Ks p.succ) es')
        fun p => .id (Ks p.succ))
      (u := .pos) (.inl rfl)
      (fun y => Fin.cases (.inl (FExp.varity_eq_free_of_not_occurs _ (hU j)))
        (fun p => FExp.ArgOK.id _ _ _) y)
      (fun y => by
        refine Fin.cases ?_ (fun p => ArgCalc.id_self _ _ _) y
        rw [FExp.varity_eq_free_of_not_occurs _ (hU j)]
        trivial) c₄ hc₄'
    refine ⟨c₅, .rnat hr hD (.comp r₄ r₅), ?_⟩
    convert hc₅ using 1
    exact sem_congr _ fun y hy => by
      revert hy
      exact Fin.cases (fun h => (hU j h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
  intro c hc
  obtain ⟨d, hred⟩ := hres c hc
  refine ⟨d, hred, ?_⟩
  rw [omega_app, symI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, hred⟩

/-- Hagino, Lemma 4.3.15, for FULL. -/
theorem fcalc_fac_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.full.Calc T (es j) (ds.full.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.full.Omega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.full.Calc T (.fac (ds.entry i).fac Ks es) (ds.full.Omega T (Ks 0))
      (ds.full.Omega T (.app (ds.entry i).sym fun p => Ks p.succ)) := by
  by_cases hu : ds.IsUncond i
  · exact fcalc_fac_right_u hC hT hu Ks es hes hcalc
  · exact fcalc_fac_right_nu hC hT hr hu Ks es hes hcalc

/-! ### Thm 4.3.16 -/

/-- Hagino, Thm 4.3.16, for FULL: every expression `e : A → B` is calculable with respect to
`Ω_A → Ω_B`. -/
theorem fcalc_of_hasType {e : GExp S'} {A B : GFExp S'} (h : HasType (Ctx.empty S' 0) e A B) :
    ds.full.Calc T e (ds.full.Omega T A) (ds.full.Omega T B) :=
  calc_of_hasType_of hC (fgoodAt hC hT) (fcalc_fac_right hC hT) h

/-! ### Thm 4.5.4 -/

/-- Every unconditioned canonical element is computable (Cor 4.3.17 for FULL). -/
theorem ucan_mem_fomega {p : GExp S'} {K : GFExp S'} (hp : ds.UCan p)
    (ht : p.IsElement T K) : p ∈ ds.full.Omega T K := by
  obtain ⟨p', r, hp'⟩ := fcalc_of_hasType hC hT ht _ (id_mem_omega hT)
  rwa [FRed.det r (ucan_fred_id hp ht)] at hp'

/-- Hagino, Thm 4.5.4 (normalization of FULL): for an unconditioned canonical element `p` and an
expression `e` such that `e ∘ p` is an element of `K`, there is an unconditioned canonical
element `p'` of `K` with `⟨e, p⟩ ⇒⇒ p'`. -/
theorem full_normalization {e p : GExp S'} {K : GFExp S'} (hp : ds.UCan p)
    (ht : (AExp.comp e p).IsElement T K) :
    ∃ p', ds.FRed T e p p' ∧ ds.UCan p' ∧ p'.IsElement T K := by
  obtain ⟨he, hpT⟩ := HasType.comp_inv ht
  obtain ⟨p', r, -⟩ := fcalc_of_hasType hC hT he p (ucan_mem_fomega hC hT hp hpT)
  obtain ⟨hp', ht', -⟩ := FRed.sound hC r hp ht
  exact ⟨p', r, hp', ht'⟩

/-- Every element `e` of `K` equals an unconditioned canonical element of `K` in the free
category of the theory of the sequence (Cor 4.3.3 for FULL). -/
theorem exists_ucan {e : GExp S'} {K : GFExp S'} (he : e.IsElement T K) :
    ∃ p, ds.UCan p ∧ p.IsElement T K ∧ Rel ds.theory T K e p := by
  have ht : (AExp.comp e (.id T)).IsElement T K := .comp he (.id T)
  obtain ⟨p, r, hp, hpT⟩ := full_normalization hC hT (.id T) ht
  refine ⟨p, hp, hpT, ?_⟩
  exact ((Eqv.comp_id he).symm.trans (FRed.sound hC r (.id T) ht).2.2.eqv).rel he

end

end DeclSeq

end CPL
