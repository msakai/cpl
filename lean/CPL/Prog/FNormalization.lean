module

public import CPL.Prog.FNormGood
public import CPL.Prog.Normalization

/-!
# The normalization theorem for FULL (Hagino, Thm 4.5.4)

For a computable sequence of declarations starting from the empty signature, whose `T` is a
terminal object, as for LAZY (CPL/Prog/Normalization.lean):

* Lemmas 4.3.10–4.3.15 and Thm 4.3.16 for FULL: every expression `e : A → B` is calculable with
  respect to `Ω_A → Ω_B`, the computable unconditioned canonical elements
  (`DeclSeq.fcalc_of_hasType`);
* every unconditioned canonical element is computable (`DeclSeq.ucan_mem_fomega`);
* Hagino, Thm 4.5.4 (`DeclSeq.full_normalization`): for an unconditioned canonical element `p`
  and an expression `e` with `e ∘ p` an element of `K`, `⟨e, p⟩ ⇒⇒ p'` for an unconditioned
  canonical element `p'` of `K`;
* every element equals an unconditioned canonical element in the theory of the sequence
  (`DeclSeq.exists_ucan`).

The paper justifies Thm 4.5.4 by "a FULL reduction is nothing but the repeated application of
LAZY reductions". The proof here is Tait's method again (`docs/deviations.md` D19). The new case
is Lemma 4.3.15 for an unconditioned right object (FULL-C-FACT, `DeclSeq.fcalc_fac_right_u`).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-! ### `Ω` -/

theorem fomega_app {k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) (Ks : Fin k → GFExp S') :
    ds.FOmega T (.app F Ks) = ds.fsymI T F Ks fun j => ds.FOmega T (Ks j) := by
  rw [FOmega, fsem_app]
  simp only [FExp.subst_elim0]
  rfl

/-- `Ω_{E[F(K⃗), K⃗]} = Ẽ(F̃(Ω_{K⃗}), Ω_{K⃗})`. -/
theorem fomega_cons {n : ℕ} (E : FExp S'.Γ (n + 1)) (X : GFExp S') (Ks : Fin n → GFExp S') :
    ds.FOmega T (E.subst (Fin.cons X Ks)) =
      ds.fsem T E (Fin.cons X Ks) (Fin.cons (ds.FOmega T X) fun p => ds.FOmega T (Ks p)) := by
  rw [fomega_subst]
  congr 1
  funext y
  exact Fin.cases rfl (fun _ => rfl) y

theorem fomega_sub_UCE (K : GFExp S') : ds.FOmega T K ⊆ ds.UCE T K := by
  cases K with
  | var x => exact x.elim0
  | app F Ks =>
    rw [fomega_app]
    obtain ⟨i, h⟩ := sym_entry (ds := ds) F
    exact sym_cases (P := fun _ => True) (Q := fun k _ F => ∀ (Ks : Fin k → GFExp S')
      (Cs : Fin k → Set (GExp S')), ds.fsymI T F Ks Cs ⊆ ds.UCE T (.app F Ks))
      (fun i _ => fsymI_sub_UCE i) ⟨i, h, trivial⟩ Ks _

/-- `I[T]` is computable when `T` is a terminal object. -/
theorem fid_mem_fomega (hT : ds.IsTerminal T) : AExp.id T ∈ ds.FOmega T T := by
  obtain ⟨i, Ps, hr, hm, rfl⟩ := hT
  rw [fomega_app, fsymI_right hr]
  refine SetFix.le_gfp (S := {AExp.id (.app (ds.entry i).sym Ps)}) ?_ rfl
  intro c hc
  rw [show c = _ from hc]
  exact ⟨⟨.id _, .id _⟩, fun j => (Fin.cast hm j).elim0⟩

section

variable (hC : ds.Computable) (hT : ds.IsTerminal T)
include hC hT

private theorem fhprev (i : Fin ds.length) (j : Fin (ds.entry i).D.m) :
    ds.FAllGood T (S'.facPremDom (ds.entry i).fac j) ∧
      ds.FAllGood T (S'.facPremCod (ds.entry i).fac j) :=
  ⟨fallGood hC hT _, fallGood hC hT _⟩

/-! ### Lemmas 4.3.10–4.3.15 -/

/-- Hagino, Lemma 4.3.12, for FULL: the natural transformations of left objects are calculable. -/
theorem fcalc_nt_left {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (j : Fin (ds.entry i).D.m) (Ks : Fin (ds.entry i).D.n → GFExp S') :
    ds.FCalc T (.nt ((ds.entry i).nt j) Ks)
      (ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks)))
      (ds.FOmega T ((S'.facPremCod (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks))) := by
  intro c hc
  have hcCE := fomega_sub_UCE _ hc
  rw [fomega_cons, fomega_app] at hc
  have hcod := facPremCod_var (hC.leftComputable i hl j)
  refine ⟨_, .lnat hl j Ks c, ?_⟩
  rw [hcod]
  show _ ∈ ds.FOmega T (.app (ds.entry i).sym Ks)
  rw [fomega_app]
  refine flfp_left_sub (fhprev hC hT i) (hl := hl) Ks _ ⟨⟨.nt hl j Ks hcCE.1, ?_⟩, j, c, rfl, hc⟩
  have := HasType.comp (nt_hasType i j Ks) hcCE.2
  rwa [hcod] at this

/-- Hagino, Lemma 4.3.13, for FULL: the natural transformations of right objects are calculable. -/
theorem fcalc_nt_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (j : Fin (ds.entry i).D.m) (Ks : Fin (ds.entry i).D.n → GFExp S') :
    ds.FCalc T (.nt ((ds.entry i).nt j) Ks)
      (ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks)))
      (ds.FOmega T ((S'.facPremCod (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks))) := by
  intro c hc
  rw [fomega_cons, fomega_app] at hc
  have hRC : (S'.facPremDom (ds.entry i).fac j).Productive ds.productive 0 := by
    have h := computable_entry ds _ hC i
    unfold Decl.Computable at h
    rw [hr] at h
    exact (productive_facPremDom i j 0).2 (h j)
  obtain ⟨s, hs, hc'⟩ := fsem_decomp _ (fallGood hC hT _) hRC _ _ c hc
  rw [Fin.update_cons_zero] at hc'
  obtain ⟨c'', r, hc''⟩ := (fgfp_right_sub (fhprev hC hT i) (hr := hr) Ks _ hs).2 j c hc'
  refine ⟨c'', r, ?_⟩
  rwa [fomega_cons, fomega_app]

/-- Hagino, Lemma 4.3.14, for FULL: `ψL(e⃗)` is calculable when the `eⱼ` are. -/
theorem fcalc_fac_left {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.FCalc T (es j) (ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.FOmega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.FCalc T (.fac (ds.entry i).fac Ks es)
      (ds.FOmega T (.app (ds.entry i).sym fun p => Ks p.succ)) (ds.FOmega T (Ks 0)) := by
  have fhprev := fhprev hC hT i
  set Ψ := AExp.fac (ds.entry i).fac Ks es with hΨdef
  have hΨ : HasType (Ctx.empty S' 0) Ψ (.app (ds.entry i).sym fun p => Ks p.succ) (Ks 0) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ Ks es hes
    rwa [facDom_entry_left hl, facCod_entry_left hl] at this
  have hKs : (Fin.cons (Ks 0) fun p => Ks p.succ) = Ks := Fin.cons_self_tail Ks
  set ΩK : Fin (ds.entry i).D.n → Set (GExp S') := fun p => ds.FOmega T (Ks p.succ)
  let P : Set (GExp S') := {d | d ∈ ds.fsymI T (ds.entry i).sym (fun p => Ks p.succ) ΩK ∧
    ∃ d', ds.FRed T Ψ d d' ∧ d' ∈ ds.FOmega T (Ks 0)}
  have hP : ds.fleftStep T i (fun p => Ks p.succ) ΩK P ⊆ P := by
    rintro d ⟨hce, j, c₂, rfl, hc₂⟩
    refine ⟨flfp_left_sub fhprev (hl := hl) _ _
      (fleftStep_mono fhprev _ _ (fun d (hd : d ∈ P) => hd.1) ⟨hce, j, c₂, rfl, hc₂⟩), ?_⟩
    obtain ⟨c₃, r₃, hc₃⟩ := fmapE_calc (S'.facPremDom (ds.entry i).fac j) (fhprev j).1
      (K := Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ)
      (L := Fin.cons (Ks 0) fun p => Ks p.succ)
      (Cs := Fin.cons P ΩK) (Cs' := Fin.cons (ds.FOmega T (Ks 0)) ΩK)
      (es := Fin.cons Ψ fun p => .id (Ks p.succ)) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
        rcases varity_facPremDom_zero i j with hv | hv
        · exact .inr (.inr ⟨.inl hv, by rw [hv]; exact hΨ⟩)
        · exact .inl hv)
      (fun x => by
        refine Fin.cases ?_ (fun p => FArgCalc.id_self _ _ _) x
        rcases varity_facPremDom_zero i j with hv | hv <;>
          simp only [Fin.cons_zero, hv, Var.pos_mul]
        · exact fun d hd => hd.2
        · trivial) c₂ hc₂
    have hc₃' : c₃ ∈ ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst Ks) := by
      rw [← hKs, fomega_cons]; exact hc₃
    obtain ⟨c₄, r₄, hc₄⟩ := hcalc j c₃ hc₃'
    refine ⟨c₄, .lfact hl (.comp r₃ r₄), ?_⟩
    rwa [facPremCod_var (hC.leftComputable i hl j)] at hc₄
  intro d hd
  rw [fomega_app, fsymI_left hl] at hd
  obtain ⟨-, d', r, hd'⟩ := SetFix.lfp_le hP hd
  exact ⟨d', r, hd'⟩

/-- Hagino, Lemma 4.3.15 for a right object that is not unconditioned: as for LAZY. -/
theorem fcalc_fac_right_nu {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (hnu : ¬ ds.IsUncond i)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.FCalc T (es j) (ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.FOmega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.FCalc T (.fac (ds.entry i).fac Ks es) (ds.FOmega T (Ks 0))
      (ds.FOmega T (.app (ds.entry i).sym fun p => Ks p.succ)) := by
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
  set ΩK : Fin (ds.entry i).D.n → Set (GExp S') := fun p => ds.FOmega T (Ks p.succ)
  let X : Set (GExp S') := {d | ∃ c ∈ ds.FOmega T (Ks 0), d = .comp Ψ c}
  have hX : X ⊆ ds.frightStep T i (fun p => Ks p.succ) ΩK X := by
    rintro d ⟨c, hc, rfl⟩
    have hcCE := fomega_sub_UCE _ hc
    refine ⟨⟨.rfac hr hnu _ _ hcCE.1, .comp hΨ hcCE.2⟩, fun j c₀ hc₀ => ?_⟩
    obtain ⟨c₁, hD, hc₁⟩ := fdestGood _ (fhprev j).1 (hRC j) i hr Ks es c
      (Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ) (Fin.cons ∅ ΩK)
      rfl c₀ (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    have hc₁' : c₁ ∈ ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst Ks) := by
      rw [← hKs, fomega_cons]
      exact fsem_cons_mono _ (fhprev j).1 (varity_facPremDom_zero i j) _ _
        (Set.singleton_subset_iff.2 hc) hc₁
    obtain ⟨c₂, r₂, hc₂⟩ := hcalc j c₁ hc₁'
    rw [← hKs, fomega_cons] at hc₂
    obtain ⟨c₃, r₃, hc₃⟩ := fmapE_calc (S'.facPremCod (ds.entry i).fac j) (fhprev j).2
      (K := Fin.cons (Ks 0) fun p => Ks p.succ)
      (L := Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ)
      (Cs := Fin.cons (ds.FOmega T (Ks 0)) ΩK) (Cs' := Fin.cons X ΩK)
      (es := Fin.cons Ψ fun p => .id (Ks p.succ)) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
        rcases varity_facPremCod_zero i j with hv | hv
        · exact .inr (.inr ⟨.inl hv, by rw [hv]; exact hΨ⟩)
        · exact .inl hv)
      (fun x => by
        refine Fin.cases ?_ (fun p => FArgCalc.id_self _ _ _) x
        rcases varity_facPremCod_zero i j with hv | hv <;>
          simp only [Fin.cons_zero, hv, Var.pos_mul]
        · exact fun c' hc' => ⟨_, .rfact hr hnu _ _ c', c', hc', rfl⟩
        · trivial) c₂ hc₂
    exact ⟨c₃, .rnat hr hD (.comp r₂ r₃), hc₃⟩
  intro c hc
  refine ⟨_, .rfact hr hnu _ _ c, ?_⟩
  rw [fomega_app, fsymI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, rfl⟩

/-- Hagino, Lemma 4.3.15 for an unconditioned right object: FULL-C-FACT. -/
theorem fcalc_fac_right_u {i : Fin ds.length} (hu : ds.IsUncond i)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.FCalc T (es j) (ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.FOmega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.FCalc T (.fac (ds.entry i).fac Ks es) (ds.FOmega T (Ks 0))
      (ds.FOmega T (.app (ds.entry i).sym fun p => Ks p.succ)) := by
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
  set ΩK : Fin (ds.entry i).D.n → Set (GExp S') := fun p => ds.FOmega T (Ks p.succ)
  set Ω₀ := ds.FOmega T (Ks 0) with hΩ₀
  -- `⟨eⱼ, c₂⟩` for `c₂` built around `c ∈ Ω_{K₀}`
  have hesCalc : ∀ c ∈ Ω₀, ∀ k, ∀ c₂ ∈ ds.fsem T (S'.facPremDom (ds.entry i).fac k)
      (Fin.cons (Ks 0) fun p => Ks p.succ) (Fin.cons {c} ΩK),
      ∃ c₄, ds.FRed T (es k) c₂ c₄ ∧ c₄ ∈ ds.fsem T (S'.facPremCod (ds.entry i).fac k)
        (Fin.cons (Ks 0) fun p => Ks p.succ) (Fin.cons Ω₀ ΩK) := by
    intro c hc k c₂ hc₂
    have hc₂' : c₂ ∈ ds.FOmega T ((S'.facPremDom (ds.entry i).fac k).subst Ks) := by
      rw [← hKs, fomega_cons]
      exact fsem_cons_mono _ (hprev k).1 (varity_facPremDom_zero i k) _ _
        (Set.singleton_subset_iff.2 hc) hc₂
    obtain ⟨c₄, r₄, hc₄⟩ := hcalc k c₂ hc₂'
    rw [← hKs, fomega_cons] at hc₄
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
  have hX : X ⊆ ds.frightStep T i (fun p => Ks p.succ) ΩK X := by
    rintro d ⟨c, hc, hred⟩
    have hcCE := fomega_sub_UCE _ hc
    obtain ⟨hdU, hdT, -⟩ := FRed.sound hC hred hcCE.1 (.comp hΨ hcCE.2)
    refine ⟨⟨hdU, hdT⟩, fun j c₀ hc₀ => ?_⟩
    rcases FRed.fac_inv hred with ⟨-, hnu, -⟩ | ⟨-, es', hs, hs', rfl⟩ | ⟨hl, -⟩
    · exact (hnu hu).elim
    swap
    · rw [hr] at hl; cases hl
    obtain ⟨c₁, hD, hc₁⟩ := fdestGood _ (hprev j).1 (hRC j) i hr
      (Fin.cons T fun q => Ks q.succ) es' (.id T)
      (Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ) (Fin.cons ∅ ΩK)
      rfl c₀ (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero, Fin.cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    have hj : ∃ c₄, ds.FRed T (es' j) c₁ c₄ ∧ c₄ ∈ ds.fsem T (S'.facPremCod (ds.entry i).fac j)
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
          have hc₁' : c₁ ∈ ds.fsem T (S'.facPremDom (ds.entry i).fac j)
              (Fin.cons (Ks 0) fun p => Ks p.succ) (Fin.cons {AExp.id K₀} ΩK) := by
            rw [hK, ← e₁]; exact hc₁
          exact hesCalc _ hc j c₁ hc₁'
        · rw [he]
          obtain ⟨c₂, r₂, hc₂⟩ := fmapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
            (K := Fin.cons T fun p => Ks p.succ) (L := Fin.cons (Ks 0) fun p => Ks p.succ)
            (Cs := Fin.cons {(AExp.id T : GExp S')} ΩK) (Cs' := Fin.cons {c} ΩK)
            (es := Fin.cons c fun p => .id (Ks p.succ)) (u := .pos) (.inl rfl)
            (fun x => by
              refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
              rcases varity_facPremDom_zero i j with hv | hv
              · exact .inr (.inr ⟨.inl hv, by rw [hv]; exact hcT⟩)
              · exact .inl hv)
            (fun x => by
              refine Fin.cases ?_ (fun p => FArgCalc.id_self _ _ _) x
              rcases varity_facPremDom_zero i j with hv | hv <;>
                simp only [Fin.cons_zero, hv, Var.pos_mul]
              · rintro _ rfl
                exact ⟨c, ucan_fred_id hcCE.1 hcT, rfl⟩
              · trivial) c₁ hc₁
          obtain ⟨c₄, r₄, hc₄⟩ := hesCalc c hc j c₂ hc₂
          exact ⟨c₄, .comp r₂ r₄, hc₄⟩
    obtain ⟨c₄, r₄, hc₄⟩ := hj
    have hc₄' : c₄ ∈ ds.fsem T (S'.facPremCod (ds.entry i).fac j)
        (Fin.cons T fun p => Ks p.succ) (Fin.cons Ω₀ ΩK) := by
      convert hc₄ using 1
      exact fsem_congr _ fun y hy => by
        revert hy
        exact Fin.cases (fun h => (hU j h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
    obtain ⟨c₅, r₅, hc₅⟩ := fmapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
      (K := Fin.cons T fun p => Ks p.succ) (L := Fin.cons T fun p => Ks p.succ)
      (Cs := Fin.cons Ω₀ ΩK) (Cs' := Fin.cons X ΩK)
      (es := Fin.cons (.fac (ds.entry i).fac (Fin.cons T fun p => Ks p.succ) es')
        fun p => .id (Ks p.succ))
      (u := .pos) (.inl rfl)
      (fun y => Fin.cases (.inl (FExp.varity_eq_free_of_not_occurs _ (hU j)))
        (fun p => FExp.ArgOK.id _ _ _) y)
      (fun y => by
        refine Fin.cases ?_ (fun p => FArgCalc.id_self _ _ _) y
        rw [FExp.varity_eq_free_of_not_occurs _ (hU j)]
        trivial) c₄ hc₄'
    refine ⟨c₅, .rnat hr hD (.comp r₄ r₅), ?_⟩
    convert hc₅ using 1
    exact fsem_congr _ fun y hy => by
      revert hy
      exact Fin.cases (fun h => (hU j h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
  intro c hc
  obtain ⟨d, hred⟩ := hres c hc
  refine ⟨d, hred, ?_⟩
  rw [fomega_app, fsymI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, hred⟩

/-- Hagino, Lemma 4.3.15, for FULL. -/
theorem fcalc_fac_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.FCalc T (es j) (ds.FOmega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.FOmega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.FCalc T (.fac (ds.entry i).fac Ks es) (ds.FOmega T (Ks 0))
      (ds.FOmega T (.app (ds.entry i).sym fun p => Ks p.succ)) := by
  by_cases hu : ds.IsUncond i
  · exact fcalc_fac_right_u hC hT hu Ks es hes hcalc
  · exact fcalc_fac_right_nu hC hT hr hu Ks es hes hcalc

/-! ### Thm 4.3.16 -/

/-- Hagino, Thm 4.3.16, for FULL: every expression `e : A → B` is calculable with respect to
`Ω_A → Ω_B`. -/
theorem fcalc_of_hasType {e : GExp S'} {A B : GFExp S'} (h : HasType (Ctx.empty S' 0) e A B) :
    ds.FCalc T e (ds.FOmega T A) (ds.FOmega T B) := by
  induction h with
  | id K => exact FCalc.id K _
  | comp _ _ ih₁ ih₂ => exact ih₂.comp ih₁
  | @nt k α Ks =>
    obtain ⟨i, j, hσ⟩ := nt_entry (ds := ds) α
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp hσ
    cases eq_of_heq h
    rw [ntDom_eq, ntCod_eq]
    rcases hs : (ds.entry i).D.side
    · exact fcalc_nt_left hC hT hs j Ks
    · exact fcalc_nt_right hC hT hs j Ks
  | @fac k m ψ Ks es hes ih =>
    obtain ⟨i, hσ⟩ := fac_entry (ds := ds) ψ
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp hσ
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp (eq_of_heq h)
    cases eq_of_heq h
    rcases hs : (ds.entry i).D.side
    · rw [facDom_entry_left hs, facCod_entry_left hs]
      exact fcalc_fac_left hC hT hs Ks es hes ih
    · rw [facDom_entry hs, facCod_entry ds hs]
      exact fcalc_fac_right hC hT hs Ks es hes ih
  | @fn k v F es Ks Ls hes hfix ih =>
    have hF : ds.FGoodSym T F :=
      let ⟨i, h⟩ := sym_entry (ds := ds) F
      ⟨i, h, fgoodAt hC hT i⟩
    rw [fomega_app, fomega_app]
    refine hF.funct es Ks Ls _ _ (.fn F es Ks Ls hes hfix) fun p => ?_
    have hp := ih p
    rcases hv : v p
    · rw [hv] at hp; exact hp
    · rw [hv] at hp; exact hp
    · trivial
    · have h := hes p
      rw [hfix p hv, hv] at h
      obtain ⟨-, hKL⟩ := HasType.unique (.id _) h
      have hKL' : Ks p = Ls p := hKL
      rw [hfix p hv, ← hKL']
      exact ⟨rfl, FCalc.id _ _⟩
  | var f => exact f.elim

/-! ### Thm 4.5.4 -/

/-- Every unconditioned canonical element is computable (Cor 4.3.17 for FULL). -/
theorem ucan_mem_fomega {p : GExp S'} {K : GFExp S'} (hp : ds.UCan p)
    (ht : p.IsElement T K) : p ∈ ds.FOmega T K := by
  obtain ⟨p', r, hp'⟩ := fcalc_of_hasType hC hT ht _ (fid_mem_fomega hT)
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
