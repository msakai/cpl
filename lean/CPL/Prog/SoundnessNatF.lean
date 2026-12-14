module

public import CPL.Prog.SoundnessRules

/-!
# Well-definedness of the rule R-NAT-F (Hagino, Thm 4.3.1)

The case R-NAT-F of Thm 4.3.1: `⟨ψP(ê⃗) ∘ c, P(E⃗), R⟩ ⇝ ⟨ψR(e⃗), ψP(…, c'', …) ∘ I⟩`. As in the
paper, `P(E⃗)[ψR(e⃗)/R]` is expanded by `RFEQ`, the composite of two factorizers is computed by
REQC (Prop 4.1.4), and the components are compared with `REQₖ`. The form (P) of `P` (Def 4.1.5)
makes `R` occur only in `E_q`, and `Y_q` only in `E'_{P,j}` (see `docs/deviations.md` D15).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

theorem dest_app {i i' : Fin ds.length} (hr' : (ds.entry i').D.side = .right)
    {Es : Fin (ds.entry i').D.n → FExp S'.Γ 1} {q : Fin (ds.entry i').D.n}
    (hq : (Es q).Occurs 0) {j : Fin (ds.entry i').D.m}
    (hj : (S'.facPremDom (ds.entry i').fac j).IsVar 0)
    (hjq : (S'.facPremCod (ds.entry i').fac j).Occurs q.succ)
    {Ksp : Fin ((ds.entry i').D.n + 1) → GFExp S'} {ês : Fin (ds.entry i').D.m → GExp S'}
    {c c' : GExp S'} {KsR : Fin ((ds.entry i).D.n + 1) → GFExp S'}
    {esR : Fin (ds.entry i).D.m → GExp S'} {c'' : GExp S'}
    (ihr : RedSound ds T ((ds.entry i').rnatArg j Ksp ês) c c')
    (ihd : DestSound ds T i c' ((S'.facPremCod (ds.entry i').fac j).subst
      (Fin.cons (.app (ds.entry i').sym Es) Es)) KsR esR c'') :
    DestSound ds T i (.comp (.fac (ds.entry i').fac Ksp ês) c) (.app (ds.entry i').sym Es) KsR esR
      (.comp (.fac (ds.entry i').fac (Fin.cons T fun p => (Es p).subst fun _ => KsR 0)
        ((ds.entry i').natfArgs T Ksp ês c j c'')) (.id T)) := by
  intro hr hprod hc Ps ht
  have hΓ := ds.noFree CSig.empty_noFree
  -- `q` and `j` are the ones given by the productivity of `P(E⃗)`
  obtain ⟨q₀, hpq, hEsq, hq₀⟩ := hprod
  obtain rfl : q = q₀ := by_contra fun h => hq₀ q h hq
  have hPI := (productive_sym i' q).1 hpq
  have hvq : (ds.entry i').D.extVar q = .pos :=
    (ds.entry i').D.extVar_of_productiveIn (ds.entry_noFree CSig.empty_noFree i')
      (entryProd_sound ds CSig.empty_noFree _ (fun _ _ F => nomatch F) i') hPI
  obtain ⟨-, hUnc, hDomV, j₀, hj₀prod, hj₀'⟩ := hPI
  have hDom : ∀ k, ¬ ((ds.entry i').D.dom k).Occurs q.succ := fun k h => by
    rw [FExp.isVar_iff.1 (hDomV k)] at h
    exact Fin.succ_ne_zero q h.symm
  obtain rfl : j = j₀ := by_contra fun h => hj₀' j h ((occurs_facPremCod i' j _).1 hjq)
  simp only [Decl.Unconditioned, hr'] at hUnc
  have hU : ∀ k, ¬ (S'.facPremCod (ds.entry i').fac k).Occurs 0 :=
    fun k h => hUnc k ((occurs_facPremCod i' k 0).1 h)
  have hD : ∀ k, ¬ (S'.facPremDom (ds.entry i').fac k).Occurs q.succ :=
    fun k h => hDom k ((occurs_facPremDom i' k _).1 h)
  have hj' : ∀ k, k ≠ j → ¬ (S'.facPremCod (ds.entry i').fac k).Occurs q.succ :=
    fun k hk h => hj₀' k hk ((occurs_facPremCod i' k _).1 h)
  have hPj := (productive_facPremCod i' j q.succ).2 hj₀prod
  have hjdom := FExp.isVar_iff.1 hj
  have hEsq_pos : (Es q).varity 0 = .pos := hEsq.varity hΓ (productive_sound ds)
  have hclosed : ∀ p, p ≠ q → ∀ y, ¬ (Es p).Occurs y := fun p hp y h =>
    hq₀ p hp (by rwa [Subsingleton.elim y 0] at h)
  -- the typing of `ψP[Ksp](ê⃗) ∘ c`
  obtain ⟨hψ, hcT⟩ := ht.comp_inv
  have hes := hψ.fac_inv'
  have hcod := (HasType.unique (.fac _ _ _ hes) hψ).2
  rw [facCod_entry ds hr'] at hcod
  injection hcod with _ _ _ hKsp
  have hcT' : HasType (Ctx.empty S' 0) c T (Ksp 0) := by
    have := hcT
    simp only [AExp.type] at this
    rwa [facDom_entry hr'] at this
  have hesj : HasType (Ctx.empty S' 0) (ês j) (Ksp 0)
      ((S'.facPremCod (ds.entry i').fac j).subst Ksp) := by
    have := hes j
    rwa [hjdom] at this
  -- `⟨E'_{P,j}[ψP(ê⃗)/P] ∘ ê_j, c⟩ ⇒ c'`, where `E'_{P,j}[ψP(ê⃗)/P] ≡ I`
  have hK : (Fin.cons (Ksp 0) fun p => Ksp p.succ) = Ksp := Fin.cons_self_tail Ksp
  have hm : HasType (Ctx.empty S' 0)
      (Entry.mapSelf (S'.facPremCod (ds.entry i').fac j) (Ksp 0) (fun p => Ksp p.succ)
        (.fac (ds.entry i').fac Ksp ês))
      ((S'.facPremCod (ds.entry i').fac j).subst Ksp)
      ((S'.facPremCod (ds.entry i').fac j).subst Ksp) := by
    have := FExp.mapE_hasType (ρ := Ctx.empty S' 0) hΓ (S'.facPremCod (ds.entry i').fac j)
      (K := Fin.cons (Ksp 0) fun p => Ksp p.succ) (L := Fin.cons (Ksp 0) fun p => Ksp p.succ)
      (es := Fin.cons (.fac (ds.entry i').fac Ksp ês) fun p => .id (Ksp p.succ)) (u := .pos)
      (.inl rfl) fun x => by
        refine Fin.cases (.inl (FExp.varity_eq_free_of_not_occurs _ (hU j)))
          (fun p => FExp.ArgOK.id _ _ _) x
    exact (congrArg₂ (HasType (Ctx.empty S' 0) _) (congrArg _ hK) (congrArg _ hK)).mp this
  have hmc : HasType (Ctx.empty S' 0)
      (.comp ((ds.entry i').rnatArg j Ksp ês) c) T ((S'.facPremCod (ds.entry i').fac j).subst Ksp) :=
    HasType.comp (HasType.comp hm hesj) hcT'
  obtain ⟨hc', htc', r''⟩ := ihr _ hc.comp_inv hmc
  have r' : Eqv ds.theory (.comp (ês j) c) c' :=
    ((Eqv.assoc hmc).trans (Eqv.comp_of_id_left
      (mapE_cons_id_eqv (ds := ds) _ (hU j) (Fin.cons (Ksp 0) fun p => Ksp p.succ) _)
      (HasType.comp hm (HasType.comp hesj hcT')))).symm.trans r''
  -- `⟨c', E'_{P,j}[E⃗/Y⃗], R⟩ ⇝ ⟨ψR(e⃗), c''⟩`
  have hE''sub : ((S'.facPremCod (ds.entry i').fac j).subst
      (Fin.cons (.app (ds.entry i').sym Es) Es)).subst (fun _ => .app (ds.entry i).sym Ps) =
      (S'.facPremCod (ds.entry i').fac j).subst Ksp := by
    rw [FExp.subst_subst]
    refine FExp.subst_congr_of_occurs _ fun x hx => ?_
    revert hx
    refine Fin.cases (fun h => (hU j h).elim) (fun p _ => ?_) x
    exact (congrFun hKsp p).symm
  have hE''prod : ((S'.facPremCod (ds.entry i').fac j).subst
      (Fin.cons (.app (ds.entry i').sym Es) Es)).Productive ds.productive 0 :=
    hPj.subst hEsq fun z hz hocc => by
      revert hz hocc
      refine Fin.cases (fun _ h => (hU j h).elim) (fun p hp _ => ?_) z
      exact hq₀ p fun h => hp (h ▸ rfl)
  obtain ⟨hKsR, hesR, hc'', htc'', heqv⟩ :=
    ihd hr hE''prod hc' Ps (by rw [hE''sub]; exact htc')
  subst hKsR
  -- notation: `D = KsR 0`, `A = E⃗[D/R]`, `B = E⃗[R(P⃗)/R]`
  have hψR : HasType (Ctx.empty S' 0) (.fac (ds.entry i).fac KsR esR) (KsR 0)
      (.app (ds.entry i).sym fun p => KsR p.succ) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ KsR esR hesR
    rwa [facDom_entry hr, facCod_entry ds hr] at this
  have hAB : ∀ p, p ≠ q → (Es p).subst (fun _ => KsR 0) =
      (Es p).subst (fun _ => .app (ds.entry i).sym fun p => KsR p.succ) := fun p hp =>
    FExp.subst_congr_of_occurs _ fun y hy => (hclosed p hp y hy).elim
  have hKspB : ∀ p, Ksp p.succ = (Es p).subst (fun _ => .app (ds.entry i).sym fun p => KsR p.succ) :=
    fun p => congrFun hKsp p
  have key : ∀ (F : FExp S'.Γ ((ds.entry i').D.n + 1)) (X Y : GFExp S')
      (Us Vs : Fin (ds.entry i').D.n → GFExp S'),
      (F.Occurs 0 → X = Y) → (∀ p, F.Occurs p.succ → Us p = Vs p) →
      F.subst (Fin.cons X Us) = F.subst (Fin.cons Y Vs) := fun F X Y Us Vs h0 hs =>
    FExp.subst_congr_of_occurs F fun x hx => by
      revert hx
      exact Fin.cases (fun h => h0 h) (fun p h => hs p h) x
  have hKspA : ∀ (F : FExp S'.Γ ((ds.entry i').D.n + 1)), ¬ F.Occurs q.succ → ∀ X,
      F.subst (Fin.cons X fun p => Ksp p.succ) =
        F.subst (Fin.cons X fun p => (Es p).subst fun _ => KsR 0) := fun F hF X =>
    key F X X _ _ (fun _ => rfl) fun p hp => by
      rw [hKspB, hAB p fun h => hF (h ▸ hp)]
  have hKs : Ksp = Fin.cons (Ksp 0) fun p => Ksp p.succ := (Fin.cons_self_tail Ksp).symm
  -- the arguments of the new factorizer are typed
  have hnatf : ∀ k, HasType (Ctx.empty S' 0) ((ds.entry i').natfArgs T Ksp ês c j c'' k)
      ((S'.facPremDom (ds.entry i').fac k).subst (Fin.cons T fun p => (Es p).subst fun _ => KsR 0))
      ((S'.facPremCod (ds.entry i').fac k).subst
        (Fin.cons T fun p => (Es p).subst fun _ => KsR 0)) := fun k => by
    by_cases hk : k = j
    · subst hk
      rw [Entry.natfArgs, Function.update_self, hjdom]
      have := htc''
      rw [FExp.subst_subst] at this
      refine (congrArg (HasType _ c'' T) ?_).mp this
      refine FExp.subst_congr_of_occurs _ fun x hx => ?_
      revert hx
      exact Fin.cases (fun h => (hU k h).elim) (fun _ _ => rfl) x
    · rw [Entry.natfArgs, Function.update_of_ne hk]
      have hm := FExp.mapE_hasType (ρ := Ctx.empty S' 0) hΓ (S'.facPremDom (ds.entry i').fac k)
        (K := Fin.cons T fun p => Ksp p.succ) (L := Fin.cons (Ksp 0) fun p => Ksp p.succ)
        (es := Fin.cons c fun p => .id (Ksp p.succ)) (u := .pos) (.inl rfl) fun x => by
          refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
          rcases varity_facPremDom_zero i' k with hv | hv
          · refine .inr (.inr ⟨.inl hv, ?_⟩)
            simp only [Fin.cons_zero, hv, Var.pos_mul]
            exact hcT'
          · exact .inl hv
      rw [← hKs, hKspA _ (hD k)] at hm
      have he := hes k
      rw [hKs, key _ _ T _ (fun p => (Es p).subst fun _ => KsR 0) (fun h => (hU k h).elim)
        fun p hp => by rw [hKspB, hAB p fun h => hj' k hk (h ▸ hp)], ← hKs] at he
      exact .comp he hm
  have hfacT : HasType (Ctx.empty S' 0)
      (.fac (ds.entry i').fac (Fin.cons T fun p => (Es p).subst fun _ => KsR 0)
        ((ds.entry i').natfArgs T Ksp ês c j c''))
      T (.app (ds.entry i').sym fun p => (Es p).subst fun _ => KsR 0) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ _ _ hnatf
    rwa [facDom_entry hr', facCod_entry ds hr'] at this
  refine ⟨rfl, hesR, .fac ⟨i', hr', rfl⟩ (.id T), .comp hfacT (.id T), ?_⟩
  -- the equation
  set A : Fin (ds.entry i').D.n → GFExp S' := fun p => (Es p).subst fun _ => KsR 0 with hA
  set B : Fin (ds.entry i').D.n → GFExp S' :=
    fun p => (Es p).subst fun _ => .app (ds.entry i).sym fun p => KsR p.succ with hB
  set ψR : GExp S' := .fac (ds.entry i).fac KsR esR with hψR_def
  set ψP : GExp S' := .fac (ds.entry i').fac (Fin.cons T A) ((ds.entry i').natfArgs T Ksp ês c j c'')
    with hψP_def
  set hfun : Fin (ds.entry i').D.n → GExp S' := fun p =>
    if (ds.entry i').D.extVar p = .fixed then .id (A p) else (Es p).mapE (fun _ => KsR 0) fun _ => ψR
    with hfun_def
  have hmap : (FExp.app (ds.entry i').sym Es).mapE (fun _ => KsR 0) (fun _ => ψR) =
      .fn (ds.entry i').sym hfun := rfl
  have hfq : hfun q = (Es q).mapE (fun _ => KsR 0) fun _ => ψR := by
    simp only [hfun_def, hvq]
    rfl
  have hhq : HasType (Ctx.empty S' 0) (hfun q) (A q) (B q) := by
    rw [hfq]
    exact FExp.mapE_hasType (ρ := Ctx.empty S' 0) hΓ (Es q) (K := fun _ => KsR 0)
      (L := fun _ => .app (ds.entry i).sym fun p => KsR p.succ) (u := .pos) (.inl rfl) fun x => by
        rw [Subsingleton.elim x 0]
        refine .inr (.inr ⟨.inl hEsq_pos, ?_⟩)
        simp only [hEsq_pos, Var.pos_mul]
        exact hψR
  set h' : Fin (ds.entry i').D.n → GExp S' := Function.update (fun p => .id (A p)) q (hfun q)
    with hh'_def
  have hh'q : h' q = hfun q := Function.update_self _ _ _
  have hh'p : ∀ p, p ≠ q → h' p = .id (A p) := fun p hp => Function.update_of_ne hp _ _
  have hfix : ∀ p, (ds.entry i').D.extVar p = .fixed → p ≠ q := fun p hp h => by
    rw [h, hvq] at hp; cases hp
  have hfn' : HasType (Ctx.empty S' 0) (.fn (ds.entry i').sym h') (.app (ds.entry i').sym A)
      (.app (ds.entry i').sym B) := by
    refine .fn _ _ _ _ (fun p => ?_) (fun p hp => hh'p p (hfix p hp))
    by_cases hpq : p = q
    · subst hpq
      rw [hh'q, hvq]
      exact hhq
    · rw [hh'p p hpq, show B p = A p from (hAB p hpq).symm, Var.src_self, Var.tgt_self]
      exact .id _
  have hclosedRel : ∀ p, p ≠ q → Rel ds.theory (A p) (A p)
      ((Es p).mapE (fun _ => KsR 0) fun _ => ψR) (.id (A p)) := fun p hp =>
    FExp.mapE_closed_rel hΓ (Es p) (hclosed p hp) _ _
  have hfnrel : Eqv ds.theory (.fn (ds.entry i').sym hfun) (.fn (ds.entry i').sym h') := by
    refine ⟨_, _, Rel.fn _ (Ks := A) (Ls := B) (fun p => ?_) (fun p hp => ?_)
      (fun p hp => hh'p p (hfix p hp))⟩
    · by_cases hpq : p = q
      · subst hpq
        rw [hh'q, hvq]
        exact .refl hhq
      · rw [hh'p p hpq, show B p = A p from (hAB p hpq).symm, Var.src_self, Var.tgt_self]
        by_cases hpf : (ds.entry i').D.extVar p = .fixed
        · simp only [hfun_def, hpf, ↓reduceIte]
          exact .refl (.id _)
        · simp only [hfun_def, hpf, ↓reduceIte]
          exact hclosedRel p hpq
    · simp only [hfun_def, hp, ↓reduceIte]
  -- `P(h⃗') ∘ ψP(…)` by `RFEQ` and REQC
  have hexp := fnExpand_right hr' hfn'
  have hFt := ((feq_eqv hfn').rel hfn').typed.2
  rw [hexp] at hFt
  have hR := reqc_eqv hr' hU hFt.fac_inv' (C := T) (e₀ := ψP) hfacT
  -- `ψP[Ksp](ê⃗) ∘ c` by REQC
  have hL := reqc_eqv hr' hU hes hcT'
  rw [hKsp] at hL
  simp only [Fin.cons_succ] at hR
  have hT₁ := (hR.rel (.comp hFt hfacT)).typed.2
  -- `E[x/P, h⃗'/Y⃗] ≡ I` when `Y_q` does not occur in `E`
  have hidmap : ∀ F : FExp S'.Γ ((ds.entry i').D.n + 1), ¬ F.Occurs q.succ →
      Eqv ds.theory (F.mapE (Fin.cons (.app (ds.entry i').sym A) A)
        (Fin.cons (.id (.app (ds.entry i').sym A)) h'))
        (.id (F.subst (Fin.cons (.app (ds.entry i').sym A) A))) := fun F hF => by
    rw [FExp.mapE_congr hΓ F (K' := Fin.cons (.app (ds.entry i').sym A) A)
      (es' := fun y => .id ((Fin.cons (.app (ds.entry i').sym A) A : Fin _ → GFExp S') y))
      fun y hy => ⟨?_, fun _ => rfl⟩]
    · exact (FExp.mapE_id_rel F _).eqv
    · revert hy
      refine Fin.cases (fun _ => rfl) (fun p hp => ?_) y
      exact hh'p p fun h => hF (h ▸ hp)
  have hmB : ∀ F : FExp S'.Γ ((ds.entry i').D.n + 1), ¬ F.Occurs q.succ → ∀ x,
      Entry.mapSelf F T B x = Entry.mapSelf F T A x := fun F hF x =>
    FExp.mapE_congr hΓ F fun y hy => by
      revert hy
      refine Fin.cases (fun _ => ⟨rfl, fun _ => rfl⟩) (fun p hp => ?_) y
      have := (hAB p fun h => hF (h ▸ hp)).symm
      exact ⟨congrArg AExp.id this, fun _ => this⟩
  have hmj : ∀ (X : GFExp S') (Ps : Fin (ds.entry i').D.n → GFExp S') x,
      Entry.mapSelf (S'.facPremDom (ds.entry i').fac j) X Ps x = x := fun X Ps x => by
    rw [Entry.mapSelf, hjdom]; rfl
  -- `E'_{P,j}[I/P, h⃗'/Y⃗] ≡ E'_{P,j}[E⃗/Y⃗][ψR(e⃗)/R]`
  have hconv : Eqv ds.theory ((S'.facPremCod (ds.entry i').fac j).mapE
      (Fin.cons (.app (ds.entry i').sym A) A) (Fin.cons (.id (.app (ds.entry i').sym A)) h'))
      (((S'.facPremCod (ds.entry i').fac j).subst (Fin.cons (.app (ds.entry i').sym Es) Es)).mapE
        (fun _ => KsR 0) fun _ => ψR) := by
    rw [FExp.subst_mapE]
    have hK : (fun x => ((Fin.cons (.app (ds.entry i').sym Es) Es :
        Fin ((ds.entry i').D.n + 1) → FExp S'.Γ 1) x).subst fun _ => KsR 0) =
        Fin.cons (.app (ds.entry i').sym A) A :=
      funext fun x => Fin.cases rfl (fun _ => rfl) x
    rw [hK]
    refine (FExp.mapE_rel (Θ := ds.theory) hΓ _ (L := Fin.cons (.app (ds.entry i').sym B) B)
      (u := .pos) (.inl rfl) fun x => ?_).eqv
    revert x
    refine Fin.cases (.inl (FExp.varity_eq_free_of_not_occurs _ (hU j))) fun p => ?_
    by_cases hpq : p = q
    · subst hpq
      have hw := hPj.varity hΓ (productive_sound ds)
      refine .inr (.inr ⟨.inl hw, ?_⟩)
      simp only [Fin.cons_succ, hw, Var.pos_mul, hh'q]
      rw [← hfq]
      exact .refl hhq
    · simp only [Fin.cons_succ, hh'p p hpq]
      have r := (hclosedRel p hpq).symm
      have hBA : B p = A p := (hAB p hpq).symm
      by_cases hf : (S'.facPremCod (ds.entry i').fac j).varity p.succ = .free
      · exact .inl hf
      by_cases hx : (S'.facPremCod (ds.entry i').fac j).varity p.succ = .fixed
      · exact .inr (.inl ⟨hx, hBA.symm, hBA ▸ r⟩)
      · refine .inr (.inr ⟨?_, ?_⟩)
        · revert hf hx
          generalize (S'.facPremCod (ds.entry i').fac j).varity p.succ = b
          revert b; decide
        · rw [hBA, Var.src_self, Var.tgt_self]
          exact r
  have hnj : (ds.entry i').natfArgs T Ksp ês c j c'' j = c'' := Function.update_self _ _ _
  have hcomp : ∀ k, Eqv ds.theory
      (.comp (.comp ((S'.facPremCod (ds.entry i').fac k).mapE
          (Fin.cons (.app (ds.entry i').sym A) A) (Fin.cons (.id (.app (ds.entry i').sym A)) h'))
        (.comp (.nt ((ds.entry i').nt k) A) ((S'.facPremDom (ds.entry i').fac k).mapE
          (Fin.cons (.app (ds.entry i').sym A) A) (Fin.cons (.id (.app (ds.entry i').sym A)) h'))))
        (Entry.mapSelf (S'.facPremDom (ds.entry i').fac k) T B ψP))
      (.comp (ês k) (Entry.mapSelf (S'.facPremDom (ds.entry i').fac k) T B c)) := fun k => by
    have htk := hT₁.fac_inv' k
    by_cases hk : k = j
    · subst hk
      have hMj : (S'.facPremDom (ds.entry i').fac k).mapE (Fin.cons (.app (ds.entry i').sym A) A)
          (Fin.cons (.id (.app (ds.entry i').sym A)) h') = .id (.app (ds.entry i').sym A) := by
        rw [hjdom]; rfl
      rw [hMj, hmj, hmj]
      rw [hMj, hmj] at htk
      have hα := nt_hasType i' k A
      rw [hjdom] at hα
      have e₁ := Eqv.comp_left (Θ := ds.theory) (Eqv.comp_right (Eqv.comp_id hα) htk.comp_inv.1) htk
      have t₁ := (e₁.rel htk).typed.2
      have e₂ := e₁.trans (Eqv.assoc t₁)
      have t₂ := (e₂.rel htk).typed.2
      have rq := (req_rel hr' k (Ks := Fin.cons T A) hnatf
        (by rw [hmj]; exact t₂.comp_inv.2)).eqv
      rw [hmj] at rq
      simp only [Entry.rnatArg, hnj, Fin.cons_zero, Fin.cons_succ] at rq
      have e₃ := e₂.trans (Eqv.comp_right rq t₂)
      have t₃ := (e₃.rel htk).typed.2
      have e₄ := e₃.trans (Eqv.comp_right (Eqv.comp_of_id_left
        (mapE_cons_id_eqv (ds := ds) _ (hU k) (Fin.cons T A) ψP) t₃.comp_inv.2) t₃)
      have t₄ := (e₄.rel htk).typed.2
      have e₅ := e₄.trans (Eqv.comp_left hconv t₄)
      exact (e₅.trans heqv.symm).trans r'.symm
    · have e₁ := Eqv.comp_left (Eqv.comp_of_id_left (hidmap _ (hj' k hk)) htk.comp_inv.1) htk
      have t₁ := (e₁.rel htk).typed.2
      have e₂ := e₁.trans
        (Eqv.comp_left (Eqv.comp_of_id_right (hidmap _ (hD k)) t₁.comp_inv.1) t₁)
      have t₂ := (e₂.rel htk).typed.2
      rw [hmB _ (hD k)] at t₂
      have rq := (req_rel hr' k (Ks := Fin.cons T A) hnatf t₂).eqv
      simp only [Fin.cons_zero, Fin.cons_succ] at rq
      rw [← hmB _ (hD k)] at rq
      have e₃ := e₂.trans rq
      have t₃ := (e₃.rel htk).typed.2
      have e₄ := e₃.trans (Eqv.comp_of_id_left
        (mapE_cons_id_eqv (ds := ds) _ (hU k) (Fin.cons T A) ψP) t₃)
      have hn : (ds.entry i').natfArgs T Ksp ês c j c'' k =
          .comp (ês k) (Entry.mapSelf (S'.facPremDom (ds.entry i').fac k) T B c) := by
        rw [Entry.natfArgs, Function.update_of_ne hk, hKsp]
      rw [hn] at e₄
      exact e₄
  rw [hmap]
  have hfn : HasType (Ctx.empty S' 0) (.fn (ds.entry i').sym hfun) (.app (ds.entry i').sym A)
      (.app (ds.entry i').sym B) := (hfnrel.rel' hfn').typed.1
  have hT₀ : HasType (Ctx.empty S' 0) (.comp (.fn (ds.entry i').sym hfun) (.comp ψP (.id T))) T
      (.app (ds.entry i').sym B) := .comp hfn (.comp hfacT (.id T))
  have eR₁ := hfnrel.comp_left hT₀
  have tR₁ := (eR₁.rel hT₀).typed.2
  have eR₂ := eR₁.trans (Eqv.comp_right (Eqv.comp_id hfacT) tR₁)
  have tR₂ := (eR₂.rel hT₀).typed.2
  have eR₃ := eR₂.trans (Eqv.comp_left (feq_eqv hfn') tR₂)
  rw [hexp] at eR₃
  have eR := eR₃.trans hR
  have hLt := (hL.rel ht).typed.2
  have eM := Eqv.fac (fun k => (hcomp k).symm) hLt
  exact hL.trans (eM.trans eR.symm)

end DeclSeq

end CPL
