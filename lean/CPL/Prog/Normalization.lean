module

public import CPL.Prog.NormGood

/-!
# The normalization theorem (Hagino, Section 4.3)

For a computable sequence of declarations starting from the empty signature, whose `T` is a
terminal object (a right object with no natural transformations, like `1`):

* Lemmas 4.3.10–4.3.15: identities, composites, natural transformations and factorizers are
  calculable (`Calc e Ω_A Ω_B` for `e : A → B`); all but Lemma 4.3.15 (`DeclSeq.calc_fac_right`)
  for every reduction system (`DeclSeq.RedSys.calc_nt_left`, …);
* Thm 4.3.16 (`DeclSeq.calc_of_hasType`, from `DeclSeq.RedSys.calc_of_hasType_of`): every
  expression is calculable;
* Cor 4.3.17 (`DeclSeq.canonical_mem_omega`): every canonical element is computable;
* Thm 4.3.2 (`DeclSeq.normalization`): for a canonical element `c` and an expression `e` with
  `e ∘ c` an element, `⟨e, c⟩ ⇒ c'` for a canonical element `c'`;
* Cor 4.3.3 (`DeclSeq.exists_canonical`): every element equals a canonical element in the theory of
  the sequence.

Together with determinism (`DeclSeq.Red.det`), the reduction rules thus define a total function:
every CPL program terminates.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

theorem _root_.CPL.FExp.subst_elim0 {Γ : FSig} (K : FExp Γ 0) : K.subst Fin.elim0 = K := by
  have := FExp.subst_closed K FExp.var Fin.elim0
  rwa [FExp.subst_var] at this

/-! ### Symbols of entries -/

theorem nt_entry {k : ℕ} (α : S'.NT k) :
    ∃ i j, (⟨k, α⟩ : S'.AnyNT) = ⟨_, (ds.entry i).nt j⟩ := by
  have h := classifyNT_spec ds α
  revert h
  rcases ds.classifyNT α with β | ⟨i, j⟩
  · exact β.elim
  · exact fun h => ⟨i, j, h⟩

theorem fac_entry {k m : ℕ} (ψ : S'.Fac k m) :
    ∃ i, (⟨k, m, ψ⟩ : S'.AnyFac) = ⟨_, _, (ds.entry i).fac⟩ := by
  have h := classifyFac_spec ds ψ
  revert h
  rcases ds.classifyFac ψ with φ | i
  · exact φ.elim
  · exact fun h => ⟨i, h⟩

theorem facCod_entry_left {i : Fin ds.length} (h : (ds.entry i).D.side = .left) {l : ℕ}
    (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ l) :
    (S'.facCod (ds.entry i).fac).subst Ks = Ks 0 := by
  rw [Entry.fac, (ds.entry i).hom.facCod_fac]
  show ((((ds.entry i).D.facCod)).rename _).subst Ks = _
  simp only [Decl.facCod, h]
  rfl

namespace RedSys

variable {R : ds.RedSys}

/-! ### `Ω` -/

theorem omega_app {k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) (Ks : Fin k → GFExp S') :
    R.Omega T (.app F Ks) = R.symI T F Ks fun j => R.Omega T (Ks j) := by
  rw [Omega, sem_app]
  simp only [FExp.subst_elim0]
  rfl

/-- `Ω_{E[F(K⃗), K⃗]} = Ẽ(F̃(Ω_{K⃗}), Ω_{K⃗})`. -/
theorem omega_cons {n : ℕ} (E : FExp S'.Γ (n + 1)) (X : GFExp S') (Ks : Fin n → GFExp S') :
    R.Omega T (E.subst (Fin.cons X Ks)) =
      R.sem T E (Fin.cons X Ks) (Fin.cons (R.Omega T X) fun p => R.Omega T (Ks p)) := by
  rw [omega_subst]
  congr 1
  funext y
  exact Fin.cases rfl (fun _ => rfl) y

theorem omega_sub_CE (K : GFExp S') : R.Omega T K ⊆ R.CE T K := by
  cases K with
  | var x => exact x.elim0
  | app F Ks =>
    rw [omega_app]
    obtain ⟨i, h⟩ := sym_entry (ds := ds) F
    exact sym_cases (P := fun _ => True) (Q := fun k _ F => ∀ (Ks : Fin k → GFExp S')
      (Cs : Fin k → Set (GExp S')), R.symI T F Ks Cs ⊆ R.CE T (.app F Ks))
      (fun i _ => symI_sub_CE i) ⟨i, h, trivial⟩ Ks _

/-- `I[T]` is computable when `T` is a terminal object. -/
theorem id_mem_omega (hT : ds.IsTerminal T) : AExp.id T ∈ R.Omega T T := by
  obtain ⟨i, Ps, hr, hm, rfl⟩ := hT
  rw [omega_app, symI_right hr]
  refine SetFix.le_gfp (S := {AExp.id (.app (ds.entry i).sym Ps)}) ?_ rfl
  intro c hc
  rw [show c = _ from hc]
  exact ⟨⟨R.can_id _, .id _⟩, fun j => (Fin.cast hm j).elim0⟩

section

variable (hC : ds.Computable) (hgood : ∀ i, R.GoodAt T i)
include hC hgood

omit hC in
private theorem hprev (i : Fin ds.length) (j : Fin (ds.entry i).D.m) :
    R.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
      R.AllGood T (S'.facPremCod (ds.entry i).fac j) :=
  ⟨allGood_of hgood _, allGood_of hgood _⟩

/-! ### Lemmas 4.3.10–4.3.15 -/

/-- Hagino, Lemma 4.3.12: the natural transformations of left objects are calculable. -/
theorem calc_nt_left {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (j : Fin (ds.entry i).D.m) (Ks : Fin (ds.entry i).D.n → GFExp S') :
    R.Calc T (.nt ((ds.entry i).nt j) Ks)
      (R.Omega T ((S'.facPremDom (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks)))
      (R.Omega T ((S'.facPremCod (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks))) := by
  intro c hc
  have hcCE := omega_sub_CE _ hc
  rw [omega_cons, omega_app] at hc
  have hcod := facPremCod_var (hC.leftComputable i hl j)
  refine ⟨_, R.red_lnat T hl j Ks c, ?_⟩
  rw [hcod]
  show _ ∈ R.Omega T (.app (ds.entry i).sym Ks)
  rw [omega_app]
  refine lfp_left_sub (hprev hgood i) (hl := hl) Ks _ ⟨⟨R.can_lnat hl j Ks hcCE.1, ?_⟩, j, c, rfl, hc⟩
  have := HasType.comp (nt_hasType i j Ks) hcCE.2
  rwa [hcod] at this

/-- Hagino, Lemma 4.3.13: the natural transformations of right objects are calculable. -/
theorem calc_nt_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (j : Fin (ds.entry i).D.m) (Ks : Fin (ds.entry i).D.n → GFExp S') :
    R.Calc T (.nt ((ds.entry i).nt j) Ks)
      (R.Omega T ((S'.facPremDom (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks)))
      (R.Omega T ((S'.facPremCod (ds.entry i).fac j).subst
        (Fin.cons (.app (ds.entry i).sym Ks) Ks))) := by
  intro c hc
  rw [omega_cons, omega_app] at hc
  have hRC : (S'.facPremDom (ds.entry i).fac j).Productive ds.productive 0 := by
    have h := computable_entry ds _ hC i
    unfold Decl.Computable at h
    rw [hr] at h
    exact (productive_facPremDom i j 0).2 (h j)
  obtain ⟨s, hs, hc'⟩ := sem_decomp _ (allGood_of hgood _) hRC _ _ c hc
  rw [Fin.update_cons_zero] at hc'
  obtain ⟨c'', r, hc''⟩ := (gfp_right_sub (hprev hgood i) (hr := hr) Ks _ hs).2 j c hc'
  refine ⟨c'', r, ?_⟩
  rwa [omega_cons, omega_app]

/-- Hagino, Lemma 4.3.14: `ψL(e⃗)` is calculable when the `eⱼ` are. -/
theorem calc_fac_left {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, R.Calc T (es j) (R.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (R.Omega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    R.Calc T (.fac (ds.entry i).fac Ks es)
      (R.Omega T (.app (ds.entry i).sym fun p => Ks p.succ)) (R.Omega T (Ks 0)) := by
  have hprev := hprev hgood i
  set Ψ := AExp.fac (ds.entry i).fac Ks es with hΨdef
  have hΨ : HasType (Ctx.empty S' 0) Ψ (.app (ds.entry i).sym fun p => Ks p.succ) (Ks 0) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ Ks es hes
    rwa [facDom_entry_left hl, facCod_entry_left hl] at this
  have hKs : (Fin.cons (Ks 0) fun p => Ks p.succ) = Ks := Fin.cons_self_tail Ks
  set ΩK : Fin (ds.entry i).D.n → Set (GExp S') := fun p => R.Omega T (Ks p.succ)
  let P : Set (GExp S') := {d | d ∈ R.symI T (ds.entry i).sym (fun p => Ks p.succ) ΩK ∧
    ∃ d', R.red T Ψ d d' ∧ d' ∈ R.Omega T (Ks 0)}
  have hP : R.leftStep T i (fun p => Ks p.succ) ΩK P ⊆ P := by
    rintro d ⟨hce, j, c₂, rfl, hc₂⟩
    refine ⟨lfp_left_sub hprev (hl := hl) _ _
      (leftStep_mono hprev _ _ (fun d (hd : d ∈ P) => hd.1) ⟨hce, j, c₂, rfl, hc₂⟩), ?_⟩
    obtain ⟨c₃, r₃, hc₃⟩ := mapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
      (K := Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ)
      (L := Fin.cons (Ks 0) fun p => Ks p.succ)
      (Cs := Fin.cons P ΩK) (Cs' := Fin.cons (R.Omega T (Ks 0)) ΩK)
      (es := Fin.cons Ψ fun p => .id (Ks p.succ)) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
        rcases varity_facPremDom_zero i j with hv | hv
        · exact .inr (.inr ⟨.inl hv, by rw [hv]; exact hΨ⟩)
        · exact .inl hv)
      (fun x => by
        refine Fin.cases ?_ (fun p => ArgCalc.id_self _ _ _) x
        rcases varity_facPremDom_zero i j with hv | hv <;>
          simp only [Fin.cons_zero, hv, Var.pos_mul]
        · exact fun d hd => hd.2
        · trivial) c₂ hc₂
    have hc₃' : c₃ ∈ R.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks) := by
      rw [← hKs, omega_cons]; exact hc₃
    obtain ⟨c₄, r₄, hc₄⟩ := hcalc j c₃ hc₃'
    refine ⟨c₄, R.red_lfact hl (R.red_comp r₃ r₄), ?_⟩
    rwa [facPremCod_var (hC.leftComputable i hl j)] at hc₄
  intro d hd
  rw [omega_app, symI_left hl] at hd
  obtain ⟨-, d', r, hd'⟩ := SetFix.lfp_le hP hd
  exact ⟨d', r, hd'⟩

/-! ### Thm 4.3.16 -/

/-- Hagino, Thm 4.3.16: every expression `e : A → B` is calculable with respect to
`Ω_A → Ω_B`, provided the factorizers of right objects are (Lemma 4.3.15). -/
theorem calc_of_hasType_of
    (hfacR : ∀ {i : Fin ds.length}, (ds.entry i).D.side = .right →
      ∀ (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S'),
      (∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
        ((S'.facPremCod (ds.entry i).fac j).subst Ks)) →
      (∀ j, R.Calc T (es j) (R.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
        (R.Omega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) →
      R.Calc T (.fac (ds.entry i).fac Ks es) (R.Omega T (Ks 0))
        (R.Omega T (.app (ds.entry i).sym fun p => Ks p.succ)))
    {e : GExp S'} {A B : GFExp S'} (h : HasType (Ctx.empty S' 0) e A B) :
    R.Calc T e (R.Omega T A) (R.Omega T B) := by
  induction h with
  | id K => exact Calc.id K _
  | comp _ _ ih₁ ih₂ => exact ih₂.comp ih₁
  | @nt k α Ks =>
    obtain ⟨i, j, hσ⟩ := nt_entry (ds := ds) α
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp hσ
    cases eq_of_heq h
    rw [ntDom_eq, ntCod_eq]
    rcases hs : (ds.entry i).D.side
    · exact calc_nt_left hC hgood hs j Ks
    · exact calc_nt_right hC hgood hs j Ks
  | @fac k m ψ Ks es hes ih =>
    obtain ⟨i, hσ⟩ := fac_entry (ds := ds) ψ
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp hσ
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp (eq_of_heq h)
    cases eq_of_heq h
    rcases hs : (ds.entry i).D.side
    · rw [facDom_entry_left hs, facCod_entry_left hs]
      exact calc_fac_left hC hgood hs Ks es hes ih
    · rw [facDom_entry hs, facCod_entry ds hs]
      exact hfacR hs Ks es hes ih
  | @fn k v F es Ks Ls hes hfix ih =>
    have hF : R.GoodSym T F :=
      let ⟨i, h⟩ := sym_entry (ds := ds) F
      ⟨i, h, hgood i⟩
    rw [omega_app, omega_app]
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
      exact ⟨rfl, Calc.id _ _⟩
  | var f => exact f.elim

end

end RedSys

open RedSys

section

variable (hC : ds.Computable) (hT : ds.IsTerminal T)
include hC hT

private theorem lazy_hprev (i : Fin ds.length) (j : Fin (ds.entry i).D.m) :
    ds.lazy.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
      ds.lazy.AllGood T (S'.facPremCod (ds.entry i).fac j) :=
  ⟨allGood hC hT _, allGood hC hT _⟩

/-- Hagino, Lemma 4.3.15: `ψR(e⃗)` is calculable when the `eⱼ` are. -/
theorem calc_fac_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (hes : ∀ j, HasType (Ctx.empty S' 0) (es j) ((S'.facPremDom (ds.entry i).fac j).subst Ks)
      ((S'.facPremCod (ds.entry i).fac j).subst Ks))
    (hcalc : ∀ j, ds.lazy.Calc T (es j) (ds.lazy.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks))
      (ds.lazy.Omega T ((S'.facPremCod (ds.entry i).fac j).subst Ks))) :
    ds.lazy.Calc T (.fac (ds.entry i).fac Ks es) (ds.lazy.Omega T (Ks 0))
      (ds.lazy.Omega T (.app (ds.entry i).sym fun p => Ks p.succ)) := by
  have hprev := lazy_hprev hC hT i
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
  set ΩK : Fin (ds.entry i).D.n → Set (GExp S') := fun p => ds.lazy.Omega T (Ks p.succ)
  let X : Set (GExp S') := {d | ∃ c ∈ ds.lazy.Omega T (Ks 0), d = .comp Ψ c}
  have hX : X ⊆ ds.lazy.rightStep T i (fun p => Ks p.succ) ΩK X := by
    rintro d ⟨c, hc, rfl⟩
    have hcCE := omega_sub_CE _ hc
    refine ⟨⟨.fac ⟨i, hr, rfl⟩ hcCE.1, .comp hΨ hcCE.2⟩, fun j c₀ hc₀ => ?_⟩
    obtain ⟨c₁, hD, hc₁⟩ := destGood _ (hprev j).1 (hRC j) i hr Ks es c
      (Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ) (Fin.cons ∅ ΩK)
      rfl c₀ (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    have hc₁' : c₁ ∈ ds.lazy.Omega T ((S'.facPremDom (ds.entry i).fac j).subst Ks) := by
      rw [← hKs, omega_cons]
      exact sem_cons_mono _ (hprev j).1 (varity_facPremDom_zero i j) _ _
        (Set.singleton_subset_iff.2 hc) hc₁
    obtain ⟨c₂, r₂, hc₂⟩ := hcalc j c₁ hc₁'
    rw [← hKs, omega_cons] at hc₂
    obtain ⟨c₃, r₃, hc₃⟩ := mapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
      (K := Fin.cons (Ks 0) fun p => Ks p.succ)
      (L := Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ)
      (Cs := Fin.cons (ds.lazy.Omega T (Ks 0)) ΩK) (Cs' := Fin.cons X ΩK)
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
        · exact fun c' hc' => ⟨_, .rfact hr _ _ c', c', hc', rfl⟩
        · trivial) c₂ hc₂
    exact ⟨c₃, .rnat hr hD (.comp r₂ r₃), hc₃⟩
  intro c hc
  refine ⟨_, .rfact hr _ _ c, ?_⟩
  rw [omega_app, symI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, rfl⟩

/-! ### Thm 4.3.16 -/

/-- Hagino, Thm 4.3.16: every expression `e : A → B` is calculable with respect to
`Ω_A → Ω_B`. -/
theorem calc_of_hasType {e : GExp S'} {A B : GFExp S'} (h : HasType (Ctx.empty S' 0) e A B) :
    ds.lazy.Calc T e (ds.lazy.Omega T A) (ds.lazy.Omega T B) :=
  calc_of_hasType_of hC (goodAt hC hT) (calc_fac_right hC hT) h

/-! ### Cor 4.3.17, Thm 4.3.2 and Cor 4.3.3 -/

/-- Hagino, Cor 4.3.17: every canonical element is computable. -/
theorem canonical_mem_omega {c : GExp S'} {K : GFExp S'} (hc : ds.IsCanonicalElement T c K) :
    c ∈ ds.lazy.Omega T K := by
  obtain ⟨c', r, hc'⟩ := calc_of_hasType hC hT hc.2 _ (id_mem_omega hT)
  rwa [Red.det r (canonical_red_id hc.1 hc.2)] at hc'

/-- Hagino, Thm 4.3.2 (Normalization Theorem): for a canonical element `c` and an expression `e`
such that `e ∘ c` is an element of `K`, there is a canonical element `c'` of `K` with
`⟨e, c⟩ ⇒ c'`. -/
theorem normalization {e c : GExp S'} {K : GFExp S'} (hc : ds.Canonical c)
    (ht : (AExp.comp e c).IsElement T K) :
    ∃ c', ds.Red T e c c' ∧ ds.IsCanonicalElement T c' K := by
  obtain ⟨he, hcT⟩ := HasType.comp_inv ht
  obtain ⟨c', r, -⟩ := calc_of_hasType hC hT he c (canonical_mem_omega hC hT ⟨hc, hcT⟩)
  exact ⟨c', r, (Red.sound hC r hc ht).1⟩

/-- Hagino, Cor 4.3.3: every element `e` of `K` equals a canonical element of `K` in the free
category of the theory of the sequence (hence in every model). -/
theorem exists_canonical {e : GExp S'} {K : GFExp S'} (he : e.IsElement T K) :
    ∃ c, ds.IsCanonicalElement T c K ∧ Rel ds.theory T K e c := by
  have ht : (AExp.comp e (.id T)).IsElement T K := .comp he (.id T)
  obtain ⟨c, r, hc⟩ := normalization hC hT (.id T) ht
  refine ⟨c, hc, ?_⟩
  exact ((Eqv.comp_id he).symm.trans (Red.sound hC r (.id T) ht).2.eqv).rel he

end

end DeclSeq

end CPL
