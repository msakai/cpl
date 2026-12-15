module

public import CPL.Prog.FNormExp
public import CPL.Prog.NormEntry

/-!
# `F̃` for the declared functor of an entry, for FULL: monotonicity and Prop 4.3.9

The statements of CPL/Prog/NormEntry.lean, for FULL reductions and unconditioned canonical
elements. For a left object and a right object that is not unconditioned the proofs are those of
LAZY. For an unconditioned right object `R`, FULL-C-FACT evaluates `⟨ψR(e⃗), p⟩` to
`ψR(e⃗') ∘ I`, where `e'ⱼ` is the result of `⟨eⱼ, p⟩` when `E_{R,j}` is `R` and
`eⱼ ∘ E_{R,j}[p/R]` otherwise. The second kind evaluates `p` again on `I`, which gives `p` back
(`DeclSeq.ucan_fred_id`).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

theorem fsem_cons_mono {n : ℕ} (E : FExp S'.Γ (n + 1)) (hE : ds.FAllGood T E)
    (h0 : E.varity 0 = .pos ∨ E.varity 0 = .free) (Ks : Fin (n + 1) → GFExp S')
    (Cs : Fin n → Set (GExp S')) {X Y : Set (GExp S')} (hXY : X ⊆ Y) :
    ds.fsem T E Ks (Fin.cons X Cs) ⊆ ds.fsem T E Ks (Fin.cons Y Cs) := by
  refine fsem_varRel E hE .pos Ks fun x => ?_
  refine Fin.cases ?_ (fun p => ?_) x
  · simp only [Fin.cons_zero, Var.pos_mul]
    rcases h0 with h | h <;> rw [h]
    exacts [hXY, trivial]
  · simp only [Fin.cons_succ]
    exact VarRel.refl _ _

section

variable {i : Fin ds.length}
  (hprev : ∀ j, ds.FAllGood T (S'.facPremDom (ds.entry i).fac j) ∧
    ds.FAllGood T (S'.facPremCod (ds.entry i).fac j))
include hprev

theorem fleftStep_mono (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) : Monotone (ds.fleftStep T i Ks Cs) :=
  fun _ _ hXY _ ⟨hce, j, c₂, hc, hc₂⟩ =>
    ⟨hce, j, c₂, hc, fsem_cons_mono _ (hprev j).1 (varity_facPremDom_zero i j) _ _ hXY hc₂⟩

theorem frightStep_mono (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) : Monotone (ds.frightStep T i Ks Cs) :=
  fun _ _ hXY _ ⟨hce, h⟩ => ⟨hce, fun j c₀ hc₀ =>
    let ⟨c'', r, hc''⟩ := h j c₀ hc₀
    ⟨c'', r, fsem_cons_mono _ (hprev j).2 (varity_facPremCod_zero i j) _ _ hXY hc''⟩⟩

theorem flfp_left_sub {hl : (ds.entry i).D.side = .left} (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    ds.fleftStep T i Ks Cs (ds.fsymI T (ds.entry i).sym Ks Cs) ⊆
      ds.fsymI T (ds.entry i).sym Ks Cs := by
  rw [fsymI_left hl]
  exact SetFix.map_lfp_le (fleftStep_mono hprev Ks Cs)

theorem fgfp_right_sub {hr : (ds.entry i).D.side = .right} (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    ds.fsymI T (ds.entry i).sym Ks Cs ⊆
      ds.frightStep T i Ks Cs (ds.fsymI T (ds.entry i).sym Ks Cs) := by
  rw [fsymI_right hr]
  exact SetFix.gfp_le_map (frightStep_mono hprev Ks Cs)

/-! ### Monotonicity of `F̃` -/

theorem fmonoAt : ds.FMonoAt T i := by
  intro Ks Cs Cs' h
  have hpar : ∀ (u : Var) (E : FExp S'.Γ ((ds.entry i).D.n + 1)) (X : Set (GExp S')),
      (∀ p, VarRel (u * E.varity p.succ) (Cs p) (Cs' p)) →
      ∀ x, VarRel (u * E.varity x)
        ((Fin.cons X Cs : Fin ((ds.entry i).D.n + 1) → Set (GExp S')) x)
        ((Fin.cons X Cs' : Fin ((ds.entry i).D.n + 1) → Set (GExp S')) x) := fun u E X hp x => by
    refine Fin.cases ?_ (fun p => ?_) x
    · exact VarRel.refl _ _
    · simp only [Fin.cons_succ]; exact hp p
  rcases hs : (ds.entry i).D.side
  · rw [fsymI_left hs, fsymI_left hs]
    refine SetFix.lfp_mono fun X c ⟨hce, j, c₂, hc, hc₂⟩ => ⟨hce, j, c₂, hc, ?_⟩
    refine fsem_varRel _ (hprev j).1 .pos _ (hpar .pos _ X fun p => ?_) hc₂
    rw [Var.pos_mul]
    exact (h p).mono ((varity_le_extVar i j p).1 hs)
  · rw [fsymI_right hs, fsymI_right hs]
    refine SetFix.gfp_mono fun X c ⟨hce, hall⟩ => ⟨hce, fun j c₀ hc₀ => ?_⟩
    have hdom := fsem_varRel _ (hprev j).1 .neg (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (hpar .neg _ {c} fun p => (h p).mono ((varity_le_extVar i j p).2 hs).1)
    obtain ⟨c'', r, hc''⟩ := hall j c₀ (hdom hc₀)
    refine ⟨c'', r, fsem_varRel _ (hprev j).2 .pos _ (hpar .pos _ X fun p => ?_) hc''⟩
    rw [Var.pos_mul]
    exact (h p).mono ((varity_le_extVar i j p).2 hs).2

/-! ### Prop 4.3.9 -/

theorem ffunctAt_left (hC : ds.Computable) (hl : (ds.entry i).D.side = .left) :
    ds.FFunctAt T i := by
  intro es As Bs Cs Cs' ht hcalc
  have hΓ := ds.noFree CSig.empty_noFree
  have hexp := fnExpand_left hl ht
  have hΨ := fnExpand_hasType ht
  rw [hexp] at hΨ
  set Ψ := AExp.fac (ds.entry i).fac (Fin.cons (.app (ds.entry i).sym Bs) As) fun k =>
    .comp ((S'.facPremCod (ds.entry i).fac k).mapE
        (Fin.cons (.app (ds.entry i).sym Bs) As) (Fin.cons (.id (.app (ds.entry i).sym Bs)) es))
      (.comp (.nt ((ds.entry i).nt k) Bs) ((S'.facPremDom (ds.entry i).fac k).mapE
        (Fin.cons (.app (ds.entry i).sym Bs) As)
        (Fin.cons (.id (.app (ds.entry i).sym Bs)) es))) with hΨdef
  have hLC := hC.leftComputable
  -- the elements on which `Ψ` reduces into `L̃(B⃗, C⃗')`
  let P : Set (GExp S') := {d | d ∈ ds.fsymI T (ds.entry i).sym As Cs ∧
    ∃ d', ds.FRed T Ψ d d' ∧ d' ∈ ds.fsymI T (ds.entry i).sym Bs Cs'}
  have hP : ds.fleftStep T i As Cs P ⊆ P := by
    rintro d ⟨hce, j, c₂, rfl, hc₂⟩
    refine ⟨flfp_left_sub hprev (hl := hl) As Cs
      (fleftStep_mono hprev As Cs (fun d (hd : d ∈ P) => hd.1) ⟨hce, j, c₂, rfl, hc₂⟩), ?_⟩
    -- `E_j[Ψ/L]`
    obtain ⟨c₃, r₃, hc₃⟩ := fmapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
      (K := Fin.cons (.app (ds.entry i).sym As) As)
      (L := Fin.cons (.app (ds.entry i).sym Bs) As)
      (Cs := Fin.cons P Cs) (Cs' := Fin.cons (ds.fsymI T (ds.entry i).sym Bs Cs') Cs)
      (es := Fin.cons Ψ fun p => .id (As p)) (u := .pos) (.inl rfl)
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
    -- `E_j[I/L, e⃗/X⃗]`
    obtain ⟨c₄, r₄, hc₄⟩ := fmapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
      (K := Fin.cons (.app (ds.entry i).sym Bs) As)
      (L := Fin.cons (.app (ds.entry i).sym Bs) Bs)
      (Cs := Fin.cons (ds.fsymI T (ds.entry i).sym Bs Cs') Cs)
      (Cs' := Fin.cons (ds.fsymI T (ds.entry i).sym Bs Cs') Cs')
      (es := Fin.cons (.id (.app (ds.entry i).sym Bs)) es) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases (FExp.ArgOK.id _ _ _) (fun p => ?_) x
        have := (fn_argOK hΓ ht p).step (v := .pos) (w' := (S'.facPremDom (ds.entry i).fac j).varity
          p.succ) (.inl rfl) (by rw [Var.pos_mul]; exact (varity_le_extVar i j p).1 hl)
        simpa using this)
      (fun x => by
        refine Fin.cases (FArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ, Var.pos_mul]
        exact (hcalc p).mono ((varity_le_extVar i j p).1 hl)) c₃ hc₃
    -- `α_j[B⃗]` and `E_j' = L`
    have hcod : (S'.facPremCod (ds.entry i).fac j).mapE (Fin.cons (.app (ds.entry i).sym Bs) As)
        (Fin.cons (.id (.app (ds.entry i).sym Bs)) es) = .id (.app (ds.entry i).sym Bs) := by
      rw [facPremCod_var (hLC i hl j)]; rfl
    have hred : ds.FRed T Ψ (.comp (.nt ((ds.entry i).nt j) As) c₂)
        (.comp (.nt ((ds.entry i).nt j) Bs) c₄) := by
      refine .lfact hl (.comp r₃ (.comp (.comp r₄ (.lnat hl j Bs c₄)) ?_))
      rw [hcod]; exact .ident _ _
    refine ⟨_, hred, flfp_left_sub hprev (hl := hl) Bs Cs' ⟨?_, j, c₄, rfl, hc₄⟩⟩
    have := FRed.sound hC hred hce.1 (.comp hΨ hce.2)
    exact ⟨this.1, this.2.1⟩
  intro d hd
  rw [fsymI_left hl] at hd
  obtain ⟨-, d', r, hd'⟩ := SetFix.lfp_le hP hd
  exact ⟨d', .fn (hexp ▸ r), hd'⟩

/-- Prop 4.3.9 for a right object that is not unconditioned: as for LAZY. -/
theorem ffunctAt_right_nu (hC : ds.Computable) (hr : (ds.entry i).D.side = .right)
    (hnu : ¬ ds.IsUncond i) : ds.FFunctAt T i := by
  intro es As Bs Cs Cs' ht hcalc
  have hΓ := ds.noFree CSig.empty_noFree
  have hexp := fnExpand_right hr ht
  have hΨ := fnExpand_hasType ht
  rw [hexp] at hΨ
  set args : Fin (ds.entry i).D.m → GExp S' := fun k =>
    .comp ((S'.facPremCod (ds.entry i).fac k).mapE
        (Fin.cons (.app (ds.entry i).sym As) As) (Fin.cons (.id (.app (ds.entry i).sym As)) es))
      (.comp (.nt ((ds.entry i).nt k) As) ((S'.facPremDom (ds.entry i).fac k).mapE
        (Fin.cons (.app (ds.entry i).sym As) As)
        (Fin.cons (.id (.app (ds.entry i).sym As)) es))) with hargs
  set Ψ := AExp.fac (ds.entry i).fac (Fin.cons (.app (ds.entry i).sym As) Bs) args with hΨdef
  have hRC : ∀ j, (S'.facPremDom (ds.entry i).fac j).Productive ds.productive 0 := fun j => by
    have h := computable_entry ds _ hC i
    unfold Decl.Computable at h
    rw [hr] at h
    exact (productive_facPremDom i j 0).2 (h j)
  -- the images `Ψ ∘ c` of the elements of `R̃(A⃗, C⃗)`
  set RA := ds.fsymI T (ds.entry i).sym As Cs with hRA
  let X : Set (GExp S') := {d | ∃ c ∈ RA, d = .comp Ψ c}
  have hX : X ⊆ ds.frightStep T i Bs Cs' X := by
    rintro d ⟨c, hc, rfl⟩
    have hcCE := fsymI_sub_UCE i As Cs hc
    refine ⟨⟨.rfac hr hnu _ _ hcCE.1, .comp hΨ hcCE.2⟩, fun j c₀ hc₀ => ?_⟩
    -- `⟨c₀, E_j, R⟩ ⇝ ⟨Ψ, c₁⟩`
    obtain ⟨c₁, hD, hc₁⟩ := fdestGood _ (hprev j).1 (hRC j) i hr
      (Fin.cons (.app (ds.entry i).sym As) Bs) args c
      (Fin.cons (.app (ds.entry i).sym Bs) Bs) (Fin.cons ∅ Cs') rfl c₀
      (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero, Fin.cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    -- `E_j[I/R, e⃗/X⃗]`
    obtain ⟨c₂, r₂, hc₂⟩ := fmapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
      (K := Fin.cons (.app (ds.entry i).sym As) As)
      (L := Fin.cons (.app (ds.entry i).sym As) Bs)
      (Cs := Fin.cons {c} Cs) (Cs' := Fin.cons {c} Cs')
      (es := Fin.cons (.id (.app (ds.entry i).sym As)) es) (u := .neg) (.inr rfl)
      (fun x => by
        refine Fin.cases (FExp.ArgOK.id _ _ _) (fun p => ?_) x
        have := (fn_argOK hΓ ht p).step (v := .neg)
          (w' := (S'.facPremDom (ds.entry i).fac j).varity p.succ) (.inr rfl)
          ((varity_le_extVar i j p).2 hr).1
        simpa using this)
      (fun x => by
        refine Fin.cases (FArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ]
        exact (hcalc p).mono ((varity_le_extVar i j p).2 hr).1) c₁ hc₁
    -- `α_j[A⃗]`, from `c ∈ R̃(A⃗, C⃗)`
    obtain ⟨c₃, r₃, hc₃⟩ := (fgfp_right_sub hprev (hr := hr) As Cs hc).2 j c₂ hc₂
    -- `E'_j[I/R, e⃗/X⃗]`
    obtain ⟨c₄, r₄, hc₄⟩ := fmapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
      (K := Fin.cons (.app (ds.entry i).sym As) As)
      (L := Fin.cons (.app (ds.entry i).sym As) Bs)
      (Cs := Fin.cons RA Cs) (Cs' := Fin.cons RA Cs')
      (es := Fin.cons (.id (.app (ds.entry i).sym As)) es) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases (FExp.ArgOK.id _ _ _) (fun p => ?_) x
        have := (fn_argOK hΓ ht p).step (v := .pos)
          (w' := (S'.facPremCod (ds.entry i).fac j).varity p.succ) (.inl rfl)
          (by rw [Var.pos_mul]; exact ((varity_le_extVar i j p).2 hr).2)
        simpa using this)
      (fun x => by
        refine Fin.cases (FArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ, Var.pos_mul]
        exact (hcalc p).mono ((varity_le_extVar i j p).2 hr).2) c₃ hc₃
    -- `E'_j[Ψ/R]`
    obtain ⟨c₅, r₅, hc₅⟩ := fmapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
      (K := Fin.cons (.app (ds.entry i).sym As) Bs)
      (L := Fin.cons (.app (ds.entry i).sym Bs) Bs)
      (Cs := Fin.cons RA Cs') (Cs' := Fin.cons X Cs')
      (es := Fin.cons Ψ fun p => .id (Bs p)) (u := .pos) (.inl rfl)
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
        · trivial) c₄ hc₄
    exact ⟨c₅, .rnat hr hD (.comp (.comp (.comp r₂ r₃) r₄) r₅), hc₅⟩
  intro c hc
  refine ⟨_, .fn (by rw [hexp]; exact .rfact hr hnu _ _ c), ?_⟩
  rw [fsymI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, rfl⟩

/-- Prop 4.3.9 for an unconditioned right object: FULL-C-FACT. -/
theorem ffunctAt_right_u (hC : ds.Computable) (hu : ds.IsUncond i) : ds.FFunctAt T i := by
  have hr := hu.1
  intro es As Bs Cs Cs' ht hcalc
  have hΓ := ds.noFree CSig.empty_noFree
  have hexp := fnExpand_right hr ht
  have hΨ := fnExpand_hasType ht
  rw [hexp] at hΨ
  set args : Fin (ds.entry i).D.m → GExp S' := fun k =>
    .comp ((S'.facPremCod (ds.entry i).fac k).mapE
        (Fin.cons (.app (ds.entry i).sym As) As) (Fin.cons (.id (.app (ds.entry i).sym As)) es))
      (.comp (.nt ((ds.entry i).nt k) As) ((S'.facPremDom (ds.entry i).fac k).mapE
        (Fin.cons (.app (ds.entry i).sym As) As)
        (Fin.cons (.id (.app (ds.entry i).sym As)) es))) with hargs
  set Ψ := AExp.fac (ds.entry i).fac (Fin.cons (.app (ds.entry i).sym As) Bs) args with hΨdef
  have hRC : ∀ j, (S'.facPremDom (ds.entry i).fac j).Productive ds.productive 0 := fun j => by
    have h := computable_entry ds _ hC i
    unfold Decl.Computable at h
    rw [hr] at h
    exact (productive_facPremDom i j 0).2 (h j)
  have hU := hu.facPremCod
  set RA := ds.fsymI T (ds.entry i).sym As Cs with hRA
  -- `⟨eₖ, c₂⟩` for the arguments `eₖ = E'_k[I/R, e⃗/X⃗] ∘ αₖ ∘ E_k[I/R, e⃗/X⃗]` of `Ψ`
  have hargsCalc : ∀ c ∈ RA, ∀ k, ∀ c₂ ∈ ds.fsem T (S'.facPremDom (ds.entry i).fac k)
      (Fin.cons (.app (ds.entry i).sym As) Bs) (Fin.cons {c} Cs'),
      ∃ c₄, ds.FRed T (args k) c₂ c₄ ∧ c₄ ∈ ds.fsem T (S'.facPremCod (ds.entry i).fac k)
        (Fin.cons (.app (ds.entry i).sym As) Bs) (Fin.cons RA Cs') := by
    intro c hc j c₁ hc₁
    -- `E_j[I/R, e⃗/X⃗]`
    obtain ⟨c₂, r₂, hc₂⟩ := fmapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
      (K := Fin.cons (.app (ds.entry i).sym As) As)
      (L := Fin.cons (.app (ds.entry i).sym As) Bs)
      (Cs := Fin.cons {c} Cs) (Cs' := Fin.cons {c} Cs')
      (es := Fin.cons (.id (.app (ds.entry i).sym As)) es) (u := .neg) (.inr rfl)
      (fun x => by
        refine Fin.cases (FExp.ArgOK.id _ _ _) (fun p => ?_) x
        have := (fn_argOK hΓ ht p).step (v := .neg)
          (w' := (S'.facPremDom (ds.entry i).fac j).varity p.succ) (.inr rfl)
          ((varity_le_extVar i j p).2 hr).1
        simpa using this)
      (fun x => by
        refine Fin.cases (FArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ]
        exact (hcalc p).mono ((varity_le_extVar i j p).2 hr).1) c₁ hc₁
    -- `α_j[A⃗]`, from `c ∈ R̃(A⃗, C⃗)`
    obtain ⟨c₃, r₃, hc₃⟩ := (fgfp_right_sub hprev (hr := hr) As Cs hc).2 j c₂ hc₂
    -- `E'_j[I/R, e⃗/X⃗]`
    obtain ⟨c₄, r₄, hc₄⟩ := fmapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
      (K := Fin.cons (.app (ds.entry i).sym As) As)
      (L := Fin.cons (.app (ds.entry i).sym As) Bs)
      (Cs := Fin.cons RA Cs) (Cs' := Fin.cons RA Cs')
      (es := Fin.cons (.id (.app (ds.entry i).sym As)) es) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases (FExp.ArgOK.id _ _ _) (fun p => ?_) x
        have := (fn_argOK hΓ ht p).step (v := .pos)
          (w' := (S'.facPremCod (ds.entry i).fac j).varity p.succ) (.inl rfl)
          (by rw [Var.pos_mul]; exact ((varity_le_extVar i j p).2 hr).2)
        simpa using this)
      (fun x => by
        refine Fin.cases (FArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ, Var.pos_mul]
        exact (hcalc p).mono ((varity_le_extVar i j p).2 hr).2) c₃ hc₃
    exact ⟨c₄, .comp (.comp r₂ r₃) r₄, hc₄⟩
  -- `⟨Ψ, c⟩ ⇒⇒ ψR(e⃗') ∘ I` for `c ∈ R̃(A⃗, C⃗)`
  have hres : ∀ c ∈ RA, ∃ d, ds.FRed T Ψ c d := by
    intro c hc
    have hex : ∀ k, (S'.facPremDom (ds.entry i).fac k).IsVar 0 →
        ∃ c₄, ds.FRed T (args k) c c₄ := fun k hk => by
      obtain ⟨c₄, r, -⟩ := hargsCalc c hc k c (by rw [FExp.isVar_iff.1 hk]; rfl)
      exact ⟨c₄, r⟩
    classical
    refine ⟨_, FRed.cfact hu (es' := fun k => if hk : (S'.facPremDom (ds.entry i).fac k).IsVar 0
      then (hex k hk).choose
      else (ds.entry i).cfactArg T (Fin.cons (.app (ds.entry i).sym As) Bs) args c k)
      (fun k hk => ?_) (fun k hk => ?_)⟩
    · simp only [hk, ↓reduceDIte]
      exact (hex k hk).choose_spec
    · simp only [hk, ↓reduceDIte]
  let X : Set (GExp S') := {d | ∃ c ∈ RA, ds.FRed T Ψ c d}
  have hX : X ⊆ ds.frightStep T i Bs Cs' X := by
    rintro d ⟨c, hc, hred⟩
    have hcCE := fsymI_sub_UCE i As Cs hc
    obtain ⟨hdU, hdT, -⟩ := FRed.sound hC hred hcCE.1 (.comp hΨ hcCE.2)
    refine ⟨⟨hdU, hdT⟩, fun j c₀ hc₀ => ?_⟩
    rcases FRed.fac_inv hred with ⟨-, hnu, -⟩ | ⟨-, es', hs, hs', rfl⟩ | ⟨hl, -⟩
    · exact (hnu hu).elim
    swap
    · rw [hr] at hl; cases hl
    -- `⟨c₀, E_j, R⟩ ⇝⇝ ⟨ψR(e⃗'), c₁⟩`
    obtain ⟨c₁, hD, hc₁⟩ := fdestGood _ (hprev j).1 (hRC j) i hr _ es' (.id T)
      (Fin.cons (.app (ds.entry i).sym Bs) Bs) (Fin.cons ∅ Cs') rfl c₀
      (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero, Fin.cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    -- `⟨e'_j, c₁⟩`
    have hj : ∃ c₄, ds.FRed T (es' j) c₁ c₄ ∧ c₄ ∈ ds.fsem T (S'.facPremCod (ds.entry i).fac j)
        (Fin.cons (.app (ds.entry i).sym As) Bs) (Fin.cons RA Cs') := by
      by_cases hk : (S'.facPremDom (ds.entry i).fac j).IsVar 0
      · -- `E_j = R`: `c₁ = I`, and `e'_j` is the result of `⟨e_j, c⟩`
        have hj0 := FExp.isVar_iff.1 hk
        rw [hj0] at hc₁
        obtain rfl : c₁ = .id T := hc₁
        obtain ⟨c₄, r, hc₄⟩ := hargsCalc c hc j c (by rw [hj0]; rfl)
        have he := FRed.det (hs j hk) r
        have hty := hdT.comp_inv.1.fac_inv' j
        rw [hj0] at hty
        refine ⟨es' j, ucan_fred_id (hdU.cfac_arg hu hk) hty, ?_⟩
        rw [he]; exact hc₄
      · rw [hs' j hk]
        have hcT := hcCE.2
        rcases (ds.entry i).cfactArg_cases T (Fin.cons (.app (ds.entry i).sym As) Bs) args c j
          with ⟨K₀, rfl, he⟩ | he
        · -- `c = I`: `e'_j = e_j`
          rw [he]
          obtain ⟨hK, hT⟩ := HasType.unique (.id K₀) hcT
          have e₁ : T = .app (ds.entry i).sym As := hK.symm.trans hT
          have hc₁' : c₁ ∈ ds.fsem T (S'.facPremDom (ds.entry i).fac j)
              (Fin.cons (.app (ds.entry i).sym As) Bs) (Fin.cons {AExp.id K₀} Cs') := by
            rw [hK, ← e₁]; exact hc₁
          exact hargsCalc _ hc j c₁ hc₁'
        · -- `e'_j = e_j ∘ E_j[c/R]`, and `⟨c, I⟩ ⇒⇒ c`
          rw [he]
          obtain ⟨c₂, r₂, hc₂⟩ := fmapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
            (K := Fin.cons T Bs) (L := Fin.cons (.app (ds.entry i).sym As) Bs)
            (Cs := Fin.cons {(AExp.id T : GExp S')} Cs') (Cs' := Fin.cons {c} Cs')
            (es := Fin.cons c fun p => .id (Bs p)) (u := .pos) (.inl rfl)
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
          obtain ⟨c₄, r₄, hc₄⟩ := hargsCalc c hc j c₂ hc₂
          exact ⟨c₄, .comp r₂ r₄, hc₄⟩
    obtain ⟨c₄, r₄, hc₄⟩ := hj
    -- `E'_j[ψR(e⃗')/R]`, the identity on the parameters
    have hc₄' : c₄ ∈ ds.fsem T (S'.facPremCod (ds.entry i).fac j) (Fin.cons T Bs)
        (Fin.cons RA Cs') := by
      convert hc₄ using 1
      exact fsem_congr _ fun y hy => by
        revert hy
        exact Fin.cases (fun h => (hU j h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
    obtain ⟨c₅, r₅, hc₅⟩ := fmapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
      (K := Fin.cons T Bs) (L := Fin.cons T Bs)
      (Cs := Fin.cons RA Cs') (Cs' := Fin.cons X Cs')
      (es := Fin.cons (.fac (ds.entry i).fac (Fin.cons T Bs) es') fun p => .id (Bs p))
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
  refine ⟨d, .fn (by rw [hexp]; exact hred), ?_⟩
  rw [fsymI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, hred⟩

theorem ffunctAt_right (hC : ds.Computable) (hr : (ds.entry i).D.side = .right) :
    ds.FFunctAt T i := by
  by_cases hu : ds.IsUncond i
  · exact ffunctAt_right_u hprev hC hu
  · exact ffunctAt_right_nu hprev hC hr hu

end

end DeclSeq

end CPL
