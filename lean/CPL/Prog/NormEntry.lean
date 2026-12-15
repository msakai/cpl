module

public import CPL.Prog.NormExp

/-!
# `F̃` for the declared functor of an entry: monotonicity and Prop 4.3.9

For the declared functor `F` of the `i`-th entry, assuming that the symbols of its `Eⱼ`, `Eⱼ'`
(all declared before `F`) have the properties of `DeclSeq.RedSys.GoodAt`:

* `DeclSeq.RedSys.monoAt`: `F̃` is monotonic or anti-monotonic according to the variance of `F`
  (the well-definedness part of Def 4.3.5), for every reduction system;
* Hagino, Prop 4.3.9, `F(e⃗)` maps `F̃(C⃗)` to `F̃(C⃗')`: for a left object for every reduction
  system (`DeclSeq.RedSys.functAt_left`), for a right object for LAZY (`DeclSeq.functAt_right`;
  FULL: CPL/Prog/FNormEntry.lean). The paper proves it by induction on the approximations `L̃_β`,
  `R̃_β`; we use induction on the least fixed point and coinduction on the greatest one.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-! ### Helpers -/

theorem facPremDom_var {i : Fin ds.length} {j : Fin (ds.entry i).D.m}
    (h : ((ds.entry i).D.dom j).IsVar 0) : S'.facPremDom (ds.entry i).fac j = .var 0 := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac]
  rw [FExp.isVar_iff] at h
  show ((((ds.entry i).D.dom j).rename _).rename _) = _
  rw [h]
  rfl

theorem varity_facPremDom_eq (i : Fin ds.length) (j : Fin (ds.entry i).D.m) :
    (S'.facPremDom (ds.entry i).fac j).varity = ((ds.entry i).D.dom j).varity := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac, FExp.varity_rename]
  exact FExp.varity_rename _ _

theorem varity_facPremCod_eq (i : Fin ds.length) (j : Fin (ds.entry i).D.m) :
    (S'.facPremCod (ds.entry i).fac j).varity = ((ds.entry i).D.cod j).varity := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac, FExp.varity_rename]
  exact FExp.varity_rename _ _

/-- The variance of a parameter in `Eⱼ` (`Eⱼ'`), against the variance of the declared functor. -/
theorem varity_le_extVar (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (p : Fin (ds.entry i).D.n) :
    ((ds.entry i).D.side = .left →
      (S'.facPremDom (ds.entry i).fac j).varity p.succ ≤ (ds.entry i).D.extVar p) ∧
    ((ds.entry i).D.side = .right →
      Var.neg * (S'.facPremDom (ds.entry i).fac j).varity p.succ ≤ (ds.entry i).D.extVar p ∧
      (S'.facPremCod (ds.entry i).fac j).varity p.succ ≤ (ds.entry i).D.extVar p) := by
  rw [varity_facPremDom_eq, varity_facPremCod_eq]
  have hext := (ds.entry i).D.var_le_extVar p
  constructor
  · intro hl
    refine le_trans ?_ hext
    simp only [Decl.var, hl]
    rw [Finset.sup_apply]
    have := Finset.le_sup (f := fun k => ((ds.entry i).D.paramVarDom k ⊔
      Decl.negSeq ((ds.entry i).D.paramVarCod k)) p) (Finset.mem_univ j)
    simp only [Pi.sup_apply] at this
    exact le_trans le_sup_left this
  · intro hr
    have := Finset.le_sup (f := fun k => (Decl.negSeq ((ds.entry i).D.paramVarDom k) ⊔
      (ds.entry i).D.paramVarCod k) p) (Finset.mem_univ j)
    simp only [Pi.sup_apply] at this
    have hv : (ds.entry i).D.var p = (Finset.univ.sup fun k =>
        Decl.negSeq ((ds.entry i).D.paramVarDom k) p ⊔ (ds.entry i).D.paramVarCod k p) := by
      simp only [Decl.var, hr]
      rw [Finset.sup_apply]
      rfl
    rw [← hv] at this
    exact ⟨le_trans (le_trans le_sup_left this) hext, le_trans (le_trans le_sup_right this) hext⟩

/-- The arguments of a typed `F(e⃗) : F(K⃗) → F(L⃗)` satisfy `ArgOK`. -/
theorem fn_argOK (hΓ : S'.Γ.NoFree) {k : ℕ} {v : Fin k → Var} {F : S'.Γ.Sym k v}
    {es : Fin k → GExp S'} {Ks Ls : Fin k → GFExp S'}
    (ht : HasType (Ctx.empty S' 0) (.fn F es) (.app F Ks) (.app F Ls)) (p : Fin k) :
    FExp.ArgOK (Ctx.empty S' 0) .pos (v p) (es p) (Ks p) (Ls p) := by
  obtain ⟨Ks', Ls', hes, hfix, hK, hL⟩ := ht.fn_inv'
  injection hK with _ _ _ hK
  injection hL with _ _ _ hL
  subst hK hL
  by_cases hp : v p = .fixed
  · have := hes p
    rw [hfix p hp, hp] at this
    exact .inr (.inl ⟨hp, (HasType.unique (.id _) this).2, hfix p hp⟩)
  · have hv : v p = .pos ∨ v p = .neg := by
      have := hΓ F p
      revert hp this; generalize v p = a; revert a; decide
    exact .inr (.inr ⟨hv, by rw [Var.pos_mul]; exact hes p⟩)

/-- A canonical element `c : T → K` reduces to itself on `I[T]`. -/
theorem canonical_red_id {c : GExp S'} (hc : ds.Canonical c) {K : GFExp S'}
    (ht : HasType (Ctx.empty S' 0) c T K) : ds.Red T c (.id T) c := by
  induction hc generalizing K with
  | id K' =>
    obtain ⟨rfl, -⟩ := HasType.unique (.id K') ht
    exact .ident _ _
  | @nt k α Ks c hα _ ih =>
    obtain ⟨i, j, hl, hσ⟩ := hα
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp hσ
    cases eq_of_heq h
    exact .comp (ih ht.comp_inv.2) (.lnat hl j Ks c)
  | @fac k m ψ Ks es c hψ _ ih =>
    obtain ⟨i, hr, hσ⟩ := hψ
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp hσ
    obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.mp (eq_of_heq h)
    cases eq_of_heq h
    exact .comp (ih ht.comp_inv.2) (.rfact hr Ks es c)

theorem closeAt_cons_zero {n : ℕ} (X : GFExp S') (Ks : Fin n → GFExp S') :
    closeAt (Fin.cons X Ks) 0 = Fin.cons (.var 0) fun p => (Ks p).subst Fin.elim0 := by
  funext x
  refine Fin.cases ?_ (fun p => ?_) x
  · simp [closeAt]
  · simp [closeAt, Fin.succ_ne_zero]

section

variable {i : Fin ds.length}

/-- The expansion of `L(e⃗) : L(K⃗) → L(L⃗)` for a left object `L`, by `LFEQ`. -/
theorem fnExpand_left (hl : (ds.entry i).D.side = .left)
    {es : Fin (ds.entry i).D.n → GExp S'} {Ks Ls : Fin (ds.entry i).D.n → GFExp S'}
    (h : HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) (.app (ds.entry i).sym Ks)
      (.app (ds.entry i).sym Ls)) :
    (ds.entry i).fnExpand es = .fac (ds.entry i).fac (Fin.cons (.app (ds.entry i).sym Ls) Ks)
      fun k => .comp ((S'.facPremCod (ds.entry i).fac k).mapE
          (Fin.cons (.app (ds.entry i).sym Ls) Ks) (Fin.cons (.id (.app (ds.entry i).sym Ls)) es))
        (.comp (.nt ((ds.entry i).nt k) Ls) ((S'.facPremDom (ds.entry i).fac k).mapE
          (Fin.cons (.app (ds.entry i).sym Ls) Ks)
          (Fin.cons (.id (.app (ds.entry i).sym Ls)) es))) := by
  obtain ⟨hA, hB, hArg⟩ := fn_objs h
  simp only [Entry.fnExpand, Entry.fnMap, Entry.fnFacObjs, Entry.fnObjX, Entry.fnParams, hl, hA,
    hB, hArg]

/-- The expansion of a typed `F(e⃗)` is typed. -/
theorem fnExpand_hasType {es : Fin (ds.entry i).D.n → GExp S'} {A B : GFExp S'}
    (h : HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) A B) :
    HasType (Ctx.empty S' 0) ((ds.entry i).fnExpand es) A B := by
  exact ((feq_eqv h).rel h).typed.2

end

namespace RedSys

variable {R : ds.RedSys}

theorem sem_cons_mono {n : ℕ} (E : FExp S'.Γ (n + 1)) (hE : R.AllGood T E)
    (h0 : E.varity 0 = .pos ∨ E.varity 0 = .free) (Ks : Fin (n + 1) → GFExp S')
    (Cs : Fin n → Set (GExp S')) {X Y : Set (GExp S')} (hXY : X ⊆ Y) :
    R.sem T E Ks (Fin.cons X Cs) ⊆ R.sem T E Ks (Fin.cons Y Cs) := by
  refine sem_varRel E hE .pos Ks fun x => ?_
  refine Fin.cases ?_ (fun p => ?_) x
  · simp only [Fin.cons_zero, Var.pos_mul]
    rcases h0 with h | h <;> rw [h]
    exacts [hXY, trivial]
  · simp only [Fin.cons_succ]
    exact VarRel.refl _ _

/-! ### The steps are monotone -/

section

variable {i : Fin ds.length}
  (hprev : ∀ j, R.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
    R.AllGood T (S'.facPremCod (ds.entry i).fac j))
include hprev

theorem leftStep_mono (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) : Monotone (R.leftStep T i Ks Cs) :=
  fun _ _ hXY _ ⟨hce, j, c₂, hc, hc₂⟩ =>
    ⟨hce, j, c₂, hc, sem_cons_mono _ (hprev j).1 (varity_facPremDom_zero i j) _ _ hXY hc₂⟩

theorem rightStep_mono (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) : Monotone (R.rightStep T i Ks Cs) :=
  fun _ _ hXY _ ⟨hce, h⟩ => ⟨hce, fun j c₀ hc₀ =>
    let ⟨c'', r, hc''⟩ := h j c₀ hc₀
    ⟨c'', r, sem_cons_mono _ (hprev j).2 (varity_facPremCod_zero i j) _ _ hXY hc''⟩⟩

theorem lfp_left_sub {hl : (ds.entry i).D.side = .left} (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    R.leftStep T i Ks Cs (R.symI T (ds.entry i).sym Ks Cs) ⊆ R.symI T (ds.entry i).sym Ks Cs := by
  rw [symI_left hl]
  exact SetFix.map_lfp_le (leftStep_mono hprev Ks Cs)

theorem gfp_right_sub {hr : (ds.entry i).D.side = .right} (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    R.symI T (ds.entry i).sym Ks Cs ⊆ R.rightStep T i Ks Cs (R.symI T (ds.entry i).sym Ks Cs) := by
  rw [symI_right hr]
  exact SetFix.gfp_le_map (rightStep_mono hprev Ks Cs)

/-! ### Monotonicity of `F̃` -/

theorem monoAt : R.MonoAt T i := by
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
  · rw [symI_left hs, symI_left hs]
    refine SetFix.lfp_mono fun X c ⟨hce, j, c₂, hc, hc₂⟩ => ⟨hce, j, c₂, hc, ?_⟩
    refine sem_varRel _ (hprev j).1 .pos _ (hpar .pos _ X fun p => ?_) hc₂
    rw [Var.pos_mul]
    exact (h p).mono ((varity_le_extVar i j p).1 hs)
  · rw [symI_right hs, symI_right hs]
    refine SetFix.gfp_mono fun X c ⟨hce, hall⟩ => ⟨hce, fun j c₀ hc₀ => ?_⟩
    have hdom := sem_varRel _ (hprev j).1 .neg (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (hpar .neg _ {c} fun p => (h p).mono ((varity_le_extVar i j p).2 hs).1)
    obtain ⟨c'', r, hc''⟩ := hall j c₀ (hdom hc₀)
    refine ⟨c'', r, sem_varRel _ (hprev j).2 .pos _ (hpar .pos _ X fun p => ?_) hc''⟩
    rw [Var.pos_mul]
    exact (h p).mono ((varity_le_extVar i j p).2 hs).2

/-! ### Prop 4.3.9, left objects -/

theorem functAt_left (hC : ds.Computable) (hl : (ds.entry i).D.side = .left) :
    R.FunctAt T i := by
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
  let P : Set (GExp S') := {d | d ∈ R.symI T (ds.entry i).sym As Cs ∧
    ∃ d', R.red T Ψ d d' ∧ d' ∈ R.symI T (ds.entry i).sym Bs Cs'}
  have hP : R.leftStep T i As Cs P ⊆ P := by
    rintro d ⟨hce, j, c₂, rfl, hc₂⟩
    refine ⟨lfp_left_sub hprev (hl := hl) As Cs
      (leftStep_mono hprev As Cs (fun d (hd : d ∈ P) => hd.1) ⟨hce, j, c₂, rfl, hc₂⟩), ?_⟩
    -- `E_j[Ψ/L]`
    obtain ⟨c₃, r₃, hc₃⟩ := mapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
      (K := Fin.cons (.app (ds.entry i).sym As) As)
      (L := Fin.cons (.app (ds.entry i).sym Bs) As)
      (Cs := Fin.cons P Cs) (Cs' := Fin.cons (R.symI T (ds.entry i).sym Bs Cs') Cs)
      (es := Fin.cons Ψ fun p => .id (As p)) (u := .pos) (.inl rfl)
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
    -- `E_j[I/L, e⃗/X⃗]`
    obtain ⟨c₄, r₄, hc₄⟩ := mapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
      (K := Fin.cons (.app (ds.entry i).sym Bs) As)
      (L := Fin.cons (.app (ds.entry i).sym Bs) Bs)
      (Cs := Fin.cons (R.symI T (ds.entry i).sym Bs Cs') Cs)
      (Cs' := Fin.cons (R.symI T (ds.entry i).sym Bs Cs') Cs')
      (es := Fin.cons (.id (.app (ds.entry i).sym Bs)) es) (u := .pos) (.inl rfl)
      (fun x => by
        refine Fin.cases (FExp.ArgOK.id _ _ _) (fun p => ?_) x
        have := (fn_argOK hΓ ht p).step (v := .pos) (w' := (S'.facPremDom (ds.entry i).fac j).varity
          p.succ) (.inl rfl) (by rw [Var.pos_mul]; exact (varity_le_extVar i j p).1 hl)
        simpa using this)
      (fun x => by
        refine Fin.cases (ArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ, Var.pos_mul]
        exact (hcalc p).mono ((varity_le_extVar i j p).1 hl)) c₃ hc₃
    -- `α_j[B⃗]` and `E_j' = L`
    have hcod : (S'.facPremCod (ds.entry i).fac j).mapE (Fin.cons (.app (ds.entry i).sym Bs) As)
        (Fin.cons (.id (.app (ds.entry i).sym Bs)) es) = .id (.app (ds.entry i).sym Bs) := by
      rw [facPremCod_var (hLC i hl j)]; rfl
    have hred : R.red T Ψ (.comp (.nt ((ds.entry i).nt j) As) c₂)
        (.comp (.nt ((ds.entry i).nt j) Bs) c₄) := by
      refine R.red_lfact hl (R.red_comp r₃ (R.red_comp (R.red_comp r₄ (R.red_lnat T hl j Bs c₄)) ?_))
      rw [hcod]; exact R.red_id T _ _
    refine ⟨_, hred, lfp_left_sub hprev (hl := hl) Bs Cs' ⟨?_, j, c₄, rfl, hc₄⟩⟩
    exact R.sound hC hred hce.1 (.comp hΨ hce.2)
  intro d hd
  rw [symI_left hl] at hd
  obtain ⟨-, d', r, hd'⟩ := SetFix.lfp_le hP hd
  exact ⟨d', R.red_fn (hexp ▸ r), hd'⟩

end

end RedSys

open RedSys

/-! ### Prop 4.3.9, right objects (LAZY) -/

section

variable {i : Fin ds.length}
  (hprev : ∀ j, ds.lazy.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
    ds.lazy.AllGood T (S'.facPremCod (ds.entry i).fac j))
include hprev

theorem functAt_right (hC : ds.Computable) (hr : (ds.entry i).D.side = .right) :
    ds.lazy.FunctAt T i := by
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
  set RA := ds.lazy.symI T (ds.entry i).sym As Cs with hRA
  let X : Set (GExp S') := {d | ∃ c ∈ RA, d = .comp Ψ c}
  have hX : X ⊆ ds.lazy.rightStep T i Bs Cs' X := by
    rintro d ⟨c, hc, rfl⟩
    have hcCE := symI_sub_CE i As Cs hc
    refine ⟨⟨.fac ⟨i, hr, rfl⟩ hcCE.1, .comp hΨ hcCE.2⟩, fun j c₀ hc₀ => ?_⟩
    -- `⟨c₀, E_j, R⟩ ⇝ ⟨Ψ, c₁⟩`
    obtain ⟨c₁, hD, hc₁⟩ := destGood _ (hprev j).1 (hRC j) i hr
      (Fin.cons (.app (ds.entry i).sym As) Bs) args c
      (Fin.cons (.app (ds.entry i).sym Bs) Bs) (Fin.cons ∅ Cs') rfl c₀
      (by rw [Fin.update_cons_zero]; exact hc₀)
    simp only [Fin.update_cons_zero, Fin.cons_zero] at hc₁
    rw [closeAt_cons_zero] at hD
    -- `E_j[I/R, e⃗/X⃗]`
    obtain ⟨c₂, r₂, hc₂⟩ := mapE_calc (S'.facPremDom (ds.entry i).fac j) (hprev j).1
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
        refine Fin.cases (ArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ]
        exact (hcalc p).mono ((varity_le_extVar i j p).2 hr).1) c₁ hc₁
    -- `α_j[A⃗]`, from `c ∈ R̃(A⃗, C⃗)`
    obtain ⟨c₃, r₃, hc₃⟩ := (gfp_right_sub hprev (hr := hr) As Cs hc).2 j c₂ hc₂
    -- `E'_j[I/R, e⃗/X⃗]`
    obtain ⟨c₄, r₄, hc₄⟩ := mapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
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
        refine Fin.cases (ArgCalc.id_self _ _ _) (fun p => ?_) x
        simp only [Fin.cons_succ, Var.pos_mul]
        exact (hcalc p).mono ((varity_le_extVar i j p).2 hr).2) c₃ hc₃
    -- `E'_j[Ψ/R]`
    obtain ⟨c₅, r₅, hc₅⟩ := mapE_calc (S'.facPremCod (ds.entry i).fac j) (hprev j).2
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
        refine Fin.cases ?_ (fun p => ArgCalc.id_self _ _ _) x
        rcases varity_facPremCod_zero i j with hv | hv <;>
          simp only [Fin.cons_zero, hv, Var.pos_mul]
        · exact fun c' hc' => ⟨_, .rfact hr _ _ c', c', hc', rfl⟩
        · trivial) c₄ hc₄
    exact ⟨c₅, .rnat hr hD (.comp (.comp (.comp r₂ r₃) r₄) r₅), hc₅⟩
  intro c hc
  refine ⟨_, .fn (by rw [hexp]; exact .rfact hr _ _ c), ?_⟩
  rw [symI_right hr]
  exact SetFix.le_gfp hX ⟨c, hc, rfl⟩
end

end DeclSeq

end CPL
