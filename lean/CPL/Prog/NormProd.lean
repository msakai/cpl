module

public import CPL.Prog.NormEntry
public import CPL.Prog.ReductionDet

/-!
# `F̃` for a productive functor (Hagino, Section 4.3)

For the declared functor `P` of an entry that is productive in its argument `Y_q` (the form (P) of
Def 4.1.5, as strengthened in `docs/deviations.md` D16), assuming that the symbols of its `Eⱼ`,
`Eⱼ'` have the properties of `DeclSeq.RedSys.GoodAt`:

* `DeclSeq.RedSys.decompAt` (every reduction system): an element of `P̃(…, C_q, …)` has a single `q`-component `s ∈ C_q` (it is in
  `P̃(…, {s}, …)`); it is computed by `α_{P,j}`, the only natural transformation whose codomain
  contains `Y_q`;
* `DeclSeq.destAt` (LAZY; FULL: CPL/Prog/FNormProd.lean): if the elements of `Ẽ_q(…{ψR(e⃗) ∘ c}…)` are taken apart by `⇝`, so are those of
  `P(E⃗)~(…{ψR(e⃗) ∘ c}…)`, by the rule R-NAT-F. This is the step the paper leaves implicit for
  domains `E_{R,j}` other than `R` and `prod(R, E'')`.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-! ### `closeAt` -/

theorem closeAt_self {m : ℕ} (Ks : Fin m → GFExp S') (x : Fin m) : closeAt Ks x x = .var 0 := by
  simp [closeAt]

theorem occurs_closeAt {m : ℕ} (Ks : Fin m → GFExp S') (x y : Fin m) :
    (closeAt Ks x y).Occurs 0 ↔ y = x := by
  by_cases h : y = x
  · subst h; rw [closeAt_self]; exact ⟨fun _ => rfl, fun _ => rfl⟩
  · simp only [closeAt, h, ↓reduceIte, iff_false]
    exact FExp.not_occurs_closed _ _ _

theorem closeAt_subst {m n : ℕ} (E : FExp S'.Γ n) (Fs : Fin n → FExp S'.Γ m)
    (Ks : Fin m → GFExp S') (x : Fin m) (K : GFExp S') :
    ((E.subst Fs).subst (closeAt Ks x)).subst (fun _ => K) =
      (E.subst Fs).subst (Function.update Ks x K) := by
  rw [FExp.subst_subst]
  congr 1
  funext y
  by_cases h : y = x
  · subst h; rw [closeAt_self, Function.update_self]; rfl
  · simp only [closeAt, h, ↓reduceIte, Function.update_of_ne h]
    exact FExp.subst_closed _ _ _

theorem closeAt_subst' {m : ℕ} (E : FExp S'.Γ m) (Ks : Fin m → GFExp S') (x : Fin m)
    (K : GFExp S') :
    (E.subst (closeAt Ks x)).subst (fun _ => K) = E.subst (Function.update Ks x K) := by
  have := closeAt_subst E FExp.var Ks x K
  rwa [FExp.subst_var] at this

/-- The facts given by the form (P). -/
theorem productiveIn_facts {i : Fin ds.length} {q : Fin (ds.entry i).D.n}
    (hpq : ds.productive (ds.entry i).sym q = true) :
    (ds.entry i).D.side = .right ∧
    (∀ k, ¬ (S'.facPremCod (ds.entry i).fac k).Occurs 0) ∧
    (∀ k, S'.facPremDom (ds.entry i).fac k = .var 0) ∧
    ∃ j, (S'.facPremCod (ds.entry i).fac j).Productive ds.productive q.succ ∧
      ∀ k, k ≠ j → ¬ (S'.facPremCod (ds.entry i).fac k).Occurs q.succ := by
  obtain ⟨hr, hUnc, hDomV, j, hjprod, hj'⟩ := (productive_sym i q).1 hpq
  simp only [Decl.Unconditioned, hr] at hUnc
  exact ⟨hr, fun k h => hUnc k ((occurs_facPremCod i k 0).1 h),
    fun k => facPremDom_var (hDomV k), j, (productive_facPremCod i j q.succ).2 hjprod,
    fun k hk h => hj' k hk ((occurs_facPremCod i k _).1 h)⟩

namespace RedSys

variable {R : ds.RedSys}

section

variable {i : Fin ds.length}
  (hprev : ∀ j, R.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
    R.AllGood T (S'.facPremCod (ds.entry i).fac j))
include hprev

theorem decompAt : R.DecompAt T i := by
  intro q hpq Ks Cs c₀ hc₀
  obtain ⟨hr, hU, hdom, j, hP, hjq⟩ := productiveIn_facts hpq
  have hfp := gfp_right_sub hprev (hr := hr) Ks Cs hc₀
  have hmem : ∀ k, c₀ ∈ R.sem T (S'.facPremDom (ds.entry i).fac k)
      (Fin.cons (.app (ds.entry i).sym Ks) Ks) (Fin.cons {c₀} Cs) := fun k => by
    rw [hdom k]; rfl
  obtain ⟨c'', r, hc''⟩ := hfp.2 j c₀ (hmem j)
  obtain ⟨s, hs, hc'''⟩ := sem_decomp _ (hprev j).2 hP _ _ c'' hc''
  rw [← Fin.cons_update] at hc'''
  refine ⟨s, hs, ?_⟩
  rw [symI_right hr]
  refine SetFix.le_gfp (S := {c₀}) ?_ rfl
  intro c hc
  rw [show c = c₀ from hc]
  refine ⟨hfp.1, fun k c₀' hc₀' => ?_⟩
  rw [hdom k] at hc₀'
  rw [show c₀' = c₀ from hc₀']
  by_cases hk : k = j
  · subst hk
    refine ⟨c'', r, ?_⟩
    convert hc''' using 1
    refine sem_congr_sets _ _ fun x hx => ?_
    revert hx
    exact Fin.cases (fun h => (hU k h).elim) (fun _ _ => rfl) x
  · obtain ⟨c''', r', hc''''⟩ := hfp.2 k c₀ (hmem k)
    refine ⟨c''', r', ?_⟩
    convert hc'''' using 1
    refine sem_congr_sets _ _ fun x hx => ?_
    revert hx
    refine Fin.cases (fun h => (hU k h).elim) (fun p h => ?_) x
    simp only [Fin.cons_succ]
    have : p ≠ q := fun e => hjq k hk (e ▸ h)
    rw [Function.update_of_ne this]

end

end RedSys

open RedSys

section

variable {i : Fin ds.length}
  (hprev : ∀ j, ds.lazy.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
    ds.lazy.AllGood T (S'.facPremCod (ds.entry i).fac j))
include hprev

theorem destAt (hC : ds.Computable) (hT : ds.IsTerminal T) : ds.lazy.DestAt T i := by
  intro q hpq m x Es hEsq hdq hother iR hrR KsR esR c Ks Cs hKs c₀ hc₀
  have hΓ := ds.noFree CSig.empty_noFree
  obtain ⟨hr, hU, hdom, j, hP, hjq⟩ := productiveIn_facts hpq
  set Cs₁ := Function.update Cs x {AExp.comp (.fac (ds.entry iR).fac KsR esR) c} with hCs₁
  set Gs : Fin (ds.entry i).D.n → GFExp S' := fun k => (Es k).subst Ks with hGs
  set Ss : Fin (ds.entry i).D.n → Set (GExp S') := fun k => ds.lazy.sem T (Es k) Ks Cs₁ with hSs
  rw [sem_app] at hc₀
  have hfp := gfp_right_sub hprev (hr := hr) Gs Ss hc₀
  have hc₀CE := symI_sub_CE i Gs Ss hc₀
  have hmem : ∀ k, c₀ ∈ ds.lazy.sem T (S'.facPremDom (ds.entry i).fac k)
      (Fin.cons (.app (ds.entry i).sym Gs) Gs) (Fin.cons {c₀} Ss) := fun k => by
    rw [hdom k]; rfl
  -- `c₀ = ψP[Ksp](ê⃗) ∘ c₂`
  rcases canonical_right hC.leftComputable hr hc₀CE.1 hc₀CE.2 with ⟨-, hTeq⟩ |
    ⟨Ksp, ês, c₂, rfl, hc₂⟩
  · exfalso
    obtain ⟨iT, PsT, -, hm, hT⟩ := hT
    rw [hT] at hTeq
    obtain rfl := app_entry_index hTeq
    exact (Fin.cast hm j).elim0
  -- the typing of `ψP[Ksp](ê⃗) ∘ c₂`
  obtain ⟨hψ, hcT⟩ := hc₀CE.2.comp_inv
  have hes := hψ.fac_inv'
  have hcod := (HasType.unique (.fac _ _ _ hes) hψ).2
  rw [facCod_entry ds hr] at hcod
  injection hcod with _ _ _ hKsp
  have hcT' : HasType (Ctx.empty S' 0) c₂ T (Ksp 0) := by
    have := hcT
    simp only [AExp.type] at this
    rwa [facDom_entry hr] at this
  -- `⟨α_{P,k}, c₀⟩ ⇒ d` gives `⟨E'_{P,k}[ψP(ê⃗)/P] ∘ ê_k, c₂⟩ ⇒ d`
  have hinv : ∀ k d, ds.Red T (.nt ((ds.entry i).nt k) Gs)
      (.comp (.fac (ds.entry i).fac Ksp ês) c₂) d →
      ds.Red T ((ds.entry i).rnatArg k Ksp ês) c₂ d := fun k d hred => by
    rcases Red.nt_inv hred with ⟨hl, -⟩ | ⟨-, KsR', esR', c₂', hD', hred'⟩
    · rw [hr] at hl; cases hl
    have hrd : (ds.entry i).rnatDom k Gs = .var 0 := by rw [Entry.rnatDom, hdom k]; rfl
    rw [hrd] at hD'
    have := Dest.var_inv hD'
    injection this with h1 h2
    obtain ⟨rfl, rfl⟩ := fac_entry_inj h1
    subst h2
    exact hred'
  obtain ⟨c'', hred, hc''⟩ := hfp.2 j _ (hmem j)
  have hred' := hinv j c'' hred
  -- `c''` is canonical, of type `E'_{P,j}[P(G⃗), G⃗]`
  have hntT : HasType (Ctx.empty S' 0)
      (.comp (.nt ((ds.entry i).nt j) Gs) (.comp (.fac (ds.entry i).fac Ksp ês) c₂)) T
      ((S'.facPremCod (ds.entry i).fac j).subst (Fin.cons (.app (ds.entry i).sym Gs) Gs)) := by
    have := nt_hasType i j Gs
    rw [hdom j] at this
    exact .comp this hc₀CE.2
  obtain ⟨⟨hc''can, hc''T⟩, -⟩ := Red.sound hC hred hc₀CE.1 hntT
  -- `E'' = E'_{P,j}[P(E⃗), E⃗]` is productive in `x`, and `c''` is in `E''~`
  set E'' := (S'.facPremCod (ds.entry i).fac j).subst (Fin.cons (.app (ds.entry i).sym Es) Es)
    with hE''
  have hE''good : ds.lazy.DestGood T E'' x :=
    destGood_subst _ (hprev j).2 hP (Fs := Fin.cons (.app (ds.entry i).sym Es) Es) hEsq hdq
      fun z hz hzo => by
        revert hz hzo
        refine Fin.cases (fun _ h => (hU j h).elim) (fun p hp _ => ?_) z
        exact hother p fun e => hp (e ▸ rfl)
  have hc''E : c'' ∈ ds.lazy.sem T E'' Ks Cs₁ := by
    rw [hE'', sem_subst]
    convert hc'' using 1
    refine sem_congr _ fun y hy => ?_
    revert hy
    exact Fin.cases (fun h => (hU j h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
  obtain ⟨c₃, hD3, hc₃⟩ := hE''good iR hrR KsR esR c Ks Cs hKs c'' hc''E
  -- R-NAT-F
  set σ := closeAt Ks x with hσ
  set Es' : Fin (ds.entry i).D.n → FExp S'.Γ 1 := fun k => (Es k).subst σ with hEs'
  have hEsub : E''.subst σ = (S'.facPremCod (ds.entry i).fac j).subst
      (Fin.cons (.app (ds.entry i).sym Es') Es') := by
    rw [hE'', FExp.subst_subst]
    congr 1
    funext y
    exact Fin.cases rfl (fun _ => rfl) y
  have hq0 : (Es' q).Occurs 0 :=
    (FExp.occurs_subst _ _ _).2 ⟨x, hEsq.occurs, (occurs_closeAt Ks x x).2 rfl⟩
  have hq'0 : ∀ q', q' ≠ q → ¬ (Es' q').Occurs 0 := fun q' hq' h => by
    obtain ⟨z, hz, hz0⟩ := (FExp.occurs_subst _ _ _).1 h
    rw [occurs_closeAt] at hz0
    subst hz0
    exact hother q' hq' hz
  have hjv : (S'.facPremDom (ds.entry i).fac j).IsVar 0 := by rw [hdom j]; exact rfl
  have hD3' := hD3
  rw [hEsub] at hD3'
  have hDapp := Dest.app (T := T) hr (Es := Es') hq0 hq'0 hjv hP.occurs hjq hred' hD3'
  refine ⟨_, hDapp, ?_⟩
  -- the new element is in `P̃`
  set Ks₀ := Function.update Ks x (KsR 0) with hKs₀
  set Gs' : Fin (ds.entry i).D.n → GFExp S' := fun k => (Es k).subst Ks₀ with hGs'
  set Ss' : Fin (ds.entry i).D.n → Set (GExp S') :=
    fun k => ds.lazy.sem T (Es k) Ks₀ (Function.update Cs x {c}) with hSs'
  have hHs : (fun p => (Es' p).subst fun _ => KsR 0) = Gs' :=
    funext fun p => closeAt_subst' (Es p) Ks x (KsR 0)
  -- canonicity and typing, by Thm 4.3.1
  have hEs'q : (Es' q).Productive ds.productive 0 :=
    hEsq.subst (by show (closeAt Ks x x).Productive _ 0; rw [closeAt_self]; rfl)
      fun z hz _ h => hz ((occurs_closeAt Ks x z).1 h)
  have hprodE : (FExp.app (ds.entry i).sym Es').Productive ds.productive 0 :=
    ⟨q, hpq, hEs'q, hq'0⟩
  have hc₀T : HasType (Ctx.empty S' 0) (.comp (.fac (ds.entry i).fac Ksp ês) c₂) T
      ((FExp.app (ds.entry i).sym Es').subst
        fun _ => .app (ds.entry iR).sym fun p => KsR p.succ) := by
    refine (congrArg (HasType _ _ T) ?_).mpr hc₀CE.2
    rw [show FExp.app (ds.entry i).sym Es' = (FExp.app (ds.entry i).sym Es).subst σ from rfl,
      hσ, closeAt_subst', ← hKs, Function.update_eq_self]
    rfl
  obtain ⟨-, ⟨hc₁can, hc₁T⟩, -⟩ := Dest.sound hC hDapp hrR hprodE hc₀CE.1 hc₀T
  -- `c₃` is canonical, of type `E''[KsR 0]`
  have hE''prod : (E''.subst σ).Productive ds.productive 0 := by
    rw [hEsub]
    refine hP.subst (Gs := Fin.cons (.app (ds.entry i).sym Es') Es') hEs'q fun z hz hzo => ?_
    revert hz hzo
    refine Fin.cases (fun _ h => (hU j h).elim) (fun p hp _ => ?_) z
    exact hq'0 p fun e => hp (e ▸ rfl)
  have hc''T' : HasType (Ctx.empty S' 0) c'' T
      ((E''.subst σ).subst fun _ => .app (ds.entry iR).sym fun p => KsR p.succ) := by
    refine (congrArg (HasType _ c'' T) ?_).mpr hc''T
    rw [hσ, closeAt_subst', ← hKs, Function.update_eq_self, hE'', FExp.subst_subst]
    congr 1
    funext y
    exact Fin.cases rfl (fun _ => rfl) y
  obtain ⟨-, -, hc₃can, hc₃T, -⟩ := Dest.sound' hC hD3 hrR hE''prod hc''can _ hc''T'
  have hc₁T' := hc₁T
  simp only [AExp.IsElement, FExp.subst_app] at hc₁T'
  rw [hHs] at hc₁can hc₁T' ⊢
  rw [sem_app, symI_right hr]
  refine SetFix.le_gfp (S := {_}) ?_ rfl
  rintro _ rfl
  refine ⟨⟨hc₁can, hc₁T'⟩, fun k c₀' hc₀' => ?_⟩
  rw [hdom k] at hc₀'
  obtain rfl : c₀' = _ := hc₀'
  have hrd : (ds.entry i).rnatDom k Gs' = .var 0 := by rw [Entry.rnatDom, hdom k]; rfl
  have hDv := Dest.var (ds := ds) (T := T) i (Fin.cons T Gs')
    ((ds.entry i).natfArgs T Ksp ês c₂ j c₃) (.id T)
  rw [← hrd] at hDv
  by_cases hk : k = j
  · subst hk
    -- `E'_{P,j}[I⃗]` on `c₃`
    have hc₃' : c₃ ∈ ds.lazy.sem T (S'.facPremCod (ds.entry i).fac k) (Fin.cons T Gs')
        (Fin.cons {AExp.comp (.fac (ds.entry i).fac (Fin.cons T Gs')
          ((ds.entry i).natfArgs T Ksp ês c₂ k c₃)) (.id T)} Ss') := by
      rw [hE'', sem_subst] at hc₃
      convert hc₃ using 1
      refine sem_congr _ fun y hy => ?_
      revert hy
      exact Fin.cases (fun h => (hU k h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
    obtain ⟨c₄, r₄, hc₄⟩ := mapE_calc (S'.facPremCod (ds.entry i).fac k) (hprev k).2
      (K := Fin.cons T Gs') (L := Fin.cons T Gs')
      (Cs := Fin.cons {AExp.comp (.fac (ds.entry i).fac (Fin.cons T Gs')
          ((ds.entry i).natfArgs T Ksp ês c₂ k c₃)) (.id T)} Ss')
      (Cs' := Fin.cons {AExp.comp (.fac (ds.entry i).fac (Fin.cons T Gs')
          ((ds.entry i).natfArgs T Ksp ês c₂ k c₃)) (.id T)} Ss')
      (es := Fin.cons (.fac (ds.entry i).fac (Fin.cons T Gs')
          ((ds.entry i).natfArgs T Ksp ês c₂ k c₃)) fun p => .id (Gs' p))
      (u := .pos) (.inl rfl)
      (fun y => by
        refine Fin.cases (.inl (FExp.varity_eq_free_of_not_occurs _ (hU k)))
          (fun p => FExp.ArgOK.id _ _ _) y)
      (fun y => by
        refine Fin.cases ?_ (fun p => ArgCalc.id_self _ _ _) y
        rw [FExp.varity_eq_free_of_not_occurs _ (hU k)]
        trivial) c₃ hc₃'
    have hnatf : ds.Red T ((ds.entry i).natfArgs T Ksp ês c₂ k c₃ k) (.id T) c₃ := by
      rw [Entry.natfArgs, Function.update_self]
      exact canonical_red_id hc₃can hc₃T
    refine ⟨c₄, .rnat hr hDv (.comp hnatf r₄), ?_⟩
    convert hc₄ using 1
    exact sem_congr _ fun y hy => by
      revert hy
      exact Fin.cases (fun h => (hU k h).elim) (fun _ _ => ⟨rfl, rfl⟩) y
  · -- `α_{P,k}` with `k ≠ j`: the same computation as for `c₀`
    obtain ⟨d'', hredk, hd''⟩ := hfp.2 k _ (hmem k)
    obtain ⟨d₁, rd₁, rd''⟩ := Red.comp_inv (hinv k d'' hredk)
    have hpk : ∀ p, (S'.facPremCod (ds.entry i).fac k).Occurs p.succ → p ≠ q :=
      fun p h e => hjq k hk (e ▸ h)
    have hGG : ∀ p, p ≠ q → Gs p = Gs' p := fun p hp =>
      FExp.subst_congr_of_occurs _ fun y hy => by
        have : y ≠ x := fun e => hother p hp (e ▸ hy)
        rw [hKs₀, Function.update_of_ne this]
    have hSS : ∀ p, p ≠ q → Ss p = Ss' p := fun p hp =>
      sem_congr _ fun y hy => by
        have : y ≠ x := fun e => hother p hp (e ▸ hy)
        rw [hKs₀, Function.update_of_ne this, hCs₁, Function.update_of_ne this,
          Function.update_of_ne this]
        exact ⟨rfl, rfl⟩
    have hmap : Entry.mapSelf (S'.facPremCod (ds.entry i).fac k) T Gs'
        (.fac (ds.entry i).fac (Fin.cons T Gs') ((ds.entry i).natfArgs T Ksp ês c₂ j c₃)) =
        Entry.mapSelf (S'.facPremCod (ds.entry i).fac k) (Ksp 0) (fun p => Ksp p.succ)
          (.fac (ds.entry i).fac Ksp ês) := by
      refine FExp.mapE_congr hΓ _ fun y hy => ?_
      revert hy
      refine Fin.cases (fun h => (hU k h).elim) (fun p h => ?_) y
      have hKp : Gs' p = Ksp p.succ := by
        rw [← hGG p (hpk p h)]
        exact (congrFun hKsp p).symm
      refine ⟨?_, fun _ => ?_⟩ <;> simp only [Fin.cons_succ, hKp]
    have hnatf : ds.Red T ((ds.entry i).natfArgs T Ksp ês c₂ j c₃ k) (.id T) d₁ := by
      rw [Entry.natfArgs, Function.update_of_ne hk]
      refine .comp ?_ rd₁
      rw [Entry.mapSelf, hdom k]
      exact canonical_red_id hc₂ hcT'
    refine ⟨d'', .rnat hr hDv (.comp hnatf (hmap ▸ rd'')), ?_⟩
    convert hd'' using 1
    refine sem_congr _ fun y hy => ?_
    revert hy
    refine Fin.cases (fun h => (hU k h).elim) (fun p h => ?_) y
    exact ⟨(hGG p (hpk p h)).symm, (hSS p (hpk p h)).symm⟩
end

end DeclSeq

end CPL
