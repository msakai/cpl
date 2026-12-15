module

public import CPL.Prog.Full
public import CPL.Prog.Normalization

/-!
# Well-definedness of FULL and its relation to LAZY (Hagino, Section 4.5)

For a computable sequence of declarations from the empty signature and an unconditioned canonical
element `p`:

* if `⟨e, p⟩ ⇒⇒ p'` (FULL) and `e ∘ p : T → K`, then `p'` is an unconditioned canonical element
  of `K` and `e ∘ p ≡ p'` (`DeclSeq.FRed.sound`). The paper says that this is shown as
  Thm 4.3.1 is.
* Prop 4.5.3: then also `⟨e, p⟩ ⇒ c'` (LAZY) for a canonical `c'` with `c' ≡ p'`
  (`DeclSeq.FRed.lazy`).

The proof of the first statement reuses the cases of Thm 4.3.1 (`RedSound`, `DestSound` of
CPL/Prog/SoundnessRules.lean): an unconditioned canonical element is canonical, most rules of FULL
are rules of LAZY, FULL-C-FACT is REQC (Prop 4.1.4), and the destructuring of `ψP(p⃗) ∘ I` is the
one of LAZY (`dest_app`) for `c = I`, up to `pₖ ∘ I ≡ pₖ`. Unconditioned canonical elements are
preserved separately (`FRed.ucan`, CPL/Prog/Full.lean).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-- An argument `pₖ` with `E_{C,k} = C` of an unconditioned canonical `ψC(p⃗) ∘ I`. -/
theorem UCan.cfac_arg {i : Fin ds.length} (hu : ds.IsUncond i)
    {Ks : Fin ((ds.entry i).D.n + 1) → GFExp S'} {es : Fin (ds.entry i).D.m → GExp S'}
    {K : GFExp S'} (hp : ds.UCan (.comp (.fac (ds.entry i).fac Ks es) (.id K)))
    {k : Fin (ds.entry i).D.m} (hk : (S'.facPremDom (ds.entry i).fac k).IsVar 0) :
    ds.UCan (es k) := by
  rcases hp.fac_inv with ⟨hnu, _⟩ | ⟨_, _, hes⟩
  · exact (hnu hu).elim
  · exact hes k hk

/-- The codomains of an unconditioned right object do not mention it. -/
theorem IsUncond.facPremCod {i : Fin ds.length} (hu : ds.IsUncond i) (k : Fin (ds.entry i).D.m) :
    ¬ (S'.facPremCod (ds.entry i).fac k).Occurs 0 := fun h => by
  have h' := hu.2
  simp only [Decl.Unconditioned, hu.1] at h'
  exact h' k ((occurs_facPremCod i k 0).1 h)

/-- `E[I/X, I⃗] ≡ I` for `Entry.mapSelf`. -/
theorem mapSelf_id_eqv {n : ℕ} (F : FExp S'.Γ (n + 1)) (K : GFExp S')
    (Ps : Fin n → GFExp S') :
    Eqv ds.theory (Entry.mapSelf F K Ps (.id K)) (.id (F.subst (Fin.cons K Ps))) := by
  have h : (Fin.cons (.id K) fun p => .id (Ps p) : Fin (n + 1) → GExp S') =
      fun x => .id ((Fin.cons K Ps : Fin (n + 1) → GFExp S') x) :=
    funext fun x => Fin.cases rfl (fun _ => rfl) x
  unfold Entry.mapSelf
  rw [h]
  exact (FExp.mapE_id_rel F _).eqv

/-! ### FULL-C-FACT -/

theorem red_cfact {i : Fin ds.length} (hu : ds.IsUncond i)
    {Ks : Fin ((ds.entry i).D.n + 1) → GFExp S'} {es es' : Fin (ds.entry i).D.m → GExp S'}
    {p : GExp S'}
    (ih : ∀ j, (S'.facPremDom (ds.entry i).fac j).IsVar 0 → RedSound ds T (es j) p (es' j))
    (hes' : ∀ j, ¬ (S'.facPremDom (ds.entry i).fac j).IsVar 0 →
      es' j = .comp (es j) (Entry.mapSelf (S'.facPremDom (ds.entry i).fac j) T
        (fun q => Ks q.succ) p)) :
    RedSound ds T (.fac (ds.entry i).fac Ks es) p
      (.comp (.fac (ds.entry i).fac (Fin.cons T fun q => Ks q.succ) es') (.id T)) := by
  intro K hc ht
  obtain ⟨hψ, hpT⟩ := ht.comp_inv
  have hes := hψ.fac_inv'
  have hpT' : HasType (Ctx.empty S' 0) p T (Ks 0) := by
    have := hpT
    simp only [AExp.type] at this
    rw [facDom_entry hu.1] at this
    exact this
  have r₁ := reqc_eqv hu.1 hu.facPremCod hes hpT'
  have ht₁ := (r₁.rel ht).typed.2
  have hargs := ht₁.fac_inv'
  have r₂ : Eqv ds.theory _ (.fac (ds.entry i).fac (Fin.cons T fun q => Ks q.succ) es') :=
    Eqv.fac (fun k => ?_) ht₁
  · have ht₂ := ((r₁.trans r₂).rel ht).typed.2
    have r₃ := (Eqv.comp_id (Θ := ds.theory) ht₂).symm
    exact ⟨.fac ⟨i, hu.1, rfl⟩ (.id T), ((r₁.trans (r₂.trans r₃)).rel ht).typed.2,
      r₁.trans (r₂.trans r₃)⟩
  · by_cases hk : (S'.facPremDom (ds.entry i).fac k).IsVar 0
    · have hd := FExp.isVar_iff.1 hk
      have hesk := hes k
      rw [hd] at hesk
      obtain ⟨-, -, r⟩ := ih k hk _ hc (.comp hesk hpT')
      have hk' := hargs k
      revert hk'
      rw [hd]
      intro _
      exact r
    · rw [hes' k hk]
      exact Eqv.refl (hargs k)

/-! ### The destructuring of `ψP(p⃗) ∘ I` -/

theorem dest_app_full {i i' : Fin ds.length} (hu : ds.IsUncond i')
    {Es : Fin (ds.entry i').D.n → FExp S'.Γ 1} {q : Fin (ds.entry i').D.n}
    (hq : (Es q).Occurs 0) {j : Fin (ds.entry i').D.m}
    (hj : (S'.facPremDom (ds.entry i').fac j).IsVar 0)
    (hjq : (S'.facPremCod (ds.entry i').fac j).Occurs q.succ)
    {Ksp : Fin ((ds.entry i').D.n + 1) → GFExp S'} {ps : Fin (ds.entry i').D.m → GExp S'}
    {KsR : Fin ((ds.entry i).D.n + 1) → GFExp S'} {esR : Fin (ds.entry i).D.m → GExp S'}
    {p'' : GExp S'} (hpj : ds.UCan (ps j))
    (ihd : DestSound ds T i (ps j) ((S'.facPremCod (ds.entry i').fac j).subst
      (Fin.cons (.app (ds.entry i').sym Es) Es)) KsR esR p'') :
    DestSound ds T i (.comp (.fac (ds.entry i').fac Ksp ps) (.id T)) (.app (ds.entry i').sym Es)
      KsR esR
      (.comp (.fac (ds.entry i').fac (Fin.cons T fun p => (Es p).subst fun _ => KsR 0)
        (Function.update ps j p'')) (.id T)) := by
  -- `⟨E'_{P,j}[ψP(p⃗)/P] ∘ pⱼ, I⟩` gives `pⱼ` up to `≡`
  have ihr : RedSound ds T ((ds.entry i').rnatArg j Ksp ps) (.id T) (ps j) := fun K _ ht => by
    obtain ⟨h₁, h₂⟩ := ht.comp_inv
    obtain ⟨-, hM⟩ := HasType.unique (.id T) h₂
    rw [← hM] at h₁
    have e₁ := Eqv.comp_id (Θ := ds.theory) h₁
    have e₂ := Eqv.comp_of_id_left (Θ := ds.theory)
      (mapE_cons_id_eqv (ds := ds) _ (hu.facPremCod j) (Fin.cons (Ksp 0) fun q => Ksp q.succ)
        (.fac (ds.entry i').fac Ksp ps)) h₁
    exact ⟨hpj.canonical, ((e₁.trans e₂).rel ht).typed.2, e₁.trans e₂⟩
  intro hr hprod hc Ps ht
  obtain ⟨hKs, hesR, -, ht'', r⟩ := dest_app hu.1 hq hj hjq ihr ihd hr hprod hc Ps ht
  have hargs := ht''.comp_inv.1.fac_inv'
  have e : Eqv ds.theory _ (.comp (.fac (ds.entry i').fac
      (Fin.cons T fun p => (Es p).subst fun _ => KsR 0) (Function.update ps j p'')) (.id T)) :=
    Eqv.comp_left (Eqv.fac (fun k => ?_) ht''.comp_inv.1) ht''
  · refine ⟨hKs, hesR, .fac ⟨i', hu.1, rfl⟩ (.id T), (e.rel ht'').typed.2, ?_⟩
    exact r.trans (Eqv.comp_right e (r.rel ht).typed.2)
  · have hk := hargs k
    by_cases hkj : k = j
    · subst hkj
      simp only [Entry.natfArgs, Function.update_self] at hk ⊢
      exact Eqv.refl hk
    · simp only [Entry.natfArgs, Function.update_of_ne hkj] at hk ⊢
      exact Eqv.comp_of_id_right (mapSelf_id_eqv _ T _) hk

/-! ### The theorem -/

mutual

/-- FULL reductions of unconditioned canonical elements are sound, as LAZY ones are. -/
theorem FRed.toRed (hC : ds.Computable) {e p p' : GExp S'} :
    ds.FRed T e p p' → ds.UCan p → RedSound ds T e p p'
  | .ident K p, _ => red_ident K p
  | .comp h₂ h₁, hp => red_comp (FRed.toRed hC h₂ hp) (FRed.toRed hC h₁ (h₂.ucan hp))
  | .lnat hl j Ks p, _ => red_lnat hl j Ks p
  | .rfact hr _ Ks es p, _ => red_rfact hr Ks es p
  | .cfact hu hs hs', hp => red_cfact hu (fun k hk => FRed.toRed hC (hs k hk) hp) hs'
  | .lfact hl h, hp => red_lfact hC.leftComputable hl (FRed.toRed hC h hp.nt_inv)
  | .rnat hr hd h, hp => red_rnat hC hr (FDest.toDest hC hd hp) (FRed.toRed hC h (hd.ucan hp))
  | .fn h, hp => red_fn (FRed.toRed hC h hp)

/-- The destructuring of FULL-R-NAT is sound. -/
theorem FDest.toDest (hC : ds.Computable) {i : Fin ds.length} {p : GExp S'} {E : FExp S'.Γ 1}
    {KsR : Fin ((ds.entry i).D.n + 1) → GFExp S'} {esR : Fin (ds.entry i).D.m → GExp S'}
    {p'' : GExp S'} : ds.FDest T i p E KsR esR p'' → ds.UCan p → DestSound ds T i p E KsR esR p''
  | .var i Ks es p, _ => dest_var i Ks es p
  | .app hu hq _ hj hjq _ hd, hp =>
    dest_app_full hu hq hj hjq (hp.cfac_arg hu hj) (FDest.toDest hC hd (hp.cfac_arg hu hj))

end

/-- Hagino, Section 4.5 (well-definedness of FULL): for a computable sequence, if `e ∘ p` is an
element of `K` with `p` unconditioned canonical and `⟨e, p⟩ ⇒⇒ p'`, then `p'` is an unconditioned
canonical element of `K` and `e ∘ p ≡ p'` in the free category of the theory of the sequence. -/
theorem FRed.sound (hC : ds.Computable) {e p p' : GExp S'} (h : ds.FRed T e p p')
    (hp : ds.UCan p) {K : GFExp S'} (ht : (AExp.comp e p).IsElement T K) :
    ds.UCan p' ∧ p'.IsElement T K ∧ Rel ds.theory T K (.comp e p) p' :=
  let ⟨_, ht', r⟩ := FRed.toRed hC h hp K hp.canonical ht
  ⟨h.ucan hp, ht', r.rel ht⟩

/-- Hagino, Prop 4.5.3: for a computable sequence and a terminal `T`, if `⟨e, p⟩ ⇒⇒ p'` in FULL,
then `⟨e, p⟩ ⇒ c'` in LAZY, and the results agree: `c' ≡ p'`. -/
theorem FRed.lazy (hC : ds.Computable) (hT : ds.IsTerminal T) {e p p' : GExp S'}
    (h : ds.FRed T e p p') (hp : ds.UCan p) {K : GFExp S'} (ht : (AExp.comp e p).IsElement T K) :
    ∃ c', ds.Red T e p c' ∧ ds.IsCanonicalElement T c' K ∧ Rel ds.theory T K c' p' := by
  obtain ⟨c', r, hc'⟩ := normalization hC hT hp.canonical ht
  obtain ⟨-, -, rf⟩ := FRed.sound hC h hp ht
  exact ⟨c', r, hc', (Red.sound hC r hp.canonical ht).2.symm.trans rf⟩

end DeclSeq

end CPL
