module

public import CPL.Prog.ReductionDet

/-!
# Reduction rules for full evaluation (Hagino, Section 4.5)

The canonical elements of Def 4.1.3 may leave work undone: `pair(succ, I) ∘ zero` is canonical, but
`pair(succ ∘ zero, zero)` is the value one expects. Section 4.5 refines them.

* `DeclSeq.IsUncond i`: the `i`-th declaration is an *unconditioned right object* (its `E'ⱼ` do
  not mention it, see `Decl.Unconditioned`), such as `1`, `prod` and `exp`.
* `DeclSeq.UCan` (Def 4.5.1): unconditioned canonical elements,
  `p ::= I | α_{L,j} ∘ p | ψR(e⃗) ∘ p | ψC(…, eⱼ, …, pₖ, …) ∘ I`, where `R` is a right object
  that is not unconditioned and `C` is an unconditioned one, whose `k`-th argument is itself
  unconditioned canonical when `E_{C,k}` is `C`. As in `DeclSeq.Canonical`, we write the element
  `ψC(…)` of the paper as `ψC(…) ∘ I`, with domain `T`.
* `DeclSeq.FRed` (Def 4.5.2): `⟨e, p⟩ ⇒⇒ p'`, the system FULL, and `DeclSeq.FDest`, the
  destructuring of an element that FULL-R-NAT does. The paper writes it inside FULL-R-NAT, as
  `ψP(…, ψR(e⃗) ∘ p, …)`.

The rules differ from the paper as LAZY does (`DeclSeq.Red`, `docs/deviations.md` D14, D16, D18):
* FN expands functor applications with `LFEQ`/`RFEQ` (the paper has no rule for them);
* FULL-R-NAT reduces `⟨E'_{R,j}[ψR(e⃗)/R] ∘ eⱼ, p''⟩` (`Entry.rnatArg`), as the paper does, and
  takes the element `p` of `E_{R,j}[R]` apart with `FDest`: when `E_{R,j}` is `R`, `p` is
  `ψR(e⃗) ∘ p''` (`p'' = I` when `R` is unconditioned); when it is `P(E⃗)`, `p` is
  `ψP(p⃗) ∘ I` for the productive (hence unconditioned) `P`, and `FDest` goes into the result of
  `α_{P,j}` on it, `⟨E'_{P,j}[ψP(p⃗)/P] ∘ pⱼ, I⟩ ⇒⇒ p'`, where `E'_{P,j}` contains `R` (D19);
* in FULL-C-FACT, `e'ⱼ = eⱼ` when `p = I` (`Entry.cfactArg`, D19).
-/

@[expose] public section

namespace CPL

open AExp

namespace DeclSeq

variable {S S' : CSig} (ds : DeclSeq S S') (T : FExp S'.Γ 0)

/-- The `i`-th declaration is an unconditioned right object. -/
def IsUncond (i : Fin ds.length) : Prop :=
  (ds.entry i).D.side = .right ∧ (ds.entry i).D.Unconditioned

instance (i : Fin ds.length) : Decidable (ds.IsUncond i) := by
  unfold IsUncond; infer_instance

/-- Hagino, Def 4.5.1: unconditioned canonical elements. -/
inductive UCan : GExp S' → Prop
  /-- `I`. -/
  | id (K : FExp S'.Γ 0) : UCan (.id K)
  /-- `α_{L,j} ∘ p`. -/
  | nt {i : Fin ds.length} (hl : (ds.entry i).D.side = .left) (j : Fin (ds.entry i).D.m)
      (Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0) {p : GExp S'} :
      UCan p → UCan (.comp (.nt ((ds.entry i).nt j) Ks) p)
  /-- `ψR(e⃗) ∘ p`, for a right object `R` that is not unconditioned. -/
  | rfac {i : Fin ds.length} (hr : (ds.entry i).D.side = .right) (hu : ¬ ds.IsUncond i)
      (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0) (es : Fin (ds.entry i).D.m → GExp S')
      {p : GExp S'} : UCan p → UCan (.comp (.fac (ds.entry i).fac Ks es) p)
  /-- `ψC(…, eⱼ, …, pₖ, …) ∘ I`, for an unconditioned right object `C`: the arguments `pₖ` with
  `E_{C,k} = C` are unconditioned canonical elements. -/
  | cfac {i : Fin ds.length} (hu : ds.IsUncond i)
      (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0) {es : Fin (ds.entry i).D.m → GExp S'}
      (K : FExp S'.Γ 0) :
      (∀ k, (S'.facPremDom (ds.entry i).fac k).IsVar 0 → UCan (es k)) →
      UCan (.comp (.fac (ds.entry i).fac Ks es) (.id K))

/-- The argument `e'ⱼ = eⱼ ∘ E_{C,j}[p/C]` of FULL-C-FACT for `E_{C,j}` other than `C`. When
`p = I` it is `eⱼ` itself (`E_{C,j}[I/C] ≡ I`), so that `⟨p, I⟩ ⇒⇒ p` for every unconditioned
canonical element (`docs/deviations.md` D19). -/
def Entry.cfactArg {S' : CSig} (e : Entry S') (T : FExp S'.Γ 0)
    (Ks : Fin (e.D.n + 1) → FExp S'.Γ 0) (es : Fin e.D.m → GExp S') (p : GExp S')
    (j : Fin e.D.m) : GExp S' :=
  match p with
  | .id _ => es j
  | _ => .comp (es j) (Entry.mapSelf (S'.facPremDom e.fac j) T (fun q => Ks q.succ) p)

theorem Entry.cfactArg_cases {S' : CSig} (e : Entry S') (T : FExp S'.Γ 0)
    (Ks : Fin (e.D.n + 1) → FExp S'.Γ 0) (es : Fin e.D.m → GExp S') (p : GExp S')
    (j : Fin e.D.m) :
    (∃ K, p = .id K ∧ e.cfactArg T Ks es p j = es j) ∨
      e.cfactArg T Ks es p j =
        .comp (es j) (Entry.mapSelf (S'.facPremDom e.fac j) T (fun q => Ks q.succ) p) := by
  cases p <;> simp [Entry.cfactArg]

mutual

/-- Hagino, Def 4.5.2: `⟨e, p⟩ ⇒⇒ p'` in the system FULL. -/
inductive FRed : GExp S' → GExp S' → GExp S' → Prop
  /-- FULL-IDENT: `⟨I, p⟩ ⇒⇒ p`. -/
  | ident (K : FExp S'.Γ 0) (p : GExp S') : FRed (.id K) p p
  /-- FULL-COMP. -/
  | comp {e₁ e₂ p p'' p' : GExp S'} : FRed e₂ p p'' → FRed e₁ p'' p' → FRed (.comp e₁ e₂) p p'
  /-- FULL-L-NAT: `⟨α_{L,j}, p⟩ ⇒⇒ α_{L,j} ∘ p`. -/
  | lnat {i : Fin ds.length} (hl : (ds.entry i).D.side = .left) (j : Fin (ds.entry i).D.m)
      (Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0) (p : GExp S') :
      FRed (.nt ((ds.entry i).nt j) Ks) p (.comp (.nt ((ds.entry i).nt j) Ks) p)
  /-- FULL-R-FACT: `⟨ψR(e⃗), p⟩ ⇒⇒ ψR(e⃗) ∘ p` for `R` not unconditioned. -/
  | rfact {i : Fin ds.length} (hr : (ds.entry i).D.side = .right) (hu : ¬ ds.IsUncond i)
      (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0) (es : Fin (ds.entry i).D.m → GExp S')
      (p : GExp S') :
      FRed (.fac (ds.entry i).fac Ks es) p (.comp (.fac (ds.entry i).fac Ks es) p)
  /-- FULL-C-FACT: `⟨ψC(e⃗), p⟩ ⇒⇒ ψC(e⃗') ∘ I` for an unconditioned `C`, where `e'ⱼ` is the
  result of `⟨eⱼ, p⟩` when `E_{C,j}` is `C`, and `eⱼ ∘ E_{C,j}[p/C]` otherwise (`eⱼ` when
  `p = I`, `Entry.cfactArg`). -/
  | cfact {i : Fin ds.length} (hu : ds.IsUncond i)
      {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {es es' : Fin (ds.entry i).D.m → GExp S'}
      {p : GExp S'} :
      (∀ j, (S'.facPremDom (ds.entry i).fac j).IsVar 0 → FRed (es j) p (es' j)) →
      (∀ j, ¬ (S'.facPremDom (ds.entry i).fac j).IsVar 0 →
        es' j = (ds.entry i).cfactArg T Ks es p j) →
      FRed (.fac (ds.entry i).fac Ks es) p
        (.comp (.fac (ds.entry i).fac (Fin.cons T fun q => Ks q.succ) es') (.id T))
  /-- FULL-L-FACT: from `⟨eⱼ ∘ E_{L,j}[ψL(e⃗)/L], p⟩ ⇒⇒ p'`, `⟨ψL(e⃗), α_{L,j} ∘ p⟩ ⇒⇒ p'`. -/
  | lfact {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
      {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {es : Fin (ds.entry i).D.m → GExp S'}
      {j : Fin (ds.entry i).D.m} {Ks' : Fin (ds.entry i).D.n → FExp S'.Γ 0} {p p' : GExp S'} :
      FRed ((ds.entry i).lfactArg Ks es j) p p' →
      FRed (.fac (ds.entry i).fac Ks es) (.comp (.nt ((ds.entry i).nt j) Ks') p) p'
  /-- FULL-R-NAT: from `⟨p, E_{R,j}, R⟩ ⇝⇝ ⟨ψR(e⃗), p''⟩` and
  `⟨E'_{R,j}[ψR(e⃗)/R] ∘ eⱼ, p''⟩ ⇒⇒ p'`, `⟨α_{R,j}, p⟩ ⇒⇒ p'`. -/
  | rnat {i : Fin ds.length} (hr : (ds.entry i).D.side = .right) {j : Fin (ds.entry i).D.m}
      {Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0} {p : GExp S'}
      {KsR : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {esR : Fin (ds.entry i).D.m → GExp S'}
      {p'' p' : GExp S'} :
      FDest i p ((ds.entry i).rnatDom j Ks) KsR esR p'' →
      FRed ((ds.entry i).rnatArg j KsR esR) p'' p' →
      FRed (.nt ((ds.entry i).nt j) Ks) p p'
  /-- FN (not in the paper): from `⟨ψ(…), p⟩ ⇒⇒ p'` for the right-hand side of
  `LFEQ`/`RFEQ`, `⟨F(e⃗), p⟩ ⇒⇒ p'`. -/
  | fn {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'} {p p' : GExp S'} :
      FRed ((ds.entry i).fnExpand es) p p' → FRed (.fn (ds.entry i).sym es) p p'

/-- The destructuring in FULL-R-NAT: `⟨p, E, R⟩ ⇝⇝ ⟨ψR[Ks](e⃗), p''⟩` for the right object `R`
of the `i`-th declaration and `E` productive in `R`. -/
inductive FDest : (i : Fin ds.length) → GExp S' → FExp S'.Γ 1 →
    (Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0) → (Fin (ds.entry i).D.m → GExp S') → GExp S' →
    Prop
  /-- `⟨ψR(e⃗) ∘ p'', R, R⟩ ⇝⇝ ⟨ψR(e⃗), p''⟩`. -/
  | var (i : Fin ds.length) (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0)
      (es : Fin (ds.entry i).D.m → GExp S') (p : GExp S') :
      FDest i (.comp (.fac (ds.entry i).fac Ks es) p) (.var 0) Ks es p
  /-- For `P` productive in `Y_q`, with `R` in `E_q` only and `Y_q` in `E'_{P,j}` only: from
  `⟨E'_{P,j}[ψP(p⃗)/P] ∘ pⱼ, I⟩ ⇒⇒ p'` and `⟨p', E'_{P,j}[E⃗/Y⃗], R⟩ ⇝⇝ ⟨ψR(e⃗), p''⟩`,
  `⟨ψP(p⃗) ∘ I, P(E⃗), R⟩ ⇝⇝ ⟨ψR(e⃗), ψP(p₁, …, p'', …, pₘ) ∘ I⟩`. As in LAZY (D16), the
  component is the result of `α_{P,j}` on `ψP(p⃗) ∘ I`. -/
  | app {i i' : Fin ds.length} (hu : ds.IsUncond i')
      {Es : Fin (ds.entry i').D.n → FExp S'.Γ 1} {q : Fin (ds.entry i').D.n}
      (hq : (Es q).Occurs 0) (hq' : ∀ q', q' ≠ q → ¬ (Es q').Occurs 0)
      {j : Fin (ds.entry i').D.m} (hj : (S'.facPremDom (ds.entry i').fac j).IsVar 0)
      (hjq : (S'.facPremCod (ds.entry i').fac j).Occurs q.succ)
      (hj' : ∀ j', j' ≠ j → ¬ (S'.facPremCod (ds.entry i').fac j').Occurs q.succ)
      {Ksp : Fin ((ds.entry i').D.n + 1) → FExp S'.Γ 0} {ps : Fin (ds.entry i').D.m → GExp S'}
      {KsR : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
      {esR : Fin (ds.entry i).D.m → GExp S'} {p' p'' : GExp S'} :
      FRed ((ds.entry i').rnatArg j Ksp ps) (.id T) p' →
      FDest i p' ((S'.facPremCod (ds.entry i').fac j).subst
        (Fin.cons (.app (ds.entry i').sym Es) Es)) KsR esR p'' →
      FDest i (.comp (.fac (ds.entry i').fac Ksp ps) (.id T)) (.app (ds.entry i').sym Es) KsR esR
        (.comp (.fac (ds.entry i').fac (Fin.cons T fun p => (Es p).subst fun _ => KsR 0)
          (Function.update ps j p'')) (.id T))

end

variable {ds T}

/-! ### Unconditioned canonical elements -/

/-- Unconditioned canonical elements are canonical (Def 4.1.3). -/
theorem UCan.canonical {p : GExp S'} : ds.UCan p → ds.Canonical p
  | .id K => .id K
  | .nt hl j _ hp => .nt ⟨_, j, hl, rfl⟩ hp.canonical
  | .rfac hr _ _ _ hp => .fac ⟨_, hr, rfl⟩ hp.canonical
  | .cfac hu _ K _ => .fac ⟨_, hu.1, rfl⟩ (.id K)

theorem UCan.nt_inv {i : Fin ds.length} {j : Fin (ds.entry i).D.m}
    {Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0} {p : GExp S'}
    (h : ds.UCan (.comp (.nt ((ds.entry i).nt j) Ks) p)) : ds.UCan p := by
  generalize he : AExp.comp (.nt ((ds.entry i).nt j) Ks) p = e at h
  cases h with
  | nt _ _ _ hp =>
    injection he with _ he₂
    subst he₂
    exact hp
  | _ => cases he

/-- An unconditioned canonical element `ψR(e⃗) ∘ p` is either built by `UCan.rfac` or by
`UCan.cfac`. -/
theorem UCan.fac_inv {i : Fin ds.length} {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
    {es : Fin (ds.entry i).D.m → GExp S'} {p : GExp S'}
    (h : ds.UCan (.comp (.fac (ds.entry i).fac Ks es) p)) :
    (¬ ds.IsUncond i ∧ ds.UCan p) ∨
      (ds.IsUncond i ∧ (∃ K, p = .id K) ∧
        ∀ k, (S'.facPremDom (ds.entry i).fac k).IsVar 0 → ds.UCan (es k)) := by
  generalize he : AExp.comp (.fac (ds.entry i).fac Ks es) p = e at h
  cases h with
  | id => cases he
  | nt => cases he
  | rfac hr hu Ks' es' hp =>
    injection he with he₁ he₂
    obtain rfl := fac_entry_index he₁
    obtain ⟨rfl, rfl⟩ := fac_entry_inj he₁
    subst he₂
    exact .inl ⟨hu, hp⟩
  | cfac hu Ks' K hes =>
    injection he with he₁ he₂
    obtain rfl := fac_entry_index he₁
    obtain ⟨rfl, rfl⟩ := fac_entry_inj he₁
    subst he₂
    exact .inr ⟨hu, ⟨K, rfl⟩, hes⟩

/-! ### FULL produces unconditioned canonical elements -/

mutual

/-- `⟨e, p⟩ ⇒⇒ p'` with `p` unconditioned canonical gives an unconditioned canonical `p'`. -/
theorem FRed.ucan {e p p' : GExp S'} : ds.FRed T e p p' → ds.UCan p → ds.UCan p'
  | .ident _ _, hp => hp
  | .comp h₂ h₁, hp => FRed.ucan h₁ (FRed.ucan h₂ hp)
  | .lnat hl j Ks _, hp => .nt hl j Ks hp
  | .rfact hr hu Ks es _, hp => .rfac hr hu Ks es hp
  | .cfact hu hs _, hp => .cfac hu _ T fun k hk => FRed.ucan (hs k hk) hp
  | .lfact _ h, hp => FRed.ucan h hp.nt_inv
  | .rnat _ hd h, hp => FRed.ucan h (FDest.ucan hd hp)
  | .fn h, hp => FRed.ucan h hp

/-- `⟨p, E, R⟩ ⇝⇝ ⟨ψR(e⃗), p''⟩` with `p` unconditioned canonical gives an unconditioned
canonical `p''`. -/
theorem FDest.ucan {i : Fin ds.length} {p : GExp S'} {E : FExp S'.Γ 1}
    {KsR : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {esR : Fin (ds.entry i).D.m → GExp S'}
    {p'' : GExp S'} : ds.FDest T i p E KsR esR p'' → ds.UCan p → ds.UCan p''
  | .var _ _ _ _, hp => by
    rcases hp.fac_inv with ⟨_, hp⟩ | ⟨_, ⟨K, rfl⟩, _⟩
    · exact hp
    · exact .id K
  | .app (j := j) hu _ _ _ _ _ hred hd, hp =>
    have h'' := FDest.ucan hd (FRed.ucan hred (.id T))
    by
    rcases hp.fac_inv with ⟨hnu, _⟩ | ⟨_, _, hps⟩
    · exact (hnu hu).elim
    · refine .cfac hu _ T fun k hk => ?_
      by_cases hkj : k = j
      · rw [hkj, Function.update_self]
        exact h''
      · rw [Function.update_of_ne hkj]
        exact hps k hk

end

end DeclSeq

end CPL
