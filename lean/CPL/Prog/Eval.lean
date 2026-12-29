module

public import CPL.Prog.Reduction

/-!
# An executable evaluator for the reduction rules (Hagino, Section 5.1)

`ds.eval T n e c` follows the rules of Def 4.1.7 (`DeclSeq.Red`, `DeclSeq.Dest`) as a function,
with fuel `n`: it returns `some c'` when it finds `⟨e, c⟩ ⇒ c'` within `n` nested steps, and
`none` when it runs out of fuel or no rule applies.

The rules are directed by the syntax of `e` and `c`, and the symbols of the final signature are
traced back to their declarations with `DeclSeq.classify`, `classifyNT` and `classifyFac`. The
arities of a symbol and of its declaration agree only propositionally, so the arguments are cast
with `castArgs`, which checks the equation.

`Red` and `Dest` are mutually inductive. The evaluator is a pair of functions
(`DeclSeq.Evaluator`), and one step (`Evaluator.step`) applies one rule, calling the previous
pair for the premises; `ds.evaluator T n` is `step` iterated `n` times.

Soundness (`DeclSeq.eval_sound`): `eval T n e c = some c'` implies `⟨e, c⟩ ⇒ c'`.
-/

@[expose] public section

namespace CPL

/-- `Ks` as a tuple of length `n`, if its length `k` is `n`. -/
def castArgs {α : Type} {k : ℕ} (Ks : Fin k → α) (n : ℕ) : Option (Fin n → α) :=
  if h : k = n then some fun p => Ks (Fin.cast h.symm p) else none

@[simp] theorem castArgs_self {α : Type} {k : ℕ} (Ks : Fin k → α) : castArgs Ks k = some Ks := by
  simp [castArgs]

/-- The unique `q` with `p q`, if there is exactly one. -/
def findUnique {n : ℕ} (p : Fin n → Prop) [DecidablePred p] : Option (Fin n) :=
  match (List.finRange n).find? (fun q => decide (p q)) with
  | some q => if ∀ q', q' ≠ q → ¬ p q' then some q else none
  | none => none

theorem findUnique_spec {n : ℕ} {p : Fin n → Prop} [DecidablePred p] {q : Fin n}
    (h : findUnique p = some q) : p q ∧ ∀ q', q' ≠ q → ¬ p q' := by
  unfold findUnique at h
  split at h
  · rename_i q₀ hq₀
    split at h
    · cases h
      have := List.find?_some hq₀
      exact ⟨of_decide_eq_true this, by assumption⟩
    · cases h
  · cases h

namespace DeclSeq

variable {S S' : CSig} (ds : DeclSeq S S') (T : FExp S'.Γ 0)

/-- The result `⟨ψR[Ks](e⃗), c''⟩` of `⟨c, E, R⟩ ⇝ ⟨ψR[Ks](e⃗), c''⟩` for the `i`-th declaration. -/
abbrev DestResult (i : Fin ds.length) : Type :=
  (Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0) × (Fin (ds.entry i).D.m → GExp S') × GExp S'

/-- A pair of partial functions for `⟨e, c⟩ ⇒ c'` and `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c''⟩`. -/
structure Evaluator where
  /-- `⟨e, c⟩ ⇒ c'`. -/
  red : GExp S' → GExp S' → Option (GExp S')
  /-- `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c''⟩`, for the right object `R` of the `i`-th declaration. -/
  dest : (i : Fin ds.length) → GExp S' → FExp S'.Γ 1 → Option (ds.DestResult i)

variable {ds}

namespace Evaluator

variable (E : ds.Evaluator)

/-- L-NAT and R-NAT, for `α[Ks]` with `α` the `j`-th natural transformation of entry `i`. -/
def redNT (i : Fin ds.length) (j : Fin (ds.entry i).D.m) {k : ℕ} (α : S'.NT k)
    (Ks : Fin k → FExp S'.Γ 0) (c : GExp S') : Option (GExp S') :=
  match (ds.entry i).D.side with
  | .left => some (.comp (.nt α Ks) c)
  | .right => do
    let Ks' ← castArgs Ks (ds.entry i).D.n
    let r ← E.dest i c ((ds.entry i).rnatDom j Ks')
    E.red ((ds.entry i).rnatArg j r.1 r.2.1) r.2.2

/-- L-FACT, for `ψL[Ks](e⃗)` applied to `c`. -/
def redLFact (i : Fin ds.length) {k m : ℕ} (Ks : Fin k → FExp S'.Γ 0) (es : Fin m → GExp S') :
    GExp S' → Option (GExp S')
  | .comp (.nt β _) c =>
    match ds.classifyNT β with
    | .inr ⟨i', j⟩ =>
      if h : i' = i then do
        let Ks' ← castArgs Ks ((ds.entry i).D.n + 1)
        let es' ← castArgs es (ds.entry i).D.m
        E.red ((ds.entry i).lfactArg Ks' es' (h ▸ j)) c
      else none
    | .inl _ => none
  | _ => none

/-- R-FACT and L-FACT, for `ψ[Ks](e⃗)` with `ψ` the factorizer of entry `i`. -/
def redFac (i : Fin ds.length) {k m : ℕ} (ψ : S'.Fac k m) (Ks : Fin k → FExp S'.Γ 0)
    (es : Fin m → GExp S') (c : GExp S') : Option (GExp S') :=
  match (ds.entry i).D.side with
  | .right => some (.comp (.fac ψ Ks es) c)
  | .left => E.redLFact i Ks es c

/-- One step of `⟨e, c⟩ ⇒ c'`: the rule for the outermost constructor of `e`. -/
def stepRed : GExp S' → GExp S' → Option (GExp S')
  | .id _, c => some c
  | .comp e₁ e₂, c => (E.red e₂ c).bind (E.red e₁)
  | .nt α Ks, c =>
    match ds.classifyNT α with
    | .inr ⟨i, j⟩ => E.redNT i j α Ks c
    | .inl _ => none
  | .fac ψ Ks es, c =>
    match ds.classifyFac ψ with
    | .inr i => E.redFac i ψ Ks es c
    | .inl _ => none
  | .fn F es, c =>
    match ds.classify F with
    | .inr i => do
      let es' ← castArgs es (ds.entry i).D.n
      E.red ((ds.entry i).fnExpand es') c
    | .inl _ => none
  | .var v, _ => v.elim

/-- R-NAT-F, for `⟨ψP[Ksp](ê⃗) ∘ c, P(Es), R⟩` with `P` the right object of entry `i'`. -/
def destApp (i i' : Fin ds.length) {k : ℕ} (Es : Fin k → FExp S'.Γ 1)
    (Ksp : Fin ((ds.entry i').D.n + 1) → FExp S'.Γ 0) (ês : Fin (ds.entry i').D.m → GExp S')
    (c : GExp S') : Option (ds.DestResult i) := do
  let Es' ← castArgs Es (ds.entry i').D.n
  let q ← findUnique fun q => (Es' q).Occurs 0
  let j ← findUnique fun j => (S'.facPremCod (ds.entry i').fac j).Occurs q.succ
  if (S'.facPremDom (ds.entry i').fac j).IsVar 0 then
    let c' ← E.red ((ds.entry i').rnatArg j Ksp ês) c
    let r ← E.dest i c'
      ((S'.facPremCod (ds.entry i').fac j).subst (Fin.cons (.app (ds.entry i').sym Es') Es'))
    some (r.1, r.2.1,
      .comp (.fac (ds.entry i').fac (Fin.cons T fun p => (Es' p).subst fun _ => r.1 0)
        ((ds.entry i').natfArgs T Ksp ês c j r.2.2)) (.id T))
  else none

/-- One step of `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c''⟩`: R-NAT-V or R-NAT-F. -/
def stepDest (i : Fin ds.length) : GExp S' → FExp S'.Γ 1 → Option (ds.DestResult i)
  | .comp (.fac ψ Ks es) c, .var _ =>
    match ds.classifyFac ψ with
    | .inr i₀ =>
      if i₀ = i then do
        let Ks' ← castArgs Ks ((ds.entry i).D.n + 1)
        let es' ← castArgs es (ds.entry i).D.m
        some (Ks', es', c)
      else none
    | .inl _ => none
  | .comp (.fac ψ Ks es) c, .app F Es =>
    match ds.classify F, ds.classifyFac ψ with
    | .inr i', .inr i₀ =>
      if i₀ = i' ∧ (ds.entry i').D.side = .right then do
        let Ksp ← castArgs Ks ((ds.entry i').D.n + 1)
        let ês ← castArgs es (ds.entry i').D.m
        E.destApp T i i' Es Ksp ês c
      else none
    | _, _ => none
  | _, _ => none

/-- One step of the evaluator. -/
def step : ds.Evaluator := ⟨E.stepRed, E.stepDest T⟩

end Evaluator

variable (ds)

/-- The evaluator with fuel `n`. -/
def evaluator : ℕ → ds.Evaluator
  | 0 => ⟨fun _ _ => none, fun _ _ _ => none⟩
  | n + 1 => (evaluator n).step T

/-- `⟨e, c⟩ ⇒ c'` computed with fuel `n`. -/
def eval (n : ℕ) (e c : GExp S') : Option (GExp S') := (ds.evaluator T n).red e c

/-! ### Soundness -/

variable {ds}

namespace Evaluator

/-- Every result of `E` is derivable by the rules. -/
def Sound (E : ds.Evaluator) : Prop :=
  (∀ e c c', E.red e c = some c' → ds.Red T e c c') ∧
    ∀ i c F (r : ds.DestResult i), E.dest i c F = some r → ds.Dest T i c F r.1 r.2.1 r.2.2

variable {T} {E : ds.Evaluator}

theorem redNT_sound (hE : E.Sound T) {i : Fin ds.length} {j : Fin (ds.entry i).D.m} {k : ℕ}
    {α : S'.NT k} (hα : (⟨k, α⟩ : S'.AnyNT) = ⟨_, (ds.entry i).nt j⟩) {Ks : Fin k → FExp S'.Γ 0}
    {c c' : GExp S'} (h : E.redNT i j α Ks c = some c') : ds.Red T (.nt α Ks) c c' := by
  obtain ⟨rfl, hα⟩ := Sigma.mk.inj_iff.1 hα
  obtain rfl := eq_of_heq hα
  unfold redNT at h
  split at h
  · rename_i hl
    cases h
    exact .lnat hl j Ks c
  · rename_i hr
    simp only [castArgs_self, Option.bind_eq_bind, Option.bind_some, Option.bind_eq_some_iff] at h
    obtain ⟨r, hr', hred⟩ := h
    exact .rnat hr (hE.2 _ _ _ _ hr') (hE.1 _ _ _ hred)

theorem redLFact_sound (hE : E.Sound T) {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {es : Fin (ds.entry i).D.m → GExp S'}
    {c c' : GExp S'} (h : E.redLFact i Ks es c = some c') :
    ds.Red T (.fac (ds.entry i).fac Ks es) c c' := by
  unfold redLFact at h
  split at h
  · rename_i k β Ks' c₀
    split at h
    · rename_i i' j hβ
      split at h
      · rename_i hi
        subst hi
        have hs := ds.classifyNT_spec β
        rw [hβ] at hs
        obtain ⟨rfl, hs⟩ := Sigma.mk.inj_iff.1 hs
        obtain rfl := eq_of_heq hs
        simp only [castArgs_self, Option.bind_eq_bind, Option.bind_some] at h
        exact .lfact hl (hE.1 _ _ _ h)
      · cases h
    · cases h
  · cases h

theorem stepRed_sound (hE : E.Sound T) {e c c' : GExp S'} (h : E.stepRed e c = some c') :
    ds.Red T e c c' := by
  cases e with
  | id K =>
    cases h
    exact .ident K c
  | comp e₁ e₂ =>
    obtain ⟨c'', h₂, h₁⟩ := Option.bind_eq_some_iff.1 h
    exact .comp (hE.1 _ _ _ h₂) (hE.1 _ _ _ h₁)
  | nt α Ks =>
    simp only [stepRed] at h
    split at h
    · rename_i i j hα
      have hs := ds.classifyNT_spec α
      rw [hα] at hs
      exact redNT_sound hE hs h
    · cases h
  | fac ψ Ks es =>
    simp only [stepRed] at h
    split at h
    · rename_i i hψ
      have hs := ds.classifyFac_spec ψ
      rw [hψ] at hs
      obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 hs
      obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 (eq_of_heq h')
      obtain rfl := eq_of_heq h'
      unfold redFac at h
      split at h
      · rename_i hr
        cases h
        exact .rfact hr Ks es c
      · rename_i hl
        exact redLFact_sound hE hl h
    · cases h
  | fn F es =>
    simp only [stepRed] at h
    split at h
    · rename_i i hF
      have hs := ds.classify_spec F
      rw [hF] at hs
      obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 hs
      obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 (eq_of_heq h')
      obtain rfl := eq_of_heq h'
      simp only [castArgs_self, Option.bind_eq_bind, Option.bind_some] at h
      exact .fn (hE.1 _ _ _ h)
    · cases h
  | var v => exact v.elim

theorem destApp_sound (hE : E.Sound T) {i i' : Fin ds.length}
    (hr : (ds.entry i').D.side = .right) {Es : Fin (ds.entry i').D.n → FExp S'.Γ 1}
    {Ksp : Fin ((ds.entry i').D.n + 1) → FExp S'.Γ 0} {ês : Fin (ds.entry i').D.m → GExp S'}
    {c : GExp S'} {r : ds.DestResult i} (h : E.destApp T i i' Es Ksp ês c = some r) :
    ds.Dest T i (.comp (.fac (ds.entry i').fac Ksp ês) c) (.app (ds.entry i').sym Es)
      r.1 r.2.1 r.2.2 := by
  simp only [destApp, castArgs_self, Option.bind_eq_bind, Option.bind_some,
    Option.bind_eq_some_iff] at h
  obtain ⟨q, hq, h⟩ := h
  obtain ⟨j, hj, h⟩ := h
  split at h
  · rename_i hv
    simp only [Option.bind_eq_some_iff] at h
    obtain ⟨c', hc', r', hr', h⟩ := h
    cases h
    have hq := findUnique_spec hq
    have hj := findUnique_spec hj
    exact .app hr hq.1 hq.2 hv hj.1 hj.2 (hE.1 _ _ _ hc') (hE.2 _ _ _ _ hr')
  · cases h

theorem stepDest_sound (hE : E.Sound T) {i : Fin ds.length} {c : GExp S'} {F : FExp S'.Γ 1}
    {r : ds.DestResult i} (h : E.stepDest T i c F = some r) : ds.Dest T i c F r.1 r.2.1 r.2.2 := by
  unfold stepDest at h
  split at h
  · rename_i k m ψ Ks es c₀ x
    split at h
    · rename_i i₀ hψ
      split at h
      · rename_i hi
        subst hi
        have hs := ds.classifyFac_spec ψ
        rw [hψ] at hs
        obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 hs
        obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 (eq_of_heq h')
        obtain rfl := eq_of_heq h'
        obtain rfl : x = 0 := Subsingleton.elim _ _
        simp only [castArgs_self, Option.bind_eq_bind, Option.bind_some, Option.some_inj] at h
        subst h
        exact .var _ Ks es c₀
      · cases h
    · cases h
  · rename_i k m ψ Ks es c₀ k' v G Es
    split at h
    · rename_i i' i₀ hG hψ
      split at h
      · rename_i hi
        obtain ⟨rfl, hr⟩ := hi
        have hs := ds.classifyFac_spec ψ
        rw [hψ] at hs
        obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 hs
        obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 (eq_of_heq h')
        obtain rfl := eq_of_heq h'
        have hs := ds.classify_spec G
        rw [hG] at hs
        obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 hs
        obtain ⟨rfl, h'⟩ := Sigma.mk.inj_iff.1 (eq_of_heq h')
        obtain rfl := eq_of_heq h'
        simp only [castArgs_self, Option.bind_eq_bind, Option.bind_some] at h
        exact destApp_sound hE hr h
      · cases h
    · cases h
  · cases h

/-- One step preserves soundness. -/
theorem step_sound (hE : E.Sound T) : (E.step T).Sound T :=
  ⟨fun _ _ _ h => stepRed_sound hE h, fun _ _ _ _ h => stepDest_sound hE h⟩

end Evaluator

variable (ds)

theorem evaluator_sound : ∀ n, (ds.evaluator T n).Sound T
  | 0 => ⟨fun _ _ _ h => (by cases h), fun _ _ _ _ h => (by cases h)⟩
  | n + 1 => Evaluator.step_sound (evaluator_sound n)

variable {ds T}

/-- Soundness of the evaluator: a result is a reduction `⟨e, c⟩ ⇒ c'` (Def 4.1.7). -/
theorem eval_sound {n : ℕ} {e c c' : GExp S'} (h : ds.eval T n e c = some c') :
    ds.Red T e c c' :=
  (ds.evaluator_sound T n).1 e c c' h

end DeclSeq

end CPL
