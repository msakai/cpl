module

public import CPL.Prog.Entry
public import CPL.Prog.Computable
public import CPL.CSL.FreeCat

/-!
# Elements and canonical elements (Hagino, Section 4.1 and Prop 4.3.4)

* An element (Def 4.1.1) is an expression with no morphism variables whose domain is the terminal
  object: `⊢ e : 1 → K`. We take the object `1` as a parameter `T` (the paper assumes that the
  first declaration is that of `1`).
* A canonical element (Def 4.1.3) is built from the natural transformations of left objects and
  the factorizers of right objects: `c ::= I | αL ∘ c | ψR(e₁, …, eₘ) ∘ c`
  (`DeclSeq.Canonical`). We keep the composition nested to the right and ending in `I`, as the
  paper's grammar does.

Prop 4.3.4: when every left object of the sequence has the form (LC), a canonical element whose
codomain is `R(E⃗)` for a right object `R` is `ψR(e⃗) ∘ c`, and one whose codomain is `L(E⃗)` for a
left object `L` is `αL,j ∘ c`, with `c` canonical. The exception is `I`, when the codomain is the
domain `T` itself (as for `I : 1 → 1`; see `docs/deviations.md` D13).
-/

@[expose] public section

namespace CPL

open AExp

namespace AExp

variable {S : CSig} {l : ℕ}

/-- Hagino, Def 4.1.1: `e` is an element of `K`, where `T` is the terminal object: `⊢ e : T → K`
with no morphism variables. -/
def IsElement (T : FExp S.Γ l) (e : AExp S Empty l) (K : FExp S.Γ l) : Prop :=
  HasType (Ctx.empty S l) e T K

end AExp

namespace DeclSeq

variable {S S' : CSig} (ds : DeclSeq S S')

/-- `α` is a natural transformation declared by a left object of the sequence. -/
def IsLeftNT {k : ℕ} (α : S'.NT k) : Prop :=
  ∃ i j, (ds.entry i).D.side = .left ∧ (⟨k, α⟩ : S'.AnyNT) = ⟨_, (ds.entry i).nt j⟩

/-- `ψ` is the factorizer declared by a right object of the sequence. -/
def IsRightFac {k m : ℕ} (ψ : S'.Fac k m) : Prop :=
  ∃ i, (ds.entry i).D.side = .right ∧ (⟨k, m, ψ⟩ : S'.AnyFac) = ⟨_, _, (ds.entry i).fac⟩

/-- Hagino, Def 4.1.3: canonical expressions, `c ::= I | αL ∘ c | ψR(e₁, …, eₘ) ∘ c`. -/
inductive Canonical {V : Type} {l : ℕ} : AExp S' V l → Prop
  /-- `I`. -/
  | id (K : FExp S'.Γ l) : Canonical (.id K)
  /-- `αL ∘ c`. -/
  | nt {k : ℕ} {α : S'.NT k} {Ks : Fin k → FExp S'.Γ l} {c : AExp S' V l} :
      ds.IsLeftNT α → Canonical c → Canonical (.comp (.nt α Ks) c)
  /-- `ψR(e₁, …, eₘ) ∘ c`. -/
  | fac {k m : ℕ} {ψ : S'.Fac k m} {Ks : Fin k → FExp S'.Γ l} {es : Fin m → AExp S' V l}
      {c : AExp S' V l} :
      ds.IsRightFac ψ → Canonical c → Canonical (.comp (.fac ψ Ks es) c)

/-- Hagino, Def 4.1.3: a canonical element of `K`. -/
def IsCanonicalElement {l : ℕ} (T : FExp S'.Γ l) (c : AExp S' Empty l) (K : FExp S'.Γ l) :
    Prop :=
  ds.Canonical c ∧ c.IsElement T K

/-- Every left object of the sequence has the form (LC): its natural transformations end at the
declared object. -/
def LeftComputable : Prop :=
  ∀ i, (ds.entry i).D.side = .left → ∀ j, ((ds.entry i).D.cod j).IsVar 0

theorem leftComputable_of_computableFrom : {S S' : CSig} → (ds : DeclSeq S S') →
    (p : SymPred S.Γ) → ds.ComputableFrom p → ds.LeftComputable
  | _, _, .nil _, _, _ => fun i => i.elim0
  | _, _, .cons D _ ds, p, h => fun i => by
    obtain ⟨hD, hds⟩ := h
    refine Fin.cases (fun hl j => ?_) (fun i => leftComputable_of_computableFrom ds _ hds i) i
    simp only [entry_cons_zero] at hl ⊢
    unfold Decl.Computable at hD
    rw [hl] at hD
    exact hD j

theorem Computable.leftComputable {ds : DeclSeq CSig.empty S'} (h : ds.Computable) :
    ds.LeftComputable :=
  leftComputable_of_computableFrom ds _ h

/-! ### The codomains of the canonical constructors -/

/-- The entry of the head functor symbol of a functorial expression. -/
def headIndex {l : ℕ} : FExp S'.Γ l → Option (Fin ds.length)
  | .var _ => none
  | .app F _ => ds.symIndex ⟨_, _, F⟩

theorem headIndex_entry {l : ℕ} (i : Fin ds.length) (E : Fin (ds.entry i).D.n → FExp S'.Γ l) :
    ds.headIndex (.app (ds.entry i).sym E) = some i :=
  symIndex_entry ds i

/-- For a left object of the form (LC), `αL,j[K⃗] : … → L(K⃗)`. -/
theorem ntCod_entry {i : Fin ds.length} {j : Fin (ds.entry i).D.m}
    (h : ((ds.entry i).D.cod j).IsVar 0) {l : ℕ} (Ks : Fin (ds.entry i).D.n → FExp S'.Γ l) :
    (S'.ntCod ((ds.entry i).nt j)).subst Ks = .app (ds.entry i).sym Ks := by
  rw [Entry.nt, (ds.entry i).hom.ntCod_nt]
  rw [FExp.isVar_iff] at h
  show ((((ds.entry i).D.substSelf ((ds.entry i).D.cod j))).rename _).subst Ks = _
  rw [h]
  rfl

/-- For a right object, `ψR[K⃗](…) : … → R(K₁, …, Kₙ)` (the variable `K₀` is the domain). -/
theorem facCod_entry {i : Fin ds.length} (h : (ds.entry i).D.side = .right) {l : ℕ}
    (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ l) :
    (S'.facCod (ds.entry i).fac).subst Ks = .app (ds.entry i).sym (fun j => Ks j.succ) := by
  rw [Entry.fac, (ds.entry i).hom.facCod_fac]
  show ((((ds.entry i).D.facCod)).rename _).subst Ks = _
  simp only [Decl.facCod, h]
  rfl

/-! ### Prop 4.3.4 -/

variable {ds}

/-- The head symbol of the codomain of `αL,j[K⃗]`, for a left object of the form (LC). -/
theorem headIndex_cod_nt (hLC : ds.LeftComputable) {V : Type} {l : ℕ} {ρ : Ctx S' V l}
    {k : ℕ} {α : S'.NT k} (hα : ds.IsLeftNT α) (Ks : Fin k → FExp S'.Γ l) :
    ∃ i j, (ds.entry i).D.side = .left ∧ (⟨k, α⟩ : S'.AnyNT) = ⟨_, (ds.entry i).nt j⟩ ∧
      ds.headIndex (((AExp.nt α Ks : AExp S' V l).type ρ).2) = some i := by
  obtain ⟨i, j, hl, hσ⟩ := hα
  refine ⟨i, j, hl, hσ, ?_⟩
  obtain ⟨rfl, hα⟩ := Sigma.mk.inj_iff.mp hσ
  cases eq_of_heq hα
  simp only [type]
  rw [ntCod_entry ds (hLC i hl j), headIndex_entry]

/-- The head symbol of the codomain of `ψR[K⃗](e⃗)`, for a right object. -/
theorem headIndex_cod_fac {V : Type} {l : ℕ} {ρ : Ctx S' V l} {k m : ℕ} {ψ : S'.Fac k m}
    (hψ : ds.IsRightFac ψ) (Ks : Fin k → FExp S'.Γ l) (es : Fin m → AExp S' V l) :
    ∃ i, (ds.entry i).D.side = .right ∧ (⟨k, m, ψ⟩ : S'.AnyFac) = ⟨_, _, (ds.entry i).fac⟩ ∧
      ds.headIndex (((AExp.fac ψ Ks es : AExp S' V l).type ρ).2) = some i := by
  obtain ⟨i, hr, hσ⟩ := hψ
  refine ⟨i, hr, hσ, ?_⟩
  obtain ⟨rfl, hσ'⟩ := Sigma.mk.inj_iff.mp hσ
  obtain ⟨rfl, hψ⟩ := Sigma.mk.inj_iff.mp (eq_of_heq hσ')
  cases eq_of_heq hψ
  simp only [type]
  rw [facCod_entry ds hr, headIndex_entry]

/-- Hagino, Prop 4.3.4 (right objects): a canonical expression whose codomain is `R(E⃗)` for a
right object `R` is `ψR(e⃗) ∘ c` with `c` canonical, unless it is `I` (and then its domain is
`R(E⃗)` too). Only the left objects need to have the form (LC). -/
theorem canonical_right (hLC : ds.LeftComputable) {V : Type} {l : ℕ} {ρ : Ctx S' V l}
    {c : AExp S' V l} {T : FExp S'.Γ l} {i : Fin ds.length} (hR : (ds.entry i).D.side = .right)
    {E : Fin (ds.entry i).D.n → FExp S'.Γ l} (hc : ds.Canonical c)
    (ht : HasType ρ c T (.app (ds.entry i).sym E)) :
    (c = .id T ∧ T = .app (ds.entry i).sym E) ∨
      ∃ Ks es c', c = .comp (.fac (ds.entry i).fac Ks es) c' ∧ ds.Canonical c' := by
  cases hc with
  | id K =>
    obtain ⟨h₁, h₂⟩ := ht.unique (.id K)
    subst h₁
    exact .inl ⟨rfl, h₂.symm⟩
  | @nt k α Ks c' hα hc' =>
    exfalso
    obtain ⟨i', _, hl, _, hidx⟩ := headIndex_cod_nt (ρ := ρ) hLC hα Ks
    have hcod := congrArg Prod.snd ht.comp_inv.1.eq_type
    simp only at hcod
    rw [← hcod, headIndex_entry, Option.some_inj] at hidx
    subst hidx
    rw [hR] at hl
    cases hl
  | @fac k m ψ Ks es c' hψ hc' =>
    obtain ⟨i', _, hσ, hidx⟩ := headIndex_cod_fac (ρ := ρ) hψ Ks es
    have hcod := congrArg Prod.snd ht.comp_inv.1.eq_type
    simp only at hcod
    rw [← hcod, headIndex_entry, Option.some_inj] at hidx
    subst hidx
    obtain ⟨rfl, hσ'⟩ := Sigma.mk.inj_iff.mp hσ
    obtain ⟨rfl, hψ'⟩ := Sigma.mk.inj_iff.mp (eq_of_heq hσ')
    cases eq_of_heq hψ'
    exact .inr ⟨Ks, es, c', rfl, hc'⟩

/-- Hagino, Prop 4.3.4 (left objects): if every left object has the form (LC), a canonical
expression whose codomain is `L(E⃗)` for a left object `L` is `αL,j ∘ c` with `c` canonical,
unless it is `I` (and then its domain is `L(E⃗)` too). -/
theorem canonical_left (hLC : ds.LeftComputable) {V : Type} {l : ℕ} {ρ : Ctx S' V l}
    {c : AExp S' V l} {T : FExp S'.Γ l} {i : Fin ds.length} (hL : (ds.entry i).D.side = .left)
    {E : Fin (ds.entry i).D.n → FExp S'.Γ l} (hc : ds.Canonical c)
    (ht : HasType ρ c T (.app (ds.entry i).sym E)) :
    (c = .id T ∧ T = .app (ds.entry i).sym E) ∨
      ∃ j Ks c', c = .comp (.nt ((ds.entry i).nt j) Ks) c' ∧ ds.Canonical c' := by
  cases hc with
  | id K =>
    obtain ⟨h₁, h₂⟩ := ht.unique (.id K)
    subst h₁
    exact .inl ⟨rfl, h₂.symm⟩
  | @nt k α Ks c' hα hc' =>
    obtain ⟨i', j, _, hσ, hidx⟩ := headIndex_cod_nt (ρ := ρ) hLC hα Ks
    have hcod := congrArg Prod.snd ht.comp_inv.1.eq_type
    simp only at hcod
    rw [← hcod, headIndex_entry, Option.some_inj] at hidx
    subst hidx
    obtain ⟨rfl, hα'⟩ := Sigma.mk.inj_iff.mp hσ
    cases eq_of_heq hα'
    exact .inr ⟨j, Ks, c', rfl, hc'⟩
  | @fac k m ψ Ks es c' hψ hc' =>
    exfalso
    obtain ⟨i', hr, _, hidx⟩ := headIndex_cod_fac (ρ := ρ) hψ Ks es
    have hcod := congrArg Prod.snd ht.comp_inv.1.eq_type
    simp only at hcod
    rw [← hcod, headIndex_entry, Option.some_inj] at hidx
    subst hidx
    rw [hL] at hr
    cases hr

end DeclSeq

end CPL
