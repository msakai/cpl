module

public import CPL.CDT.Decl

/-!
# The declarations of a sequence, seen from its final signature

The reduction rules of CPL (Def 4.1.7) refer to "the natural transformations of a left object",
"the factorizer of a right object" and so on: they need to know which declaration of a sequence
`D₁, …, Dₗ` introduced a symbol of the final signature `S'`.

An *entry* (`DeclSeq.Entry`) is one declaration `Dₖ` of the sequence together with the signature
`Sₖ` it extends and the signature morphism `Sₖ.extend Dₖ ⟶ S'` given by the rest of the sequence.
Its new symbols, seen in `S'`, are `Entry.sym`, `Entry.nt j` and `Entry.fac`. The entries of
`ds` are `ds.entry i` for `i : Fin ds.length`.

Every symbol of `S'` is either the image of a symbol of the initial signature or a new symbol of
exactly one entry (`DeclSeq.classify`, `classifyNT`, `classifyFac`). Statements comparing symbols
of different arities are made with sigma types (`FSig.AnySym`, `CSig.AnyNT`, `CSig.AnyFac`), from
which `DeclSeq.symIndex` and friends read off the entry.
-/

@[expose] public section

namespace CPL

open CategoryTheory

/-- A functor symbol of any varity. -/
abbrev FSig.AnySym (Γ : FSig) : Type := Σ k, Σ v : Fin k → Var, Γ.Sym k v

/-- A natural transformation symbol of any number of variables. -/
abbrev CSig.AnyNT (S : CSig) : Type := Σ k, S.NT k

/-- A factorizer symbol of any number of variables and premises. -/
abbrev CSig.AnyFac (S : CSig) : Type := Σ k, Σ m, S.Fac k m

namespace DeclSeq

/-- One declaration of a sequence ending at `S'`: the signature `S` it extends, the declaration,
and the signature morphism from `S.extend D` to `S'`. -/
structure Entry (S' : CSig) where
  /-- The signature the declaration extends. -/
  S : CSig
  /-- The declaration. -/
  D : Decl S.Γ
  /-- The declaration is valid. -/
  valid : D.Valid
  /-- The rest of the sequence, as a signature morphism. -/
  hom : S.extend D ⟶ S'

namespace Entry

variable {S' : CSig} (e : Entry S')

/-- The declared functor, as a symbol of `S'`. -/
def sym : S'.Γ.Sym e.D.n e.D.extVar := e.hom.fsig.map (e.S.newSym e.D)

/-- The `j`-th declared natural transformation, as a symbol of `S'`. -/
def nt (j : Fin e.D.m) : S'.NT e.D.n := e.hom.nt (e.S.newNT e.D j)

/-- The declared factorizer, as a symbol of `S'`. -/
def fac : S'.Fac (e.D.n + 1) e.D.m := e.hom.fac (e.S.newFac e.D)

end Entry

variable {S S' : CSig}

/-- The number of declarations. -/
@[reducible] def length : {S S' : CSig} → DeclSeq S S' → ℕ
  | _, _, .nil _ => 0
  | _, _, .cons _ _ ds => ds.length + 1

/-- The `i`-th declaration of the sequence, seen from `S'`. -/
def entry : {S S' : CSig} → (ds : DeclSeq S S') → Fin ds.length → Entry S'
  | _, _, .nil _, i => i.elim0
  | S, _, .cons D hD ds, i => Fin.cases ⟨S, D, hD, ds.hom⟩ ds.entry i

@[simp] theorem entry_cons_zero (D : Decl S.Γ) (hD : D.Valid) (ds : DeclSeq (S.extend D) S') :
    (DeclSeq.cons D hD ds).entry (0 : Fin (ds.length + 1)) = ⟨S, D, hD, ds.hom⟩ := rfl

@[simp] theorem entry_cons_succ (D : Decl S.Γ) (hD : D.Valid) (ds : DeclSeq (S.extend D) S')
    (i : Fin ds.length) : (DeclSeq.cons D hD ds).entry i.succ = ds.entry i := rfl

@[simp] theorem hom_nil (S : CSig) : (DeclSeq.nil S).hom = 𝟙 S := rfl

@[simp] theorem hom_cons (D : Decl S.Γ) (hD : D.Valid) (ds : DeclSeq (S.extend D) S') :
    (DeclSeq.cons D hD ds).hom = S.extendHom D ≫ ds.hom := rfl

/-! ### Functor symbols -/

/-- Where a functor symbol of `S'` comes from: a symbol of `S` or the declared functor of an
entry. -/
def classify : {S S' : CSig} → (ds : DeclSeq S S') → {k : ℕ} → {v : Fin k → Var} →
    S'.Γ.Sym k v → S.Γ.Sym k v ⊕ Fin ds.length
  | _, _, .nil _, _, _, F => .inl F
  | _, _, .cons _ _ ds, _, _, F =>
    match ds.classify F with
    | .inr i => .inr i.succ
    | .inl (ExtSym.old G) => .inl G
    | .inl ExtSym.new => .inr (0 : Fin (ds.length + 1))

/-- The entry declaring a functor symbol, if any. -/
def symIndex (ds : DeclSeq S S') (F : S'.Γ.AnySym) : Option (Fin ds.length) :=
  (ds.classify F.2.2).getRight?

theorem classify_hom : {S S' : CSig} → (ds : DeclSeq S S') → {k : ℕ} → {v : Fin k → Var} →
    (F : S.Γ.Sym k v) → ds.classify (ds.hom.fsig.map F) = .inl F
  | _, _, .nil _, _, _, _ => rfl
  | S, _, .cons D _ ds, _, _, F => by
    have h : ds.classify ((S.extendHom D ≫ ds.hom).fsig.map F) = .inl (ExtSym.old F) :=
      classify_hom ds (ExtSym.old F)
    simp only [classify, hom_cons, h]

theorem classify_entry : {S S' : CSig} → (ds : DeclSeq S S') → (i : Fin ds.length) →
    ds.classify (ds.entry i).sym = .inr i
  | _, _, .nil _, i => i.elim0
  | S, _, .cons D _ ds, i => by
    refine Fin.cases ?_ (fun i => ?_) i
    · have h : ds.classify (ds.hom.fsig.map (S.newSym D)) = .inl ExtSym.new := classify_hom ds _
      rw [entry_cons_zero]
      simp only [classify, Entry.sym, h]
    · have h := classify_entry ds i
      simp only [classify, entry_cons_succ, h]

theorem symIndex_entry (ds : DeclSeq S S') (i : Fin ds.length) :
    ds.symIndex ⟨_, _, (ds.entry i).sym⟩ = some i := by
  simp [symIndex, classify_entry]

/-- The declared functors of different entries are different. -/
theorem entry_sym_injective {ds : DeclSeq S S'} {i i' : Fin ds.length}
    (h : (⟨_, _, (ds.entry i).sym⟩ : S'.Γ.AnySym) = ⟨_, _, (ds.entry i').sym⟩) : i = i' := by
  have := congrArg ds.symIndex h
  rwa [symIndex_entry, symIndex_entry, Option.some_inj] at this

/-- What `classify` says about a symbol. -/
def ClassifySpec (ds : DeclSeq S S') {k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) :
    S.Γ.Sym k v ⊕ Fin ds.length → Prop
  | .inl G => F = ds.hom.fsig.map G
  | .inr i => (⟨k, v, F⟩ : S'.Γ.AnySym) = ⟨_, _, (ds.entry i).sym⟩

theorem classify_spec : {S S' : CSig} → (ds : DeclSeq S S') → {k : ℕ} → {v : Fin k → Var} →
    (F : S'.Γ.Sym k v) → ds.ClassifySpec F (ds.classify F)
  | _, _, .nil _, _, _, _ => rfl
  | S, _, .cons D hD ds, k, v, F => by
    have ih := classify_spec ds F
    simp only [classify]
    generalize ds.classify F = r at ih ⊢
    rcases r with G | i
    · cases G with
      | old G => exact ih
      | new =>
        show ClassifySpec (.cons D hD ds) F (.inr (0 : Fin (ds.length + 1)))
        simp only [ClassifySpec] at ih ⊢
        rw [ih]
        rfl
    · exact ih

/-! ### Natural transformation symbols -/

/-- Where a natural transformation symbol of `S'` comes from: a symbol of `S` or the `j`-th
natural transformation of an entry. -/
def classifyNT : {S S' : CSig} → (ds : DeclSeq S S') → {k : ℕ} → S'.NT k →
    S.NT k ⊕ (Σ i : Fin ds.length, Fin (ds.entry i).D.m)
  | _, _, .nil _, _, α => .inl α
  | _, _, .cons _ _ ds, _, α =>
    match ds.classifyNT α with
    | .inr ⟨i, j⟩ => .inr ⟨i.succ, j⟩
    | .inl (ExtNT.old β) => .inl β
    | .inl (ExtNT.new j) => .inr ⟨(0 : Fin (ds.length + 1)), j⟩

/-- The entry and index declaring a natural transformation symbol, if any. -/
def ntIndex (ds : DeclSeq S S') (α : S'.AnyNT) : Option (Σ i : Fin ds.length, Fin (ds.entry i).D.m) :=
  (ds.classifyNT α.2).getRight?

theorem classifyNT_hom : {S S' : CSig} → (ds : DeclSeq S S') → {k : ℕ} → (α : S.NT k) →
    ds.classifyNT (ds.hom.nt α) = .inl α
  | _, _, .nil _, _, _ => rfl
  | S, _, .cons D _ ds, _, α => by
    have h : ds.classifyNT ((S.extendHom D ≫ ds.hom).nt α) = .inl (ExtNT.old α) :=
      classifyNT_hom ds (ExtNT.old α)
    simp only [classifyNT, hom_cons, h]

theorem classifyNT_entry : {S S' : CSig} → (ds : DeclSeq S S') → (i : Fin ds.length) →
    (j : Fin (ds.entry i).D.m) → ds.classifyNT ((ds.entry i).nt j) = .inr ⟨i, j⟩
  | _, _, .nil _, i, _ => i.elim0
  | S, _, .cons D hD ds, i, j => by
    revert j
    refine Fin.cases (fun j => ?_) (fun i j => ?_) i
    · have h : ds.classifyNT (((DeclSeq.cons D hD ds).entry 0).hom.nt
          (((DeclSeq.cons D hD ds).entry 0).S.newNT _ j)) = .inl (ExtNT.new j) :=
        classifyNT_hom ds _
      simp only [classifyNT, Entry.nt]
      rw [h]
      rfl
    · have h : ds.classifyNT (k := ((DeclSeq.cons D hD ds).entry i.succ).D.n) ((ds.entry i).nt j) =
          .inr ⟨i, j⟩ := classifyNT_entry ds i j
      simp only [classifyNT]
      rw [show ((DeclSeq.cons D hD ds).entry i.succ).nt j = (ds.entry i).nt j from rfl, h]

theorem ntIndex_entry (ds : DeclSeq S S') (i : Fin ds.length) (j : Fin (ds.entry i).D.m) :
    ds.ntIndex ⟨_, (ds.entry i).nt j⟩ = some ⟨i, j⟩ := by
  simp [ntIndex, classifyNT_entry]

/-- The declared natural transformations of different entries, or with different indices, are
different. -/
theorem entry_nt_injective {ds : DeclSeq S S'} {i i' : Fin ds.length} {j : Fin (ds.entry i).D.m}
    {j' : Fin (ds.entry i').D.m}
    (h : (⟨_, (ds.entry i).nt j⟩ : S'.AnyNT) = ⟨_, (ds.entry i').nt j'⟩) :
    (⟨i, j⟩ : Σ i : Fin ds.length, Fin (ds.entry i).D.m) = ⟨i', j'⟩ := by
  have := congrArg ds.ntIndex h
  rwa [ntIndex_entry, ntIndex_entry, Option.some_inj] at this

/-- What `classifyNT` says about a symbol. -/
def ClassifyNTSpec (ds : DeclSeq S S') {k : ℕ} (α : S'.NT k) :
    S.NT k ⊕ (Σ i : Fin ds.length, Fin (ds.entry i).D.m) → Prop
  | .inl β => α = ds.hom.nt β
  | .inr ⟨i, j⟩ => (⟨k, α⟩ : S'.AnyNT) = ⟨_, (ds.entry i).nt j⟩

theorem classifyNT_spec : {S S' : CSig} → (ds : DeclSeq S S') → {k : ℕ} → (α : S'.NT k) →
    ds.ClassifyNTSpec α (ds.classifyNT α)
  | _, _, .nil _, _, _ => rfl
  | S, _, .cons D hD ds, k, α => by
    have ih := classifyNT_spec ds α
    simp only [classifyNT]
    generalize ds.classifyNT α = r at ih ⊢
    rcases r with β | ⟨i, j⟩
    · cases β with
      | old β => exact ih
      | new j =>
        show ClassifyNTSpec (.cons D hD ds) α (.inr ⟨(0 : Fin (ds.length + 1)), j⟩)
        simp only [ClassifyNTSpec] at ih ⊢
        rw [ih]
        rfl
    · exact ih

/-! ### Factorizer symbols -/

/-- Where a factorizer symbol of `S'` comes from: a symbol of `S` or the factorizer of an
entry. -/
def classifyFac : {S S' : CSig} → (ds : DeclSeq S S') → {k m : ℕ} → S'.Fac k m →
    S.Fac k m ⊕ Fin ds.length
  | _, _, .nil _, _, _, ψ => .inl ψ
  | _, _, .cons _ _ ds, _, _, ψ =>
    match ds.classifyFac ψ with
    | .inr i => .inr i.succ
    | .inl (ExtFac.old φ) => .inl φ
    | .inl ExtFac.new => .inr (0 : Fin (ds.length + 1))

/-- The entry declaring a factorizer symbol, if any. -/
def facIndex (ds : DeclSeq S S') (ψ : S'.AnyFac) : Option (Fin ds.length) :=
  (ds.classifyFac ψ.2.2).getRight?

theorem classifyFac_hom : {S S' : CSig} → (ds : DeclSeq S S') → {k m : ℕ} → (ψ : S.Fac k m) →
    ds.classifyFac (ds.hom.fac ψ) = .inl ψ
  | _, _, .nil _, _, _, _ => rfl
  | S, _, .cons D _ ds, _, _, ψ => by
    have h : ds.classifyFac ((S.extendHom D ≫ ds.hom).fac ψ) = .inl (ExtFac.old ψ) :=
      classifyFac_hom ds (ExtFac.old ψ)
    simp only [classifyFac, hom_cons, h]

theorem classifyFac_entry : {S S' : CSig} → (ds : DeclSeq S S') → (i : Fin ds.length) →
    ds.classifyFac (ds.entry i).fac = .inr i
  | _, _, .nil _, i => i.elim0
  | S, _, .cons D _ ds, i => by
    refine Fin.cases ?_ (fun i => ?_) i
    · have h : ds.classifyFac (ds.hom.fac (S.newFac D)) = .inl ExtFac.new := classifyFac_hom ds _
      rw [entry_cons_zero]
      simp only [classifyFac, Entry.fac, h]
    · have h := classifyFac_entry ds i
      simp only [classifyFac, entry_cons_succ, h]

theorem facIndex_entry (ds : DeclSeq S S') (i : Fin ds.length) :
    ds.facIndex ⟨_, _, (ds.entry i).fac⟩ = some i := by
  simp [facIndex, classifyFac_entry]

/-- The declared factorizers of different entries are different. -/
theorem entry_fac_injective {ds : DeclSeq S S'} {i i' : Fin ds.length}
    (h : (⟨_, _, (ds.entry i).fac⟩ : S'.AnyFac) = ⟨_, _, (ds.entry i').fac⟩) : i = i' := by
  have := congrArg ds.facIndex h
  rwa [facIndex_entry, facIndex_entry, Option.some_inj] at this

/-- What `classifyFac` says about a symbol. -/
def ClassifyFacSpec (ds : DeclSeq S S') {k m : ℕ} (ψ : S'.Fac k m) :
    S.Fac k m ⊕ Fin ds.length → Prop
  | .inl φ => ψ = ds.hom.fac φ
  | .inr i => (⟨k, m, ψ⟩ : S'.AnyFac) = ⟨_, _, (ds.entry i).fac⟩

theorem classifyFac_spec : {S S' : CSig} → (ds : DeclSeq S S') → {k m : ℕ} → (ψ : S'.Fac k m) →
    ds.ClassifyFacSpec ψ (ds.classifyFac ψ)
  | _, _, .nil _, _, _, _ => rfl
  | S, _, .cons D hD ds, k, m, ψ => by
    have ih := classifyFac_spec ds ψ
    simp only [classifyFac]
    generalize ds.classifyFac ψ = r at ih ⊢
    rcases r with φ | i
    · cases φ with
      | old φ => exact ih
      | new =>
        show ClassifyFacSpec (.cons D hD ds) ψ (.inr (0 : Fin (ds.length + 1)))
        simp only [ClassifyFacSpec] at ih ⊢
        rw [ih]
        rfl
    · exact ih

end DeclSeq

end CPL
