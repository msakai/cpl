module

public import CPL.Prog.Soundness

/-!
# Sets of computable canonical elements (Hagino, Def 4.3.5, 4.3.6)

For the normalization proof (Thm 4.3.2), Hagino assigns to each `n`-ary functor `F` a function
`F̃` taking sets `C₁, …, Cₙ` of canonical elements of types `E₁, …, Eₙ` to a set of canonical
elements of `F(E₁, …, Eₙ)` (Def 4.3.5):

* for a left object `L`, `L̃(C⃗)` is the least fixed point of
  `S ↦ { αL,j ∘ c | c ∈ Ẽ_{L,j}(S, C⃗) }`;
* for a right object `R`, `R̃(C⃗)` is the greatest fixed point of
  `S ↦ { c | for every c₀ ∈ Ẽ_{R,j}({c}, C⃗), ⟨αR,j, c₀⟩ ⇒ c'' with c'' ∈ Ẽ'_{R,j}(S, C⃗) }`.

The paper states the second clause for `E_{R,j} = R` and `E_{R,j} = prod(R, E'')` only
(its footnote 3); `Ẽ_{R,j}({c}, C⃗)` is our reading of "the elements of `E_{R,j}` built around `c`"
for every productive `E_{R,j}` (`docs/deviations.md` D16).

`Ẽ` is `F̃` extended to functorial expressions (`FExp.sinterp`). The computable canonical elements of
a closed object `K` are `Ω_K = K̃` (Def 4.3.6, `DeclSeq.Omega`).

Since `F̃` is defined before its monotonicity is known, we take the fixed points of arbitrary maps
on sets (`SetFix.lfp`, `SetFix.gfp`); they are fixed points once the maps are shown monotone. The
functions `F̃` are defined along the sequence of declarations (`DeclSeq.interpFrom`), like the
productivity of the functor symbols. Every set carries its type explicitly: `F̃(K⃗, C⃗)` contains
only canonical elements of `F(K⃗)`.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

/-! ### Fixed points of arbitrary maps on sets -/

namespace SetFix

variable {α : Type*} {f g : Set α → Set α} {S : Set α}

/-- The least set closed under `f`. A fixed point when `f` is monotone. -/
def lfp (f : Set α → Set α) : Set α := ⋂₀ {S | f S ⊆ S}

/-- The union of the sets consistent with `f`. A fixed point when `f` is monotone. -/
def gfp (f : Set α → Set α) : Set α := ⋃₀ {S | S ⊆ f S}

/-- Induction. -/
theorem lfp_le (h : f S ⊆ S) : lfp f ⊆ S := Set.sInter_subset_of_mem h

/-- Coinduction. -/
theorem le_gfp (h : S ⊆ f S) : S ⊆ gfp f := Set.subset_sUnion_of_mem h

theorem map_lfp_le (hf : Monotone f) : f (lfp f) ⊆ lfp f :=
  Set.subset_sInter fun _ hS => (hf (lfp_le hS)).trans hS

theorem gfp_le_map (hf : Monotone f) : gfp f ⊆ f (gfp f) :=
  Set.sUnion_subset fun _ hS => hS.trans (hf (le_gfp hS))

theorem lfp_mono (h : ∀ S, f S ⊆ g S) : lfp f ⊆ lfp g :=
  Set.subset_sInter fun _ hS => lfp_le ((h _).trans hS)

theorem gfp_mono (h : ∀ S, f S ⊆ g S) : gfp f ⊆ gfp g :=
  Set.sUnion_subset fun _ hS => le_gfp (hS.trans (h _))

end SetFix

/-! ### Interpretations of functor symbols -/

/-- An interpretation of the functor symbols of `Γ` by functions on sets of ground expressions of
`S'`: `I F K⃗ C⃗` is meant to be a set of canonical elements of `F(K⃗)`. -/
abbrev SymInterp (S' : CSig) (Γ : FSig) : Type :=
  ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, Γ.Sym k v → (Fin k → GFExp S') → (Fin k → Set (GExp S')) →
    Set (GExp S')

/-- `Ẽ(K⃗, C⃗)`: a functorial expression read with an interpretation of its symbols. `σ` translates
the symbols to `S'`, to compute the types of the arguments. -/
def FExp.sinterp {S' : CSig} {Γ : FSig} (σ : Γ.Hom S'.Γ) (I : SymInterp S' Γ) {n : ℕ} :
    FExp Γ n → (Fin n → GFExp S') → (Fin n → Set (GExp S')) → Set (GExp S')
  | .var x, _, Cs => Cs x
  | .app F Es, Ks, Cs =>
    I F (fun j => ((Es j).rename σ).subst Ks) (fun j => sinterp σ I (Es j) Ks Cs)

theorem FExp.sinterp_rename {S' : CSig} {Γ Γ' : FSig} (τ : Γ.Hom Γ') (σ : Γ'.Hom S'.Γ)
    {I : SymInterp S' Γ'} {I' : SymInterp S' Γ}
    (hI : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : Γ.Sym k v), I (τ.map F) = I' F) {n : ℕ}
    (E : FExp Γ n) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    (E.rename τ).sinterp σ I Ks Cs = E.sinterp (τ.comp σ) I' Ks Cs := by
  induction E with
  | var x => rfl
  | app F Es ih =>
    simp only [FExp.rename_app, FExp.sinterp, ih, FExp.rename_rename, hI F]

namespace Decl

variable {S' : CSig} (red : GExp S' → GExp S' → GExp S' → Prop)
  (CE : GFExp S' → Set (GExp S')) {S : CSig} (D : Decl S.Γ) (g : S.extend D ⟶ S')
  (I : SymInterp S' S.Γ)

/-- The old symbols, translated to `S'`. -/
abbrev oldHom : S.Γ.Hom S'.Γ := (S.extendHom D ≫ g).fsig

/-- `F(K⃗)` for the declared functor `F`. -/
abbrev selfObj (Ks : Fin D.n → GFExp S') : GFExp S' := .app (g.fsig.map (S.newSym D)) Ks

/-- The map whose least fixed point is `L̃(K⃗, C⃗)`. -/
def leftStep (Ks : Fin D.n → GFExp S') (Cs : Fin D.n → Set (GExp S')) (X : Set (GExp S')) :
    Set (GExp S') :=
  {c | c ∈ CE (D.selfObj g Ks) ∧ ∃ j c₂, c = .comp (.nt (g.nt (S.newNT D j)) Ks) c₂ ∧
    c₂ ∈ (D.dom j).sinterp (D.oldHom g) I (Fin.cons (D.selfObj g Ks) Ks) (Fin.cons X Cs)}

/-- The map whose greatest fixed point is `R̃(K⃗, C⃗)`. -/
def rightStep (Ks : Fin D.n → GFExp S') (Cs : Fin D.n → Set (GExp S')) (X : Set (GExp S')) :
    Set (GExp S') :=
  {c | c ∈ CE (D.selfObj g Ks) ∧ ∀ j,
    ∀ c₀ ∈ (D.dom j).sinterp (D.oldHom g) I (Fin.cons (D.selfObj g Ks) Ks) (Fin.cons {c} Cs),
      ∃ c'', red (.nt (g.nt (S.newNT D j)) Ks) c₀ c'' ∧
        c'' ∈ (D.cod j).sinterp (D.oldHom g) I (Fin.cons (D.selfObj g Ks) Ks) (Fin.cons X Cs)}

/-- Hagino, Def 4.3.5: `F̃` for the declared functor. -/
def newInterp (Ks : Fin D.n → GFExp S') (Cs : Fin D.n → Set (GExp S')) : Set (GExp S') :=
  match D.side with
  | .left => SetFix.lfp (D.leftStep CE g I Ks Cs)
  | .right => SetFix.gfp (D.rightStep red CE g I Ks Cs)

/-- The interpretation of the symbols of `Γ ∪ {F}`. -/
def extInterp : SymInterp S' (S.extend D).Γ := fun _ _ F =>
  match F with
  | ExtSym.old F => I F
  | ExtSym.new => D.newInterp red CE g I

end Decl

namespace DeclSeq

section General

variable {S' : CSig} (red : GExp S' → GExp S' → GExp S' → Prop) (CE : GFExp S' → Set (GExp S'))

/-- The interpretation of the functor symbols declared along a sequence ending at `S'`. -/
def interpFrom : {S : CSig} → DeclSeq S S' → SymInterp S' S.Γ → SymInterp S' S'.Γ
  | _, .nil _, I => I
  | _, .cons D _ ds, I => interpFrom ds (D.extInterp red CE ds.hom I)

/-- The interpretation of the symbols of the signature extended by an entry. -/
def entryInterp : {S : CSig} → (ds : DeclSeq S S') → SymInterp S' S.Γ → (i : Fin ds.length) →
    SymInterp S' (ds.entry i).S.Γ
  | _, .nil _, _, i => i.elim0
  | _, .cons D hD ds, I, i =>
    Fin.cases (motive := fun i => SymInterp S' ((DeclSeq.cons D hD ds).entry i).S.Γ) I
      (fun i => entryInterp ds (D.extInterp red CE ds.hom I) i) i

theorem interpFrom_hom : {S : CSig} → (ds : DeclSeq S S') → (I : SymInterp S' S.Γ) →
    {k : ℕ} → {v : Fin k → Var} → (G : S.Γ.Sym k v) →
    interpFrom red CE ds I (ds.hom.fsig.map G) = I G
  | _, .nil _, _, _, _, _ => rfl
  | _, .cons D _ ds, I, _, _, G => interpFrom_hom ds (D.extInterp red CE ds.hom I) (ExtSym.old G)

theorem interpFrom_entry : {S : CSig} → (ds : DeclSeq S S') → (I : SymInterp S' S.Γ) →
    (i : Fin ds.length) → {k : ℕ} → {v : Fin k → Var} →
    (G : ((ds.entry i).S.extend (ds.entry i).D).Γ.Sym k v) →
    interpFrom red CE ds I ((ds.entry i).hom.fsig.map G) =
      (ds.entry i).D.extInterp red CE (ds.entry i).hom (entryInterp red CE ds I i) G
  | _, .nil _, _, i, _, _, _ => i.elim0
  | _, .cons D hD ds, I, i, k, v, G => by
    revert G
    refine Fin.cases (fun G => ?_) (fun i G => ?_) i
    · exact interpFrom_hom red CE ds (D.extInterp red CE ds.hom I) G
    · exact interpFrom_entry ds (D.extInterp red CE ds.hom I) i G

end General

variable {S' : CSig} (ds : DeclSeq CSig.empty S') (T : GFExp S')

/-- The canonical elements of `K`, as a set. -/
def CE (K : GFExp S') : Set (GExp S') := {c | ds.Canonical c ∧ HasType (Ctx.empty S' 0) c T K}

/-- `F̃` for every functor symbol of the final signature. -/
def symI : SymInterp S' S'.Γ :=
  interpFrom (ds.Red T) (ds.CE T) ds fun _ _ F => nomatch F

/-- `F̃` for the symbols of the signature extended by the `i`-th entry. -/
def entryI (i : Fin ds.length) : SymInterp S' (ds.entry i).S.Γ :=
  entryInterp (ds.Red T) (ds.CE T) ds (fun _ _ F => nomatch F) i

/-- `Ẽ(K⃗, C⃗)` for a functorial expression of the final signature. -/
def sem {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    Set (GExp S') :=
  E.sinterp (FSig.Hom.id _) (ds.symI T) Ks Cs

/-- Hagino, Def 4.3.6: `Ω_K`, the computable canonical elements of a closed object `K`. -/
def Omega (K : GFExp S') : Set (GExp S') := ds.sem T K Fin.elim0 Fin.elim0

variable {ds T}

/-! ### Computing `Ẽ` -/

@[simp] theorem sem_var {n : ℕ} (x : Fin n) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    ds.sem T (.var x) Ks Cs = Cs x := rfl

theorem sem_app {n k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) (Es : Fin k → FExp S'.Γ n)
    (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    ds.sem T (.app F Es) Ks Cs =
      ds.symI T F (fun j => (Es j).subst Ks) (fun j => ds.sem T (Es j) Ks Cs) := by
  simp only [sem, FExp.sinterp, FExp.rename_id]

/-- `E[F⃗]~ = Ẽ(F̃⃗)`. -/
theorem sem_subst {n m : ℕ} (E : FExp S'.Γ n) (Fs : Fin n → FExp S'.Γ m)
    (Ks : Fin m → GFExp S') (Cs : Fin m → Set (GExp S')) :
    ds.sem T (E.subst Fs) Ks Cs =
      ds.sem T E (fun y => (Fs y).subst Ks) (fun y => ds.sem T (Fs y) Ks Cs) := by
  induction E with
  | var x => rfl
  | app F Es ih => simp only [FExp.subst_app, sem_app, ih, FExp.subst_subst]

/-- `Ẽ(K⃗, C⃗)` depends only on the variables occurring in `E`. -/
theorem sem_congr {n : ℕ} (E : FExp S'.Γ n) {Ks Ks' : Fin n → GFExp S'}
    {Cs Cs' : Fin n → Set (GExp S')} (h : ∀ x, E.Occurs x → Ks x = Ks' x ∧ Cs x = Cs' x) :
    ds.sem T E Ks Cs = ds.sem T E Ks' Cs' := by
  induction E with
  | var x => exact (h x rfl).2
  | app F Es ih =>
    simp only [sem_app]
    congr 1
    · funext j
      exact FExp.subst_congr_of_occurs _ fun x hx => (h x ⟨j, hx⟩).1
    · funext j
      exact ih j fun x hx => h x ⟨j, hx⟩

theorem sem_congr_sets {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S')
    {Cs Cs' : Fin n → Set (GExp S')} (h : ∀ x, E.Occurs x → Cs x = Cs' x) :
    ds.sem T E Ks Cs = ds.sem T E Ks Cs' :=
  sem_congr E fun x hx => ⟨rfl, h x hx⟩

/-- `Ω_{E[K⃗]} = Ẽ(K⃗, Ω_{K⃗})`. -/
theorem omega_subst {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S') :
    ds.Omega T (E.subst Ks) = ds.sem T E Ks fun y => ds.Omega T (Ks y) := by
  rw [Omega, sem_subst]
  refine sem_congr E fun x _ => ⟨?_, rfl⟩
  have := FExp.subst_closed (Ks x) FExp.var Fin.elim0
  rwa [FExp.subst_var] at this

/-! ### `F̃` of the declared functor of an entry -/

theorem entryI_eq (i : Fin ds.length) {k : ℕ} {v : Fin k → Var}
    (G : (ds.entry i).S.Γ.Sym k v) :
    ds.entryI T i G = ds.symI T (((ds.entry i).D.oldHom (ds.entry i).hom).map G) :=
  (interpFrom_entry (ds.Red T) (ds.CE T) ds _ i (ExtSym.old G)).symm

/-- `Ẽ` of the translation of an expression of the signature of an entry. -/
theorem sem_entry (i : Fin ds.length) {n : ℕ} (E : FExp (ds.entry i).S.Γ n)
    (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    ds.sem T ((E.rename (ds.entry i).D.inclΓ).rename (ds.entry i).hom.fsig) Ks Cs =
      E.sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (ds.entryI T i) Ks Cs := by
  rw [sem, FExp.sinterp_rename _ _ (I' := fun _ _ F => ds.symI T ((ds.entry i).hom.fsig.map F))
    (fun _ _ _ => rfl), FExp.sinterp_rename (ds.entry i).D.inclΓ
    ((ds.entry i).hom.fsig.comp (FSig.Hom.id _))
    (I := fun _ _ F => ds.symI T ((ds.entry i).hom.fsig.map F)) (I' := ds.entryI T i)
    (fun _ _ G => (entryI_eq i G).symm)]
  rfl

theorem sem_facPremDom (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (Cs : Fin _ → Set (GExp S')) :
    ds.sem T (S'.facPremDom (ds.entry i).fac j) Ks Cs =
      ((ds.entry i).D.dom j).sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (ds.entryI T i)
        Ks Cs := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac]
  exact sem_entry i _ Ks Cs

theorem sem_facPremCod (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (Cs : Fin _ → Set (GExp S')) :
    ds.sem T (S'.facPremCod (ds.entry i).fac j) Ks Cs =
      ((ds.entry i).D.cod j).sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (ds.entryI T i)
        Ks Cs := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]
  exact sem_entry i _ Ks Cs

variable (ds T) in
/-- The map whose least fixed point is `L̃(K⃗, C⃗)`, in the final signature. -/
def leftStep (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) (X : Set (GExp S')) : Set (GExp S') :=
  {c | c ∈ ds.CE T (.app (ds.entry i).sym Ks) ∧ ∃ j c₂, c = .comp (.nt ((ds.entry i).nt j) Ks) c₂ ∧
    c₂ ∈ ds.sem T (S'.facPremDom (ds.entry i).fac j) (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (Fin.cons X Cs)}

variable (ds T) in
/-- The map whose greatest fixed point is `R̃(K⃗, C⃗)`, in the final signature. -/
def rightStep (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) (X : Set (GExp S')) : Set (GExp S') :=
  {c | c ∈ ds.CE T (.app (ds.entry i).sym Ks) ∧ ∀ j,
    ∀ c₀ ∈ ds.sem T (S'.facPremDom (ds.entry i).fac j) (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (Fin.cons {c} Cs),
      ∃ c'', ds.Red T (.nt ((ds.entry i).nt j) Ks) c₀ c'' ∧
        c'' ∈ ds.sem T (S'.facPremCod (ds.entry i).fac j)
          (Fin.cons (.app (ds.entry i).sym Ks) Ks) (Fin.cons X Cs)}

theorem symI_entry (i : Fin ds.length) :
    ds.symI T (ds.entry i).sym =
      (ds.entry i).D.newInterp (ds.Red T) (ds.CE T) (ds.entry i).hom (ds.entryI T i) :=
  interpFrom_entry (ds.Red T) (ds.CE T) ds _ i ExtSym.new

theorem symI_left {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    ds.symI T (ds.entry i).sym Ks Cs = SetFix.lfp (ds.leftStep T i Ks Cs) := by
  rw [symI_entry, Decl.newInterp]
  split
  · congr 1
    funext X
    simp only [Decl.leftStep, leftStep, sem_facPremDom]
    rfl
  · rename_i h; rw [hl] at h; cases h

theorem symI_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    ds.symI T (ds.entry i).sym Ks Cs = SetFix.gfp (ds.rightStep T i Ks Cs) := by
  rw [symI_entry, Decl.newInterp]
  split
  · rename_i h; rw [hr] at h; cases h
  · congr 1
    funext X
    simp only [Decl.rightStep, rightStep, sem_facPremDom, sem_facPremCod]
    rfl

end DeclSeq

end CPL
