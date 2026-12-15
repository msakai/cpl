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
a closed object `K` are `Ω_K = K̃` (Def 4.3.6, `DeclSeq.RedSys.Omega`).

Since `F̃` is defined before its monotonicity is known, we take the fixed points of arbitrary maps
on sets (`SetFix.lfp`, `SetFix.gfp`); they are fixed points once the maps are shown monotone. The
functions `F̃` are defined along the sequence of declarations (`DeclSeq.interpFrom`), like the
productivity of the functor symbols. Every set carries its type explicitly: `F̃(K⃗, C⃗)` contains
only canonical elements of `F(K⃗)`.

The construction, and most of the normalization proof (Sections 4.3 and 4.5), is stated for a
reduction system `R : ds.RedSys`: a reduction relation with its canonical elements and
destructuring, and the rules shared by LAZY and FULL. LAZY is `DeclSeq.lazy`; FULL is
`DeclSeq.full` (CPL/Prog/FNormBasic.lean).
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

/-! ### Reduction systems -/

variable {S' : CSig} in
/-- The data Tait's method (Section 4.3) is parameterized by: a reduction relation
`red T e c c'` (`⟨e, c⟩ ⇒ c'` for elements `c : T → _`), the canonical elements it produces, and
the destructuring `⇝` of the rule R-NAT used by the reductions of right objects. LAZY
(`DeclSeq.lazy`: `Red`, `Dest`, `Canonical`) and FULL (`DeclSeq.full`: `FRed`, `FDest`, `UCan`)
are instances. The sets `F̃`, calculability and the properties of `F̃` that only need the rules
I-RED and C-RED are defined and proved once for every instance. -/
structure RedSys (ds : DeclSeq CSig.empty S') where
  /-- `⟨e, c⟩ ⇒ c'`, for elements `c : T → _`. -/
  red : GFExp S' → GExp S' → GExp S' → GExp S' → Prop
  /-- The canonical elements. -/
  can : GExp S' → Prop
  /-- `⟨c, E, R⟩ ⇝ ⟨ψR[Ks](e⃗), c''⟩`, for elements `c : T → _`. -/
  dest : GFExp S' → (i : Fin ds.length) → GExp S' → FExp S'.Γ 1 →
    (Fin ((ds.entry i).D.n + 1) → GFExp S') → (Fin (ds.entry i).D.m → GExp S') → GExp S' → Prop
  /-- IDENT. -/
  red_id (T K : GFExp S') (c : GExp S') : red T (.id K) c c
  /-- COMP. -/
  red_comp {T : GFExp S'} {e₁ e₂ c c'' c' : GExp S'} :
    red T e₂ c c'' → red T e₁ c'' c' → red T (.comp e₁ e₂) c c'
  /-- L-NAT. -/
  red_lnat (T : GFExp S') {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (j : Fin (ds.entry i).D.m) (Ks : Fin (ds.entry i).D.n → GFExp S') (c : GExp S') :
    red T (.nt ((ds.entry i).nt j) Ks) c (.comp (.nt ((ds.entry i).nt j) Ks) c)
  /-- L-FACT. -/
  red_lfact {T : GFExp S'} {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    {Ks : Fin ((ds.entry i).D.n + 1) → GFExp S'} {es : Fin (ds.entry i).D.m → GExp S'}
    {j : Fin (ds.entry i).D.m} {Ks' : Fin (ds.entry i).D.n → GFExp S'} {c c' : GExp S'} :
    red T ((ds.entry i).lfactArg Ks es j) c c' →
    red T (.fac (ds.entry i).fac Ks es) (.comp (.nt ((ds.entry i).nt j) Ks') c) c'
  /-- FN. -/
  red_fn {T : GFExp S'} {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'}
    {c c' : GExp S'} : red T ((ds.entry i).fnExpand es) c c' → red T (.fn (ds.entry i).sym es) c c'
  /-- `⟨ψR(e⃗) ∘ c, Y, R⟩ ⇝ ⟨ψR(e⃗), c⟩`. -/
  dest_var (T : GFExp S') (i : Fin ds.length) (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S')
    (es : Fin (ds.entry i).D.m → GExp S') (c : GExp S') :
    dest T i (.comp (.fac (ds.entry i).fac Ks es) c) (.var 0) Ks es c
  /-- `I` is canonical. -/
  can_id (K : GFExp S') : can (.id K)
  /-- `α_{L,j} ∘ c` is canonical for a canonical `c`. -/
  can_lnat {i : Fin ds.length} (hl : (ds.entry i).D.side = .left) (j : Fin (ds.entry i).D.m)
    (Ks : Fin (ds.entry i).D.n → GFExp S') {c : GExp S'} :
    can c → can (.comp (.nt ((ds.entry i).nt j) Ks) c)
  /-- Thm 4.3.1 (and its FULL version): reductions of a computable sequence give canonical
  elements of the right type. -/
  sound {T : GFExp S'} {e c c' : GExp S'} {K : GFExp S'} : ds.Computable → red T e c c' → can c →
    (AExp.comp e c).IsElement T K → can c' ∧ c'.IsElement T K

variable {S' : CSig} (ds : DeclSeq CSig.empty S') in
/-- LAZY reduction (Def 4.2.1) and canonical elements (Def 4.2.6) as a reduction system. -/
abbrev lazy : ds.RedSys where
  red := ds.Red
  can := ds.Canonical
  dest := ds.Dest
  red_id _ K c := .ident K c
  red_comp := .comp
  red_lnat _ _ hl j Ks c := .lnat hl j Ks c
  red_lfact hl := .lfact hl
  red_fn := .fn
  dest_var _ := .var
  can_id := .id
  can_lnat {i} hl j _ _ hc := .nt ⟨i, j, hl, rfl⟩ hc
  sound hC h hc ht := (Red.sound hC h hc ht).1

namespace RedSys

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} (R : ds.RedSys) (T : GFExp S')

/-- The canonical elements of `K` (of type `T → K`), as a set. -/
def CE (K : GFExp S') : Set (GExp S') := {c | R.can c ∧ HasType (Ctx.empty S' 0) c T K}

/-- `F̃` for every functor symbol of the final signature. -/
def symI : SymInterp S' S'.Γ :=
  interpFrom (R.red T) (R.CE T) ds fun _ _ F => nomatch F

/-- `F̃` for the symbols of the signature extended by the `i`-th entry. -/
def entryI (i : Fin ds.length) : SymInterp S' (ds.entry i).S.Γ :=
  entryInterp (R.red T) (R.CE T) ds (fun _ _ F => nomatch F) i

/-- `Ẽ(K⃗, C⃗)` for a functorial expression of the final signature. -/
def sem {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    Set (GExp S') :=
  E.sinterp (FSig.Hom.id _) (R.symI T) Ks Cs

/-- Hagino, Def 4.3.6: `Ω_K`, the computable canonical elements of a closed object `K`. -/
def Omega (K : GFExp S') : Set (GExp S') := R.sem T K Fin.elim0 Fin.elim0

variable {R T}

/-! ### Computing `Ẽ` -/

@[simp] theorem sem_var {n : ℕ} (x : Fin n) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    R.sem T (.var x) Ks Cs = Cs x := rfl

theorem sem_app {n k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) (Es : Fin k → FExp S'.Γ n)
    (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    R.sem T (.app F Es) Ks Cs =
      R.symI T F (fun j => (Es j).subst Ks) (fun j => R.sem T (Es j) Ks Cs) := by
  simp only [sem, FExp.sinterp, FExp.rename_id]

/-- `E[F⃗]~ = Ẽ(F̃⃗)`. -/
theorem sem_subst {n m : ℕ} (E : FExp S'.Γ n) (Fs : Fin n → FExp S'.Γ m)
    (Ks : Fin m → GFExp S') (Cs : Fin m → Set (GExp S')) :
    R.sem T (E.subst Fs) Ks Cs =
      R.sem T E (fun y => (Fs y).subst Ks) (fun y => R.sem T (Fs y) Ks Cs) := by
  induction E with
  | var x => rfl
  | app F Es ih => simp only [FExp.subst_app, sem_app, ih, FExp.subst_subst]

/-- `Ẽ(K⃗, C⃗)` depends only on the variables occurring in `E`. -/
theorem sem_congr {n : ℕ} (E : FExp S'.Γ n) {Ks Ks' : Fin n → GFExp S'}
    {Cs Cs' : Fin n → Set (GExp S')} (h : ∀ x, E.Occurs x → Ks x = Ks' x ∧ Cs x = Cs' x) :
    R.sem T E Ks Cs = R.sem T E Ks' Cs' := by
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
    R.sem T E Ks Cs = R.sem T E Ks Cs' :=
  sem_congr E fun x hx => ⟨rfl, h x hx⟩

/-- `Ω_{E[K⃗]} = Ẽ(K⃗, Ω_{K⃗})`. -/
theorem omega_subst {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S') :
    R.Omega T (E.subst Ks) = R.sem T E Ks fun y => R.Omega T (Ks y) := by
  rw [Omega, sem_subst]
  refine sem_congr E fun x _ => ⟨?_, rfl⟩
  have := FExp.subst_closed (Ks x) FExp.var Fin.elim0
  rwa [FExp.subst_var] at this

/-! ### `F̃` of the declared functor of an entry -/

theorem entryI_eq (i : Fin ds.length) {k : ℕ} {v : Fin k → Var}
    (G : (ds.entry i).S.Γ.Sym k v) :
    R.entryI T i G = R.symI T (((ds.entry i).D.oldHom (ds.entry i).hom).map G) :=
  (interpFrom_entry (R.red T) (R.CE T) ds _ i (ExtSym.old G)).symm

/-- `Ẽ` of the translation of an expression of the signature of an entry. -/
theorem sem_entry (i : Fin ds.length) {n : ℕ} (E : FExp (ds.entry i).S.Γ n)
    (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    R.sem T ((E.rename (ds.entry i).D.inclΓ).rename (ds.entry i).hom.fsig) Ks Cs =
      E.sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (R.entryI T i) Ks Cs := by
  rw [sem, FExp.sinterp_rename _ _ (I' := fun _ _ F => R.symI T ((ds.entry i).hom.fsig.map F))
    (fun _ _ _ => rfl), FExp.sinterp_rename (ds.entry i).D.inclΓ
    ((ds.entry i).hom.fsig.comp (FSig.Hom.id _))
    (I := fun _ _ F => R.symI T ((ds.entry i).hom.fsig.map F)) (I' := R.entryI T i)
    (fun _ _ G => (entryI_eq i G).symm)]
  rfl

theorem sem_facPremDom (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (Cs : Fin _ → Set (GExp S')) :
    R.sem T (S'.facPremDom (ds.entry i).fac j) Ks Cs =
      ((ds.entry i).D.dom j).sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (R.entryI T i)
        Ks Cs := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac]
  exact sem_entry i _ Ks Cs

theorem sem_facPremCod (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (Cs : Fin _ → Set (GExp S')) :
    R.sem T (S'.facPremCod (ds.entry i).fac j) Ks Cs =
      ((ds.entry i).D.cod j).sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (R.entryI T i)
        Ks Cs := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]
  exact sem_entry i _ Ks Cs

variable (R T) in
/-- The map whose least fixed point is `L̃(K⃗, C⃗)`, in the final signature. -/
def leftStep (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) (X : Set (GExp S')) : Set (GExp S') :=
  {c | c ∈ R.CE T (.app (ds.entry i).sym Ks) ∧ ∃ j c₂, c = .comp (.nt ((ds.entry i).nt j) Ks) c₂ ∧
    c₂ ∈ R.sem T (S'.facPremDom (ds.entry i).fac j) (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (Fin.cons X Cs)}

variable (R T) in
/-- The map whose greatest fixed point is `R̃(K⃗, C⃗)`, in the final signature. -/
def rightStep (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) (X : Set (GExp S')) : Set (GExp S') :=
  {c | c ∈ R.CE T (.app (ds.entry i).sym Ks) ∧ ∀ j,
    ∀ c₀ ∈ R.sem T (S'.facPremDom (ds.entry i).fac j) (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (Fin.cons {c} Cs),
      ∃ c'', R.red T (.nt ((ds.entry i).nt j) Ks) c₀ c'' ∧
        c'' ∈ R.sem T (S'.facPremCod (ds.entry i).fac j)
          (Fin.cons (.app (ds.entry i).sym Ks) Ks) (Fin.cons X Cs)}

theorem symI_entry (i : Fin ds.length) :
    R.symI T (ds.entry i).sym =
      (ds.entry i).D.newInterp (R.red T) (R.CE T) (ds.entry i).hom (R.entryI T i) :=
  interpFrom_entry (R.red T) (R.CE T) ds _ i ExtSym.new

theorem symI_left {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    R.symI T (ds.entry i).sym Ks Cs = SetFix.lfp (R.leftStep T i Ks Cs) := by
  rw [symI_entry, Decl.newInterp]
  split
  · congr 1
    funext X
    simp only [Decl.leftStep, leftStep, sem_facPremDom]
    rfl
  · rename_i h; rw [hl] at h; cases h

theorem symI_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    R.symI T (ds.entry i).sym Ks Cs = SetFix.gfp (R.rightStep T i Ks Cs) := by
  rw [symI_entry, Decl.newInterp]
  split
  · rename_i h; rw [hr] at h; cases h
  · congr 1
    funext X
    simp only [Decl.rightStep, rightStep, sem_facPremDom, sem_facPremCod]
    rfl

end RedSys

end DeclSeq

end CPL
