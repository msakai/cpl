module

public import CPL.Prog.FullDet
public import CPL.Prog.FullSound

/-!
# Sets of computable unconditioned canonical elements (Hagino, Section 4.5)

The normalization theorem for FULL (Thm 4.5.4) is proved by Tait's method, as the one for LAZY
(Section 4.3). The sets `F̃` are defined as in Def 4.3.5 (`CPL/Prog/Interp.lean`, whose definitions
along the sequence take the reduction relation and the canonical elements as parameters), with
FULL reductions and unconditioned canonical elements (`DeclSeq.UCan`):

* `L̃(C⃗)` is the least fixed point of `S ↦ { α_{L,j} ∘ p | p ∈ Ẽ_{L,j}(S, C⃗) }`;
* `R̃(C⃗)` is the greatest fixed point of
  `S ↦ { p | for every p₀ ∈ Ẽ_{R,j}({p}, C⃗), ⟨α_{R,j}, p₀⟩ ⇒⇒ p'' with p'' ∈ Ẽ'_{R,j}(S, C⃗) }`.

The names are those of CPL/Prog/Interp.lean with an `f` (`fsymI`, `fsem`, `FOmega`, …).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} (ds : DeclSeq CSig.empty S') (T : GFExp S')

/-- The unconditioned canonical elements of `K`, as a set. -/
def UCE (K : GFExp S') : Set (GExp S') := {c | ds.UCan c ∧ HasType (Ctx.empty S' 0) c T K}

/-- `F̃` for every functor symbol of the final signature. -/
def fsymI : SymInterp S' S'.Γ :=
  interpFrom (ds.FRed T) (ds.UCE T) ds fun _ _ F => nomatch F

/-- `F̃` for the symbols of the signature extended by the `i`-th entry. -/
def fentryI (i : Fin ds.length) : SymInterp S' (ds.entry i).S.Γ :=
  entryInterp (ds.FRed T) (ds.UCE T) ds (fun _ _ F => nomatch F) i

/-- `Ẽ(K⃗, C⃗)` for a functorial expression of the final signature. -/
def fsem {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    Set (GExp S') :=
  E.sinterp (FSig.Hom.id _) (ds.fsymI T) Ks Cs

/-- Hagino, Def 4.3.6, for FULL: `Ω_K`, the computable canonical elements of a closed object `K`. -/
def FOmega (K : GFExp S') : Set (GExp S') := ds.fsem T K Fin.elim0 Fin.elim0

variable {ds T}

/-! ### Computing `Ẽ` -/

@[simp] theorem fsem_var {n : ℕ} (x : Fin n) (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    ds.fsem T (.var x) Ks Cs = Cs x := rfl

theorem fsem_app {n k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) (Es : Fin k → FExp S'.Γ n)
    (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    ds.fsem T (.app F Es) Ks Cs =
      ds.fsymI T F (fun j => (Es j).subst Ks) (fun j => ds.fsem T (Es j) Ks Cs) := by
  simp only [fsem, FExp.sinterp, FExp.rename_id]

/-- `E[F⃗]~ = Ẽ(F̃⃗)`. -/
theorem fsem_subst {n m : ℕ} (E : FExp S'.Γ n) (Fs : Fin n → FExp S'.Γ m)
    (Ks : Fin m → GFExp S') (Cs : Fin m → Set (GExp S')) :
    ds.fsem T (E.subst Fs) Ks Cs =
      ds.fsem T E (fun y => (Fs y).subst Ks) (fun y => ds.fsem T (Fs y) Ks Cs) := by
  induction E with
  | var x => rfl
  | app F Es ih => simp only [FExp.subst_app, fsem_app, ih, FExp.subst_subst]

/-- `Ẽ(K⃗, C⃗)` depends only on the variables occurring in `E`. -/
theorem fsem_congr {n : ℕ} (E : FExp S'.Γ n) {Ks Ks' : Fin n → GFExp S'}
    {Cs Cs' : Fin n → Set (GExp S')} (h : ∀ x, E.Occurs x → Ks x = Ks' x ∧ Cs x = Cs' x) :
    ds.fsem T E Ks Cs = ds.fsem T E Ks' Cs' := by
  induction E with
  | var x => exact (h x rfl).2
  | app F Es ih =>
    simp only [fsem_app]
    congr 1
    · funext j
      exact FExp.subst_congr_of_occurs _ fun x hx => (h x ⟨j, hx⟩).1
    · funext j
      exact ih j fun x hx => h x ⟨j, hx⟩

theorem fsem_congr_sets {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S')
    {Cs Cs' : Fin n → Set (GExp S')} (h : ∀ x, E.Occurs x → Cs x = Cs' x) :
    ds.fsem T E Ks Cs = ds.fsem T E Ks Cs' :=
  fsem_congr E fun x hx => ⟨rfl, h x hx⟩

/-- `Ω_{E[K⃗]} = Ẽ(K⃗, Ω_{K⃗})`. -/
theorem fomega_subst {n : ℕ} (E : FExp S'.Γ n) (Ks : Fin n → GFExp S') :
    ds.FOmega T (E.subst Ks) = ds.fsem T E Ks fun y => ds.FOmega T (Ks y) := by
  rw [FOmega, fsem_subst]
  refine fsem_congr E fun x _ => ⟨?_, rfl⟩
  have := FExp.subst_closed (Ks x) FExp.var Fin.elim0
  rwa [FExp.subst_var] at this

/-! ### `F̃` of the declared functor of an entry -/

theorem fentryI_eq (i : Fin ds.length) {k : ℕ} {v : Fin k → Var}
    (G : (ds.entry i).S.Γ.Sym k v) :
    ds.fentryI T i G = ds.fsymI T (((ds.entry i).D.oldHom (ds.entry i).hom).map G) :=
  (interpFrom_entry (ds.FRed T) (ds.UCE T) ds _ i (ExtSym.old G)).symm

/-- `Ẽ` of the translation of an expression of the signature of an entry. -/
theorem fsem_entry (i : Fin ds.length) {n : ℕ} (E : FExp (ds.entry i).S.Γ n)
    (Ks : Fin n → GFExp S') (Cs : Fin n → Set (GExp S')) :
    ds.fsem T ((E.rename (ds.entry i).D.inclΓ).rename (ds.entry i).hom.fsig) Ks Cs =
      E.sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (ds.fentryI T i) Ks Cs := by
  rw [fsem, FExp.sinterp_rename _ _ (I' := fun _ _ F => ds.fsymI T ((ds.entry i).hom.fsig.map F))
    (fun _ _ _ => rfl), FExp.sinterp_rename (ds.entry i).D.inclΓ
    ((ds.entry i).hom.fsig.comp (FSig.Hom.id _))
    (I := fun _ _ F => ds.fsymI T ((ds.entry i).hom.fsig.map F)) (I' := ds.fentryI T i)
    (fun _ _ G => (fentryI_eq i G).symm)]
  rfl

theorem fsem_facPremDom (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (Cs : Fin _ → Set (GExp S')) :
    ds.fsem T (S'.facPremDom (ds.entry i).fac j) Ks Cs =
      ((ds.entry i).D.dom j).sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (ds.fentryI T i)
        Ks Cs := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac]
  exact fsem_entry i _ Ks Cs

theorem fsem_facPremCod (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (Cs : Fin _ → Set (GExp S')) :
    ds.fsem T (S'.facPremCod (ds.entry i).fac j) Ks Cs =
      ((ds.entry i).D.cod j).sinterp ((ds.entry i).D.oldHom (ds.entry i).hom) (ds.fentryI T i)
        Ks Cs := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]
  exact fsem_entry i _ Ks Cs

variable (ds T) in
/-- The map whose least fixed point is `L̃(K⃗, C⃗)`, in the final signature. -/
def fleftStep (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) (X : Set (GExp S')) : Set (GExp S') :=
  {c | c ∈ ds.UCE T (.app (ds.entry i).sym Ks) ∧ ∃ j c₂, c = .comp (.nt ((ds.entry i).nt j) Ks) c₂ ∧
    c₂ ∈ ds.fsem T (S'.facPremDom (ds.entry i).fac j) (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (Fin.cons X Cs)}

variable (ds T) in
/-- The map whose greatest fixed point is `R̃(K⃗, C⃗)`, in the final signature. -/
def frightStep (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) (X : Set (GExp S')) : Set (GExp S') :=
  {c | c ∈ ds.UCE T (.app (ds.entry i).sym Ks) ∧ ∀ j,
    ∀ c₀ ∈ ds.fsem T (S'.facPremDom (ds.entry i).fac j) (Fin.cons (.app (ds.entry i).sym Ks) Ks)
      (Fin.cons {c} Cs),
      ∃ c'', ds.FRed T (.nt ((ds.entry i).nt j) Ks) c₀ c'' ∧
        c'' ∈ ds.fsem T (S'.facPremCod (ds.entry i).fac j)
          (Fin.cons (.app (ds.entry i).sym Ks) Ks) (Fin.cons X Cs)}

theorem fsymI_entry (i : Fin ds.length) :
    ds.fsymI T (ds.entry i).sym =
      (ds.entry i).D.newInterp (ds.FRed T) (ds.UCE T) (ds.entry i).hom (ds.fentryI T i) :=
  interpFrom_entry (ds.FRed T) (ds.UCE T) ds _ i ExtSym.new

theorem fsymI_left {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    ds.fsymI T (ds.entry i).sym Ks Cs = SetFix.lfp (ds.fleftStep T i Ks Cs) := by
  rw [fsymI_entry, Decl.newInterp]
  split
  · congr 1
    funext X
    simp only [Decl.leftStep, fleftStep, fsem_facPremDom]
    rfl
  · rename_i h; rw [hl] at h; cases h

theorem fsymI_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    ds.fsymI T (ds.entry i).sym Ks Cs = SetFix.gfp (ds.frightStep T i Ks Cs) := by
  rw [fsymI_entry, Decl.newInterp]
  split
  · rename_i h; rw [hr] at h; cases h
  · congr 1
    funext X
    simp only [Decl.rightStep, frightStep, fsem_facPremDom, fsem_facPremCod]
    rfl

end DeclSeq

end CPL
