module

public import CPL.Prog.FInterp
public import CPL.Prog.NormBasic

/-!
# Calculable expressions and the properties of `F̃` for FULL

The definitions of CPL/Prog/NormBasic.lean, for FULL reductions and unconditioned canonical
elements: `DeclSeq.FCalc` (Def 4.3.7), `FArgCalc`, and the properties `DeclSeq.FGoodAt` of `F̃` for
the declared functor of an entry. `VarRel`, `closeAt`, `FExp.AllSym` and `DeclSeq.IsTerminal` are
those of CPL/Prog/NormBasic.lean.

`DeclSeq.ucan_fred_id`: an unconditioned canonical element `p : T → K` reduces to itself on
`I[T]`. FULL evaluates elements again (FULL-C-FACT stores `eⱼ ∘ E_{C,j}[p/C]`); this is what makes
the elements of `F̃` calculable as expressions (`docs/deviations.md` D19).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq


variable {S' : CSig} (ds : DeclSeq CSig.empty S') (T : GFExp S')

/-! ### Calculability -/

/-- Hagino, Def 4.3.7, for FULL: `e` is calculable with respect to `C → C'`. -/
def FCalc (e : GExp S') (C C' : Set (GExp S')) : Prop :=
  ∀ c ∈ C, ∃ c', ds.FRed T e c c' ∧ c' ∈ C'

/-- The calculability of an argument of variance `v`: from `C` to `C'` for `+`, from `C'` to `C`
for `−`, from `C` to `C` with `C = C'` for `⊤`, nothing for `⊥`. -/
def FArgCalc : Var → GExp S' → Set (GExp S') → Set (GExp S') → Prop
  | .free, _, _, _ => True
  | .pos, e, C, C' => ds.FCalc T e C C'
  | .neg, e, C, C' => ds.FCalc T e C' C
  | .fixed, e, C, C' => C = C' ∧ ds.FCalc T e C C'

variable {ds T}

namespace FCalc

theorem id (K : GFExp S') (C : Set (GExp S')) : ds.FCalc T (.id K) C C :=
  fun c hc => ⟨c, .ident K c, hc⟩

theorem comp {e₁ e₂ : GExp S'} {C C'' C' : Set (GExp S')} (h₂ : ds.FCalc T e₂ C C'')
    (h₁ : ds.FCalc T e₁ C'' C') : ds.FCalc T (.comp e₁ e₂) C C' := fun c hc =>
  let ⟨_, r₂, hc''⟩ := h₂ c hc
  let ⟨c', r₁, hc'⟩ := h₁ _ hc''
  ⟨c', .comp r₂ r₁, hc'⟩

theorem mono {e : GExp S'} {C C' D D' : Set (GExp S')} (h : ds.FCalc T e C C') (hD : D ⊆ C)
    (hD' : C' ⊆ D') : ds.FCalc T e D D' := fun c hc =>
  let ⟨c', r, hc'⟩ := h c (hD hc)
  ⟨c', r, hD' hc'⟩

end FCalc

namespace FArgCalc

variable {e : GExp S'} {C C' : Set (GExp S')}

theorem mono : {v w : Var} → w ≤ v → ds.FArgCalc T v e C C' → ds.FArgCalc T w e C C'
  | _, .free, _, _ => trivial
  | .pos, .pos, _, h => h
  | .neg, .neg, _, h => h
  | .fixed, .pos, _, h => h.2
  | .fixed, .neg, _, h => h.1 ▸ h.2
  | .fixed, .fixed, _, h => h
  | .pos, .neg, hle, _ => absurd hle (by decide)
  | .pos, .fixed, hle, _ => absurd hle (by decide)
  | .neg, .pos, hle, _ => absurd hle (by decide)
  | .neg, .fixed, hle, _ => absurd hle (by decide)
  | .free, .pos, hle, _ => absurd hle (by decide)
  | .free, .neg, hle, _ => absurd hle (by decide)
  | .free, .fixed, hle, _ => absurd hle (by decide)

theorem neg_mul {v : Var} : ds.FArgCalc T (.neg * v) e C C' ↔ ds.FArgCalc T v e C' C := by
  cases v
  · exact Iff.rfl
  · exact Iff.rfl
  · exact Iff.rfl
  · exact ⟨fun ⟨h₁, h₂⟩ => ⟨h₁.symm, h₁ ▸ h₂⟩, fun ⟨h₁, h₂⟩ => ⟨h₁.symm, h₁ ▸ h₂⟩⟩

theorem id_self (v : Var) (K : GFExp S') (C : Set (GExp S')) :
    ds.FArgCalc T v (.id K) C C := by
  cases v
  exacts [FCalc.id K C, FCalc.id K C, trivial, ⟨rfl, FCalc.id K C⟩]

/-- In the direction `u = ±`, `FArgCalc` for the variance `u • w` gives the calculability from the
`u`-source to the `u`-target. -/
theorem calc_src_tgt {u : Var} (hu : u = .pos ∨ u = .neg) (h : ds.FArgCalc T u e C C') :
    ds.FCalc T e (u.src C C') (u.tgt C C') := by
  rcases hu with rfl | rfl <;> exact h

end FArgCalc


/-! ### `F̃` contains canonical elements of `F(K⃗)` -/

theorem fsymI_sub_UCE (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    ds.fsymI T (ds.entry i).sym Ks Cs ⊆ ds.UCE T (.app (ds.entry i).sym Ks) := by
  rcases h : (ds.entry i).D.side
  · rw [fsymI_left h]
    exact SetFix.lfp_le fun _ hc => hc.1
  · rw [fsymI_right h]
    exact Set.sUnion_subset fun _ hS _ hc => (hS hc).1

/-! ### The properties of `F̃` for the declared functor of an entry -/

variable (ds T)

/-- `F̃` is monotonic in the covariant arguments of `F`, anti-monotonic in the contravariant ones
(Hagino, the well-definedness part of Def 4.3.5). -/
def FMonoAt (i : Fin ds.length) : Prop :=
  ∀ (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs Cs' : Fin (ds.entry i).D.n → Set (GExp S')),
    (∀ p, VarRel ((ds.entry i).D.extVar p) (Cs p) (Cs' p)) →
    ds.fsymI T (ds.entry i).sym Ks Cs ⊆ ds.fsymI T (ds.entry i).sym Ks Cs'

/-- Hagino, Prop 4.3.9, for FULL: `F(e⃗)` is calculable with respect to `F̃(C⃗) → F̃(C⃗')` when
each `eⱼ` is calculable with respect to `Cⱼ → Cⱼ'` (or `Cⱼ' → Cⱼ`, by the variance of `F`). -/
def FFunctAt (i : Fin ds.length) : Prop :=
  ∀ (es : Fin (ds.entry i).D.n → GExp S') (As Bs : Fin (ds.entry i).D.n → GFExp S')
    (Cs Cs' : Fin (ds.entry i).D.n → Set (GExp S')),
    HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) (.app (ds.entry i).sym As)
      (.app (ds.entry i).sym Bs) →
    (∀ p, ds.FArgCalc T ((ds.entry i).D.extVar p) (es p) (Cs p) (Cs' p)) →
    ds.FCalc T (.fn (ds.entry i).sym es) (ds.fsymI T (ds.entry i).sym As Cs)
      (ds.fsymI T (ds.entry i).sym Bs Cs')

/-- In an argument `q` in which `F` is productive, an element of `F̃(…, C_q, …)` has a single
`q`-component `s ∈ C_q`: it belongs to `F̃(…, {s}, …)`. -/
def FDecompAt (i : Fin ds.length) : Prop :=
  ∀ q, ds.productive (ds.entry i).sym q = true →
    ∀ (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')),
    ∀ c₀ ∈ ds.fsymI T (ds.entry i).sym Ks Cs,
      ∃ s ∈ Cs q, c₀ ∈ ds.fsymI T (ds.entry i).sym Ks (Function.update Cs q {s})

/-- For `E` productive in `x`: an element of `E[ψR(e⃗) ∘ c / x]~` is taken apart by `⇝⇝` to
`⟨ψR(e⃗), c₁⟩` with `c₁ ∈ E[c / x]~`. -/
def FDestGood {m : ℕ} (E : FExp S'.Γ m) (x : Fin m) : Prop :=
  ∀ (i : Fin ds.length), (ds.entry i).D.side = .right →
    ∀ (KsR : Fin ((ds.entry i).D.n + 1) → GFExp S') (esR : Fin (ds.entry i).D.m → GExp S')
      (c : GExp S') (Ks : Fin m → GFExp S') (Cs : Fin m → Set (GExp S')),
    Ks x = .app (ds.entry i).sym (fun p => KsR p.succ) →
    ∀ c₀ ∈ ds.fsem T E Ks (Function.update Cs x {.comp (.fac (ds.entry i).fac KsR esR) c}),
      ∃ c₁, ds.FDest T i c₀ (E.subst (closeAt Ks x)) KsR esR c₁ ∧
        c₁ ∈ ds.fsem T E (Function.update Ks x (KsR 0)) (Function.update Cs x {c})

/-- `FDestGood` is preserved by the declared functor `F` in an argument it is productive in. -/
def FDestAt (i : Fin ds.length) : Prop :=
  ∀ q, ds.productive (ds.entry i).sym q = true →
    ∀ {m : ℕ} (x : Fin m) (Es : Fin (ds.entry i).D.n → FExp S'.Γ m),
      (Es q).Productive ds.productive x → ds.FDestGood T (Es q) x →
      (∀ k, k ≠ q → ¬ (Es k).Occurs x) → ds.FDestGood T (.app (ds.entry i).sym Es) x

/-- The properties of `F̃` for the declared functor of the `i`-th entry. -/
def FGoodAt (i : Fin ds.length) : Prop :=
  ds.FMonoAt T i ∧ ds.FFunctAt T i ∧ ds.FDecompAt T i ∧ ds.FDestAt T i

/-- A functor symbol is the declared functor of an entry satisfying `FGoodAt`. -/
def FGoodSym {k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) : Prop :=
  ∃ i, (⟨k, v, F⟩ : S'.Γ.AnySym) = ⟨_, _, (ds.entry i).sym⟩ ∧ ds.FGoodAt T i

/-- Every functor symbol of a functorial expression satisfies `FGoodAt`. -/
abbrev FAllGood {n : ℕ} (E : FExp S'.Γ n) : Prop := E.AllSym (fun _ _ F => ds.FGoodSym T F)



variable {ds T}

/-- An unconditioned canonical element `p : T → K` reduces to itself on `I[T]`. -/
theorem ucan_fred_id {p : GExp S'} (hp : ds.UCan p) {K : GFExp S'}
    (ht : HasType (Ctx.empty S' 0) p T K) : ds.FRed T p (.id T) p := by
  induction hp generalizing K with
  | id K' =>
    obtain ⟨rfl, -⟩ := HasType.unique (.id K') ht
    exact .ident _ _
  | nt hl j Ks _ ih => exact .comp (ih ht.comp_inv.2) (.lnat hl j Ks _)
  | rfac hr hu Ks es _ ih => exact .comp (ih ht.comp_inv.2) (.rfact hr hu Ks es _)
  | @cfac i hu Ks es K₀ _ ih =>
    obtain ⟨hψ, hid⟩ := ht.comp_inv
    obtain ⟨rfl, hK₀⟩ := HasType.unique (.id K₀) hid
    have hdom : (AExp.type (Ctx.empty S' 0) (.fac (ds.entry i).fac Ks es)).1 = Ks 0 := by
      simp only [AExp.type]
      exact facDom_entry hu.1 Ks
    have hKs0 : Ks 0 = K₀ := (hK₀.trans hdom).symm
    have hes := hψ.fac_inv'
    have h := FRed.cfact (ds := ds) (T := K₀) hu (Ks := Ks) (es := es) (es' := es) (p := .id K₀)
      (fun k hk => ih k hk (by
        have := hes k
        rw [FExp.isVar_iff.1 hk] at this
        rw [← hKs0]
        exact this))
      (fun _ _ => rfl)
    have hKs : (Fin.cons K₀ fun q => Ks q.succ : Fin _ → GFExp S') = Ks := by
      rw [← hKs0]; exact Fin.cons_self_tail Ks
    rw [hKs] at h
    exact .comp (.ident _ _) h

end DeclSeq

end CPL
