module

public import CPL.Prog.Interp

/-!
# Calculable expressions and the properties of `F̃` (Hagino, Section 4.3)

* `DeclSeq.RedSys.Calc e C C'`: `e` is calculable with respect to `C → C'` (Def 4.3.7): for every `c ∈ C`,
  `⟨e, c⟩ ⇒ c'` with `c' ∈ C'`.
* `VarRel v C C'` and `ArgCalc v e C C'`: the relation between the sets, and the calculability of
  an argument, required in an argument of variance `v` (`⊆`, `⊇`, `=` and nothing for `+`, `−`,
  `⊤`, `⊥`).
* The properties of `F̃` that the normalization proof needs, for the declared functor `F` of an
  entry (`DeclSeq.RedSys.GoodAt`): `F̃` is monotonic or anti-monotonic according to the variance of `F`
  (the well-definedness part of Def 4.3.5); `F(e⃗)` maps `F̃(C⃗)` to `F̃(C⃗')` (Prop 4.3.9); and,
  for an argument in which `F` is productive, two properties used for the natural transformations
  and factorizers of right objects (Lemmas 4.3.13 and 4.3.15).

They are proved for each entry by induction on the order of the declarations, as in the paper
(`CPL/Prog/NormEntry.lean`), using the corresponding properties of functorial expressions built
from the earlier symbols (`CPL/Prog/NormExp.lean`).

Everything is stated for a reduction system `R : ds.RedSys` (CPL/Prog/Interp.lean).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

/-! ### Relations between sets, by variance -/

/-- The relation between the sets in an argument of variance `v`: `⊆` for `+`, `⊇` for `−`,
`=` for `⊤`, nothing for `⊥`. -/
def VarRel {α : Type*} : Var → Set α → Set α → Prop
  | .free, _, _ => True
  | .pos, A, B => A ⊆ B
  | .neg, A, B => B ⊆ A
  | .fixed, A, B => A = B

namespace VarRel

variable {α : Type*} {A B : Set α}

theorem refl (v : Var) (A : Set α) : VarRel v A A := by
  cases v
  exacts [subset_rfl, subset_rfl, trivial, rfl]

theorem mono : {v w : Var} → w ≤ v → VarRel v A B → VarRel w A B
  | _, .free, _, _ => trivial
  | .pos, .pos, _, h => h
  | .neg, .neg, _, h => h
  | .fixed, .pos, _, h => h ▸ subset_rfl
  | .fixed, .neg, _, h => h ▸ subset_rfl
  | .fixed, .fixed, _, h => h
  | .pos, .neg, hle, _ => absurd hle (by decide)
  | .pos, .fixed, hle, _ => absurd hle (by decide)
  | .neg, .pos, hle, _ => absurd hle (by decide)
  | .neg, .fixed, hle, _ => absurd hle (by decide)
  | .free, .pos, hle, _ => absurd hle (by decide)
  | .free, .neg, hle, _ => absurd hle (by decide)
  | .free, .fixed, hle, _ => absurd hle (by decide)

theorem neg_mul {v : Var} : VarRel (.neg * v) A B ↔ VarRel v B A := by
  cases v
  exacts [Iff.rfl, Iff.rfl, Iff.rfl, eq_comm]

@[simp] theorem pos_mul {v : Var} : VarRel (.pos * v) A B ↔ VarRel v A B := by
  rw [Var.pos_mul]

/-- For `⊤ • w` with `w ≠ ⊥`, the sets are equal. -/
theorem eq_of_fixed_mul {w : Var} (hw : w ≠ .free) (h : VarRel (.fixed * w) A B) : A = B := by
  cases w
  exacts [h, h, absurd rfl hw, h]

end VarRel

namespace DeclSeq

variable {S' : CSig}

/-- Every functor symbol in a functorial expression satisfies `P`. -/
def _root_.CPL.FExp.AllSym {Γ : FSig} (P : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, Γ.Sym k v → Prop) {n : ℕ} :
    FExp Γ n → Prop
  | .var _ => True
  | .app F Es => P F ∧ ∀ j, AllSym P (Es j)


section

variable {ds : DeclSeq CSig.empty S'}

/-! ### Every symbol comes from an entry -/

theorem sym_entry {k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) :
    ∃ i, (⟨k, v, F⟩ : S'.Γ.AnySym) = ⟨_, _, (ds.entry i).sym⟩ := by
  have h := classify_spec ds F
  revert h
  rcases ds.classify F with G | i
  · exact G.elim
  · exact fun h => ⟨i, h⟩

/-- To prove a property of a functor symbol of `S'`, prove it for the declared functor of each
entry satisfying `P`. -/
theorem sym_cases {P : Fin ds.length → Prop}
    {Q : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, S'.Γ.Sym k v → Prop}
    (h : ∀ i, P i → Q (ds.entry i).sym) {k : ℕ} {v : Fin k → Var} {F : S'.Γ.Sym k v}
    (hF : ∃ i, (⟨k, v, F⟩ : S'.Γ.AnySym) = ⟨_, _, (ds.entry i).sym⟩ ∧ P i) : Q F := by
  obtain ⟨i, hσ, hP⟩ := hF
  obtain ⟨rfl, h₁⟩ := Sigma.mk.inj_iff.mp hσ
  obtain ⟨rfl, h₂⟩ := Sigma.mk.inj_iff.mp (eq_of_heq h₁)
  cases eq_of_heq h₂
  exact h i hP

variable (ds) in
/-- `T` is a terminal object: a right object with no natural transformations, like `1`. Its only
canonical element `I[T]` is computable. -/
def IsTerminal (T : GFExp S') : Prop :=
  ∃ i Ps, (ds.entry i).D.side = .right ∧ (ds.entry i).D.m = 0 ∧ T = .app (ds.entry i).sym Ps

/-- `E` with the variable `x` kept and the others replaced by the closed objects `Ks`. -/
def closeAt {m : ℕ} (Ks : Fin m → GFExp S') (x : Fin m) : Fin m → FExp S'.Γ 1 :=
  fun y => if y = x then .var 0 else (Ks y).subst Fin.elim0

end

namespace RedSys

variable {ds : DeclSeq CSig.empty S'} (R : ds.RedSys) (T : GFExp S')

/-! ### Calculability -/

/-- Hagino, Def 4.3.7: `e` is calculable with respect to `C → C'`. -/
def Calc (e : GExp S') (C C' : Set (GExp S')) : Prop :=
  ∀ c ∈ C, ∃ c', R.red T e c c' ∧ c' ∈ C'

/-- The calculability of an argument of variance `v`: from `C` to `C'` for `+`, from `C'` to `C`
for `−`, from `C` to `C` with `C = C'` for `⊤`, nothing for `⊥`. -/
def ArgCalc : Var → GExp S' → Set (GExp S') → Set (GExp S') → Prop
  | .free, _, _, _ => True
  | .pos, e, C, C' => R.Calc T e C C'
  | .neg, e, C, C' => R.Calc T e C' C
  | .fixed, e, C, C' => C = C' ∧ R.Calc T e C C'

variable {R T}

namespace Calc

theorem id (K : GFExp S') (C : Set (GExp S')) : R.Calc T (.id K) C C :=
  fun c hc => ⟨c, R.red_id T K c, hc⟩

theorem comp {e₁ e₂ : GExp S'} {C C'' C' : Set (GExp S')} (h₂ : R.Calc T e₂ C C'')
    (h₁ : R.Calc T e₁ C'' C') : R.Calc T (.comp e₁ e₂) C C' := fun c hc =>
  let ⟨_, r₂, hc''⟩ := h₂ c hc
  let ⟨c', r₁, hc'⟩ := h₁ _ hc''
  ⟨c', R.red_comp r₂ r₁, hc'⟩

theorem mono {e : GExp S'} {C C' D D' : Set (GExp S')} (h : R.Calc T e C C') (hD : D ⊆ C)
    (hD' : C' ⊆ D') : R.Calc T e D D' := fun c hc =>
  let ⟨c', r, hc'⟩ := h c (hD hc)
  ⟨c', r, hD' hc'⟩

end Calc

namespace ArgCalc

variable {e : GExp S'} {C C' : Set (GExp S')}

theorem mono : {v w : Var} → w ≤ v → R.ArgCalc T v e C C' → R.ArgCalc T w e C C'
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

theorem neg_mul {v : Var} : R.ArgCalc T (.neg * v) e C C' ↔ R.ArgCalc T v e C' C := by
  cases v
  · exact Iff.rfl
  · exact Iff.rfl
  · exact Iff.rfl
  · exact ⟨fun ⟨h₁, h₂⟩ => ⟨h₁.symm, h₁ ▸ h₂⟩, fun ⟨h₁, h₂⟩ => ⟨h₁.symm, h₁ ▸ h₂⟩⟩

theorem id_self (v : Var) (K : GFExp S') (C : Set (GExp S')) :
    R.ArgCalc T v (.id K) C C := by
  cases v
  exacts [Calc.id K C, Calc.id K C, trivial, ⟨rfl, Calc.id K C⟩]

/-- In the direction `u = ±`, `ArgCalc` for the variance `u • w` gives the calculability from the
`u`-source to the `u`-target. -/
theorem calc_src_tgt {u : Var} (hu : u = .pos ∨ u = .neg) (h : R.ArgCalc T u e C C') :
    R.Calc T e (u.src C C') (u.tgt C C') := by
  rcases hu with rfl | rfl <;> exact h

end ArgCalc

/-! ### `F̃` contains canonical elements of `F(K⃗)` -/

theorem symI_sub_CE (i : Fin ds.length) (Ks : Fin (ds.entry i).D.n → GFExp S')
    (Cs : Fin (ds.entry i).D.n → Set (GExp S')) :
    R.symI T (ds.entry i).sym Ks Cs ⊆ R.CE T (.app (ds.entry i).sym Ks) := by
  rcases h : (ds.entry i).D.side
  · rw [symI_left h]
    exact SetFix.lfp_le fun _ hc => hc.1
  · rw [symI_right h]
    exact Set.sUnion_subset fun _ hS _ hc => (hS hc).1

/-! ### The properties of `F̃` for the declared functor of an entry -/

variable (R T)

/-- `F̃` is monotonic in the covariant arguments of `F`, anti-monotonic in the contravariant ones
(Hagino, the well-definedness part of Def 4.3.5). -/
def MonoAt (i : Fin ds.length) : Prop :=
  ∀ (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs Cs' : Fin (ds.entry i).D.n → Set (GExp S')),
    (∀ p, VarRel ((ds.entry i).D.extVar p) (Cs p) (Cs' p)) →
    R.symI T (ds.entry i).sym Ks Cs ⊆ R.symI T (ds.entry i).sym Ks Cs'

/-- Hagino, Prop 4.3.9: `F(e⃗)` is calculable with respect to `F̃(C⃗) → F̃(C⃗')` when each `eⱼ` is
calculable with respect to `Cⱼ → Cⱼ'` (or `Cⱼ' → Cⱼ`, by the variance of `F`). -/
def FunctAt (i : Fin ds.length) : Prop :=
  ∀ (es : Fin (ds.entry i).D.n → GExp S') (As Bs : Fin (ds.entry i).D.n → GFExp S')
    (Cs Cs' : Fin (ds.entry i).D.n → Set (GExp S')),
    HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) (.app (ds.entry i).sym As)
      (.app (ds.entry i).sym Bs) →
    (∀ p, R.ArgCalc T ((ds.entry i).D.extVar p) (es p) (Cs p) (Cs' p)) →
    R.Calc T (.fn (ds.entry i).sym es) (R.symI T (ds.entry i).sym As Cs)
      (R.symI T (ds.entry i).sym Bs Cs')

/-- In an argument `q` in which `F` is productive, an element of `F̃(…, C_q, …)` has a single
`q`-component `s ∈ C_q`: it belongs to `F̃(…, {s}, …)`. -/
def DecompAt (i : Fin ds.length) : Prop :=
  ∀ q, ds.productive (ds.entry i).sym q = true →
    ∀ (Ks : Fin (ds.entry i).D.n → GFExp S') (Cs : Fin (ds.entry i).D.n → Set (GExp S')),
    ∀ c₀ ∈ R.symI T (ds.entry i).sym Ks Cs,
      ∃ s ∈ Cs q, c₀ ∈ R.symI T (ds.entry i).sym Ks (Function.update Cs q {s})

/-- For `E` productive in `x`: an element of `E[ψR(e⃗) ∘ c / x]~` is taken apart by `⇝` to
`⟨ψR(e⃗), c₁⟩` with `c₁ ∈ E[c / x]~`. -/
def DestGood {m : ℕ} (E : FExp S'.Γ m) (x : Fin m) : Prop :=
  ∀ (i : Fin ds.length), (ds.entry i).D.side = .right →
    ∀ (KsR : Fin ((ds.entry i).D.n + 1) → GFExp S') (esR : Fin (ds.entry i).D.m → GExp S')
      (c : GExp S') (Ks : Fin m → GFExp S') (Cs : Fin m → Set (GExp S')),
    Ks x = .app (ds.entry i).sym (fun p => KsR p.succ) →
    ∀ c₀ ∈ R.sem T E Ks (Function.update Cs x {.comp (.fac (ds.entry i).fac KsR esR) c}),
      ∃ c₁, R.dest T i c₀ (E.subst (closeAt Ks x)) KsR esR c₁ ∧
        c₁ ∈ R.sem T E (Function.update Ks x (KsR 0)) (Function.update Cs x {c})

/-- `DestGood` is preserved by the declared functor `F` in an argument it is productive in. -/
def DestAt (i : Fin ds.length) : Prop :=
  ∀ q, ds.productive (ds.entry i).sym q = true →
    ∀ {m : ℕ} (x : Fin m) (Es : Fin (ds.entry i).D.n → FExp S'.Γ m),
      (Es q).Productive ds.productive x → R.DestGood T (Es q) x →
      (∀ k, k ≠ q → ¬ (Es k).Occurs x) → R.DestGood T (.app (ds.entry i).sym Es) x

/-- The properties of `F̃` for the declared functor of the `i`-th entry. -/
def GoodAt (i : Fin ds.length) : Prop :=
  R.MonoAt T i ∧ R.FunctAt T i ∧ R.DecompAt T i ∧ R.DestAt T i

/-- A functor symbol is the declared functor of an entry satisfying `GoodAt`. -/
def GoodSym {k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) : Prop :=
  ∃ i, (⟨k, v, F⟩ : S'.Γ.AnySym) = ⟨_, _, (ds.entry i).sym⟩ ∧ R.GoodAt T i

/-- Every functor symbol of a functorial expression satisfies `GoodAt`. -/
abbrev AllGood {n : ℕ} (E : FExp S'.Γ n) : Prop := E.AllSym (fun _ _ F => R.GoodSym T F)

end RedSys

end DeclSeq

end CPL
