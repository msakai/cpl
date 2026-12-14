module

public import CPL.Prog.NormProd

/-!
# Every declared functor has the properties of `F̃` (Hagino, Section 4.3)

For a computable sequence of declarations whose `T` is a terminal object, the declared functor of
every entry satisfies `DeclSeq.GoodAt` (`DeclSeq.goodAt`). As in the paper, the proof is by
induction on the order of the declarations: the expressions `Eⱼ`, `Eⱼ'` of a declaration only use
the functors declared before it (`DeclSeq.entry_sym_lt`).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

theorem FExp.allSym_rename {Γ Γ' : FSig} (σ : Γ.Hom Γ')
    (P : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, Γ'.Sym k v → Prop) {n : ℕ} (E : FExp Γ n) :
    (E.rename σ).AllSym P ↔ E.AllSym (fun _ _ F => P (σ.map F)) := by
  induction E with
  | var x => exact Iff.rfl
  | app F Es ih =>
    simp only [FExp.rename_app, FExp.AllSym, ih]

theorem FExp.allSym_of_forall {Γ : FSig} {P : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, Γ.Sym k v → Prop}
    (h : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : Γ.Sym k v), P F) {n : ℕ} (E : FExp Γ n) :
    E.AllSym P := by
  induction E with
  | var x => trivial
  | app F Es ih => exact ⟨h F, ih⟩

namespace DeclSeq

/-- The functor symbols of the signature extended by an entry are those of the initial signature
and the declared functors of the earlier entries. -/
theorem entry_sym_lt : {S S' : CSig} → (ds : DeclSeq S S') → (i : Fin ds.length) →
    {k : ℕ} → {v : Fin k → Var} → (G : (ds.entry i).S.Γ.Sym k v) →
    (∃ G₀ : S.Γ.Sym k v,
      ((ds.entry i).D.oldHom (ds.entry i).hom).map G = ds.hom.fsig.map G₀) ∨
    ∃ i', i' < i ∧ (⟨k, v, ((ds.entry i).D.oldHom (ds.entry i).hom).map G⟩ : S'.Γ.AnySym) =
      ⟨_, _, (ds.entry i').sym⟩
  | _, _, .nil _, i, _, _, _ => i.elim0
  | _, _, .cons D hD ds, i, k, v, G => by
    revert G
    refine Fin.cases (fun G => .inl ⟨G, rfl⟩) (fun i G => ?_) i
    rcases entry_sym_lt ds i G with ⟨G₀, h⟩ | ⟨i', hlt, h⟩
    · cases G₀ with
      | old G₁ => exact .inl ⟨G₁, h⟩
      | new =>
        refine .inr ⟨0, Fin.succ_pos _, ?_⟩
        simp only [entry_cons_succ] at h ⊢
        rw [h]
        rfl
    · exact .inr ⟨i'.succ, Fin.succ_lt_succ_iff.2 hlt, h⟩

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-- If the earlier entries satisfy `GoodAt`, the symbols of `Eⱼ`, `Eⱼ'` of an entry do. -/
theorem allGood_facPrem {i : Fin ds.length} (h : ∀ i', i' < i → ds.GoodAt T i')
    (j : Fin (ds.entry i).D.m) :
    ds.AllGood T (S'.facPremDom (ds.entry i).fac j) ∧
      ds.AllGood T (S'.facPremCod (ds.entry i).fac j) := by
  have hG : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (G : (ds.entry i).S.Γ.Sym k v),
      ds.GoodSym T (((ds.entry i).D.oldHom (ds.entry i).hom).map G) := fun _ _ G => by
    rcases entry_sym_lt ds i G with ⟨G₀, -⟩ | ⟨i', hlt, hσ⟩
    · exact G₀.elim
    · exact ⟨i', hσ, h i' hlt⟩
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac, (ds.entry i).hom.facPremCod_fac]
  constructor <;>
  · refine (FExp.allSym_rename _ _ _).2 ((FExp.allSym_rename _ _ _).2 ?_)
    exact FExp.allSym_of_forall (fun _ _ G => hG G) _

/-- Every declared functor has the properties of `F̃` used in the normalization proof. -/
theorem goodAt (hC : ds.Computable) (hT : ds.IsTerminal T) (i : Fin ds.length) :
    ds.GoodAt T i := by
  suffices h : ∀ n, ∀ i : Fin ds.length, i.val = n → ds.GoodAt T i from h _ i rfl
  intro n
  induction n using Nat.strong_induction_on with
  | _ n ih =>
  intro i hn
  have hprev := allGood_facPrem (T := T) fun i' hlt => ih i'.val (hn ▸ hlt) i' rfl
  refine ⟨monoAt hprev, ?_, decompAt hprev, destAt hprev hC hT⟩
  rcases hs : (ds.entry i).D.side
  · exact functAt_left hprev hC hs
  · exact functAt_right hprev hC hs

/-- Every functorial expression of the final signature is built from symbols satisfying
`GoodAt`. -/
theorem allGood (hC : ds.Computable) (hT : ds.IsTerminal T) {n : ℕ} (E : FExp S'.Γ n) :
    ds.AllGood T E :=
  FExp.allSym_of_forall (fun _ _ F =>
    let ⟨i, h⟩ := sym_entry F
    ⟨i, h, goodAt hC hT i⟩) E

end DeclSeq

end CPL
