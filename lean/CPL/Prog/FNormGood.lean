module

public import CPL.Prog.FNormProd
public import CPL.Prog.NormGood

/-!
# Every declared functor has the properties of `F̃`, for FULL

As CPL/Prog/NormGood.lean: by induction on the order of the declarations, the declared functor of
every entry satisfies `DeclSeq.FGoodAt` (`DeclSeq.fgoodAt`).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-- If the earlier entries satisfy `FGoodAt`, the symbols of `Eⱼ`, `Eⱼ'` of an entry do. -/
theorem fallGood_facPrem {i : Fin ds.length} (h : ∀ i', i' < i → ds.FGoodAt T i')
    (j : Fin (ds.entry i).D.m) :
    ds.FAllGood T (S'.facPremDom (ds.entry i).fac j) ∧
      ds.FAllGood T (S'.facPremCod (ds.entry i).fac j) := by
  have hG : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (G : (ds.entry i).S.Γ.Sym k v),
      ds.FGoodSym T (((ds.entry i).D.oldHom (ds.entry i).hom).map G) := fun _ _ G => by
    rcases entry_sym_lt ds i G with ⟨G₀, -⟩ | ⟨i', hlt, hσ⟩
    · exact G₀.elim
    · exact ⟨i', hσ, h i' hlt⟩
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac, (ds.entry i).hom.facPremCod_fac]
  constructor <;>
  · refine (FExp.allSym_rename _ _ _).2 ((FExp.allSym_rename _ _ _).2 ?_)
    exact FExp.allSym_of_forall (fun _ _ G => hG G) _

/-- Every declared functor has the properties of `F̃` used in the normalization proof. -/
theorem fgoodAt (hC : ds.Computable) (hT : ds.IsTerminal T) (i : Fin ds.length) :
    ds.FGoodAt T i := by
  suffices h : ∀ n, ∀ i : Fin ds.length, i.val = n → ds.FGoodAt T i from h _ i rfl
  intro n
  induction n using Nat.strong_induction_on with
  | _ n ih =>
  intro i hn
  have hprev := fallGood_facPrem (T := T) fun i' hlt => ih i'.val (hn ▸ hlt) i' rfl
  refine ⟨fmonoAt hprev, ?_, fdecompAt hprev, fdestAt hprev hC hT⟩
  rcases hs : (ds.entry i).D.side
  · exact ffunctAt_left hprev hC hs
  · exact ffunctAt_right hprev hC hs

/-- Every functorial expression of the final signature is built from symbols satisfying
`FGoodAt`. -/
theorem fallGood (hC : ds.Computable) (hT : ds.IsTerminal T) {n : ℕ} (E : FExp S'.Γ n) :
    ds.FAllGood T E :=
  FExp.allSym_of_forall (fun _ _ F =>
    let ⟨i, h⟩ := sym_entry F
    ⟨i, h, fgoodAt hC hT i⟩) E

end DeclSeq

end CPL
