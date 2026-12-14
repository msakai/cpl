module

public import CPL.Prog.EntryEq

/-!
# Prop 4.1.4 (REQC)

For a right object `R` whose `E'ᵢ` do not mention `R` (an unconditioned object),
`ψR(e₁, …, eₘ) ∘ e₀ ≡ ψR(e₁ ∘ E₁[e₀/R], …, eₘ ∘ Eₘ[e₀/R])` in the free category of a sequence of
declarations. As in the paper, this follows from `RCEQ` and `REQᵢ`.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'}

/-! ### Prop 4.1.4 (`REQC`) -/

/-- Hagino, Prop 4.1.4 (REQC): for a right object `R` whose `E'ₖ` do not mention `R`,
`ψR(e₁, …, eₘ) ∘ e₀ ≡ ψR(e₁ ∘ E₁[e₀/R], …, eₘ ∘ Eₘ[e₀/R])`. -/
theorem reqc_eqv {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (hu : ∀ k, ¬ (S'.facPremCod (ds.entry i).fac k).Occurs 0)
    {Ks : Fin ((ds.entry i).D.n + 1) → GFExp S'} {es : Fin (ds.entry i).D.m → GExp S'}
    (hes : ∀ k, HasType (Ctx.empty S' 0) (es k)
      ((S'.facPremDom (ds.entry i).fac k).subst Ks) ((S'.facPremCod (ds.entry i).fac k).subst Ks))
    {e₀ : GExp S'} {C : GFExp S'} (he₀ : HasType (Ctx.empty S' 0) e₀ C (Ks 0)) :
    Eqv ds.theory (.comp (.fac (ds.entry i).fac Ks es) e₀)
      (.fac (ds.entry i).fac (Fin.cons C fun p => Ks p.succ) fun k =>
        .comp (es k) (Entry.mapSelf (S'.facPremDom (ds.entry i).fac k) C (fun p => Ks p.succ) e₀)) := by
  have hΓ := ds.noFree CSig.empty_noFree
  have hKs : (Fin.cons (Ks 0) fun p => Ks p.succ : Fin _ → GFExp S') = Ks := Fin.cons_self_tail Ks
  have hψ : HasType (Ctx.empty S' 0) (.fac (ds.entry i).fac Ks es) (Ks 0)
      (.app (ds.entry i).sym fun p => Ks p.succ) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ Ks es hes
    rwa [facDom_entry hr, facCod_entry ds hr] at this
  have hg := HasType.comp hψ he₀
  have hb0 : ∀ k, HasType (Ctx.empty S' 0)
      (Entry.mapSelf (S'.facPremDom (ds.entry i).fac k) C (fun p => Ks p.succ) e₀)
      ((S'.facPremDom (ds.entry i).fac k).subst (Fin.cons C fun p => Ks p.succ))
      ((S'.facPremDom (ds.entry i).fac k).subst Ks) := fun k => by
    have := FExp.mapE_hasType (ρ := Ctx.empty S' 0) hΓ (S'.facPremDom (ds.entry i).fac k)
      (K := Fin.cons C fun p => Ks p.succ) (L := Fin.cons (Ks 0) fun p => Ks p.succ)
      (es := Fin.cons e₀ fun p => .id (Ks p.succ)) (u := .pos) (.inl rfl) fun x => by
        refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
        rcases varity_facPremDom_zero i k with hv | hv
        · refine .inr (.inr ⟨.inl hv, ?_⟩)
          simp only [Fin.cons_zero, hv, Var.pos_mul]
          exact he₀
        · exact .inl hv
    rw [hKs] at this
    exact this
  have hcod : ∀ k, (S'.facPremCod (ds.entry i).fac k).subst Ks =
      (S'.facPremCod (ds.entry i).fac k).subst (Fin.cons C fun p => Ks p.succ) := fun k =>
    FExp.subst_congr_of_occurs _ fun x hx => by
      revert hx
      refine Fin.cases (fun h => (hu k h).elim) (fun p _ => ?_) x
      simp only [Fin.cons_succ]
  have hfs : ∀ k, HasType (Ctx.empty S' 0)
      (.comp (es k) (Entry.mapSelf (S'.facPremDom (ds.entry i).fac k) C (fun p => Ks p.succ) e₀))
      ((S'.facPremDom (ds.entry i).fac k).subst (Fin.cons C fun p => Ks p.succ))
      ((S'.facPremCod (ds.entry i).fac k).subst (Fin.cons C fun p => Ks p.succ)) := fun k => by
    have := hes k
    rw [hcod k] at this
    exact .comp this (hb0 k)
  refine (rceq_rel hr (Ms := Fin.cons C fun p => Ks p.succ) (by
    rw [facDom_entry hr, facCod_entry ds hr]; exact hg) hfs fun k => ?_).eqv
  -- the premise `αₖ ∘ Eₖ[g/R] ≡ E'ₖ[g/R] ∘ fₖ`
  have hcomp := FExp.mapE_comp_rel (Θ := ds.theory) hΓ (S'.facPremDom (ds.entry i).fac k)
    (K := Fin.cons C fun p => Ks p.succ) (L := Fin.cons (Ks 0) fun p => Ks p.succ)
    (M := Fin.cons (.app (ds.entry i).sym fun p => Ks p.succ) fun p => Ks p.succ)
    (es := Fin.cons e₀ fun p => .id (Ks p.succ))
    (es' := Fin.cons (.fac (ds.entry i).fac Ks es) fun p => .id (Ks p.succ))
    (es'' := Fin.cons (.comp (.fac (ds.entry i).fac Ks es) e₀) fun p => .id (Ks p.succ))
    (u := .pos) (.inl rfl) fun x => by
      refine Fin.cases ?_ (fun p => FExp.ArgComp.id (.inl rfl) _) x
      rcases varity_facPremDom_zero i k with hv | hv
      · refine .inr (.inr ⟨.inl hv, ?_, ?_, ?_⟩) <;> simp only [Fin.cons_zero, hv, Var.pos_mul]
        · exact he₀
        · exact hψ
        · exact .refl hg
      · exact .inl hv
  have hnt := nt_hasType i k fun p => Ks p.succ
  obtain ⟨hb1, hb0'⟩ := hcomp.typed.2.comp_inv
  have h₁ := HasType.comp hnt hcomp.typed.1
  have h₂ := HasType.comp (HasType.comp hnt hb1) hb0'
  have rq := (req_rel hr k hes (.comp hnt hb1)).eqv
  have l₁ : Eqv ds.theory _ _ := (hcomp.eqv.comp_right h₁).trans (Eqv.assoc h₂).symm
  have l₂ := l₁.trans (rq.comp_left h₂)
  obtain ⟨K₂, L₂, ht₂, ht₂'⟩ := l₂.typed
  have l₃ := l₂.trans (Eqv.comp_left (Eqv.comp_of_id_left
    (mapE_cons_id_eqv (ds := ds) _ (hu k) _ _) ht₂'.comp_inv.1) ht₂')
  have hrhs := HasType.comp (FExp.mapE_hasType (ρ := Ctx.empty S' 0) hΓ
    (S'.facPremCod (ds.entry i).fac k) (K := Fin.cons C fun p => Ks p.succ)
    (L := Fin.cons C fun p => Ks p.succ)
    (es := Fin.cons (.comp (.fac (ds.entry i).fac Ks es) e₀) fun p => .id (Ks p.succ))
    (u := .pos) (.inl rfl) fun x => by
      refine Fin.cases ?_ (fun p => FExp.ArgOK.id _ _ _) x
      exact .inl (FExp.varity_eq_free_of_not_occurs _ (hu k))) (hfs k)
  have r₂ := Eqv.comp_of_id_left (mapE_cons_id_eqv (ds := ds) _ (hu k) _ _) hrhs
  exact l₃.trans r₂.symm

end DeclSeq

end CPL
