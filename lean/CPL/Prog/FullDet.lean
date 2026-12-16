module

public import CPL.Prog.Full

/-!
# Inversion and determinism of FULL

`⟨e, p⟩ ⇒⇒ p'` and the destructuring `⟨p, E, R⟩ ⇝⇝ ⟨ψR(e⃗), p''⟩` are deterministic
(`DeclSeq.FRed.det`, `DeclSeq.FDest.det`), as LAZY is (CPL/Prog/ReductionDet.lean). The inversion
lemmas are used in the normalization proof of FULL.
-/

@[expose] public section

namespace CPL

open AExp

namespace DeclSeq

variable {S S' : CSig} {ds : DeclSeq S S'} {T : FExp S'.Γ 0}

/-! ### Inversion -/

theorem FRed.id_inv {K : FExp S'.Γ 0} {p p' : GExp S'} (h : ds.FRed T (.id K) p p') : p' = p := by
  cases h; rfl

theorem FRed.comp_inv {e₁ e₂ p p' : GExp S'} (h : ds.FRed T (.comp e₁ e₂) p p') :
    ∃ p'', ds.FRed T e₂ p p'' ∧ ds.FRed T e₁ p'' p' := by
  cases h with
  | comp h₂ h₁ => exact ⟨_, h₂, h₁⟩

theorem FRed.nt_inv {i : Fin ds.length} {j : Fin (ds.entry i).D.m}
    {Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0} {p p' : GExp S'}
    (h : ds.FRed T (.nt ((ds.entry i).nt j) Ks) p p') :
    ((ds.entry i).D.side = .left ∧ p' = .comp (.nt ((ds.entry i).nt j) Ks) p) ∨
      ((ds.entry i).D.side = .right ∧ ∃ KsR esR p'',
        ds.FDest T i p ((ds.entry i).rnatDom j Ks) KsR esR p'' ∧
        ds.FRed T ((ds.entry i).rnatArg j KsR esR) p'' p') := by
  generalize he : AExp.nt ((ds.entry i).nt j) Ks = e at h
  cases h with
  | lnat hl j' Ks' p =>
    obtain rfl := nt_entry_index he
    obtain ⟨rfl, rfl⟩ := nt_entry_inj he
    exact .inl ⟨hl, rfl⟩
  | rnat hr hd hred =>
    obtain rfl := nt_entry_index he
    obtain ⟨rfl, rfl⟩ := nt_entry_inj he
    exact .inr ⟨hr, _, _, _, hd, hred⟩
  | _ => cases he

theorem FRed.fac_inv {i : Fin ds.length} {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
    {es : Fin (ds.entry i).D.m → GExp S'} {p p' : GExp S'}
    (h : ds.FRed T (.fac (ds.entry i).fac Ks es) p p') :
    ((ds.entry i).D.side = .right ∧ ¬ ds.IsUncond i ∧
        p' = .comp (.fac (ds.entry i).fac Ks es) p) ∨
      (ds.IsUncond i ∧ ∃ es' : Fin (ds.entry i).D.m → GExp S',
        (∀ j, (S'.facPremDom (ds.entry i).fac j).IsVar 0 → ds.FRed T (es j) p (es' j)) ∧
        (∀ j, ¬ (S'.facPremDom (ds.entry i).fac j).IsVar 0 →
          es' j = (ds.entry i).cfactArg T Ks es p j) ∧
        p' = .comp (.fac (ds.entry i).fac (Fin.cons T fun q => Ks q.succ) es') (.id T)) ∨
      ((ds.entry i).D.side = .left ∧ ∃ j Ks' p₀, p = .comp (.nt ((ds.entry i).nt j) Ks') p₀ ∧
        ds.FRed T ((ds.entry i).lfactArg Ks es j) p₀ p') := by
  generalize he : AExp.fac (ds.entry i).fac Ks es = e at h
  cases h with
  | rfact hr hu Ks' es' p =>
    obtain rfl := fac_entry_index he
    obtain ⟨rfl, rfl⟩ := fac_entry_inj he
    exact .inl ⟨hr, hu, rfl⟩
  | cfact hu hs hs' =>
    obtain rfl := fac_entry_index he
    obtain ⟨rfl, rfl⟩ := fac_entry_inj he
    exact .inr (.inl ⟨hu, _, hs, hs', rfl⟩)
  | lfact hl hred =>
    obtain rfl := fac_entry_index he
    obtain ⟨rfl, rfl⟩ := fac_entry_inj he
    exact .inr (.inr ⟨hl, _, _, _, rfl, hred⟩)
  | _ => cases he

theorem FRed.fn_inv {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'} {p p' : GExp S'}
    (h : ds.FRed T (.fn (ds.entry i).sym es) p p') :
    ds.FRed T ((ds.entry i).fnExpand es) p p' := by
  generalize he : AExp.fn (ds.entry i).sym es = e at h
  cases h with
  | fn hred =>
    obtain rfl := fn_entry_index he
    obtain rfl := fn_entry_inj he
    exact hred
  | _ => cases he

theorem FDest.var_inv {i : Fin ds.length} {p : GExp S'}
    {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {es : Fin (ds.entry i).D.m → GExp S'}
    {p'' : GExp S'} (h : ds.FDest T i p (.var 0) Ks es p'') :
    p = .comp (.fac (ds.entry i).fac Ks es) p'' := by
  cases h; rfl

theorem FDest.app_inv {i i' : Fin ds.length} {Es : Fin (ds.entry i').D.n → FExp S'.Γ 1}
    {Ksp : Fin ((ds.entry i').D.n + 1) → FExp S'.Γ 0} {ps : Fin (ds.entry i').D.m → GExp S'}
    {p : GExp S'} {KsR : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
    {esR : Fin (ds.entry i).D.m → GExp S'} {p'' : GExp S'}
    (h : ds.FDest T i (.comp (.fac (ds.entry i').fac Ksp ps) p) (.app (ds.entry i').sym Es) KsR
      esR p'') :
    ∃ q j p' p₀'', p = .id T ∧ (Es q).Occurs 0 ∧ (∀ q', q' ≠ q → ¬ (Es q').Occurs 0) ∧
      (S'.facPremCod (ds.entry i').fac j).Occurs q.succ ∧
      (∀ j', j' ≠ j → ¬ (S'.facPremCod (ds.entry i').fac j').Occurs q.succ) ∧
      ds.FRed T ((ds.entry i').rnatArg j Ksp ps) (.id T) p' ∧
      ds.FDest T i p'
        ((S'.facPremCod (ds.entry i').fac j).subst (Fin.cons (.app (ds.entry i').sym Es) Es))
        KsR esR p₀'' ∧
      p'' = .comp (.fac (ds.entry i').fac (Fin.cons T fun q => (Es q).subst fun _ => KsR 0)
          (Function.update ps j p₀'')) (.id T) := by
  generalize hE : FExp.app (ds.entry i').sym Es = E at h
  generalize hc : AExp.comp (.fac (ds.entry i').fac Ksp ps) p = p₁ at h
  cases h with
  | var => cases hE
  | app _ hq hq' _ hjq hj' hred hd =>
    obtain rfl := app_entry_index hE
    obtain rfl := app_entry_inj hE
    injection hc with hc₁ hc₂
    obtain rfl := hc₂
    obtain ⟨rfl, rfl⟩ := fac_entry_inj hc₁
    exact ⟨_, _, _, _, rfl, hq, hq', hjq, hj', hred, hd, rfl⟩

/-! ### Determinism -/

private theorem unique_of {α : Type} {P : α → Prop} {a b : α}
    (hb : ∀ a', a' ≠ b → ¬ P a') (ha : P a) : a = b :=
  Classical.byContradiction fun h => hb a h ha

mutual

/-- `⟨e, p⟩ ⇒⇒ p'` is deterministic. -/
theorem FRed.det {e p p₁ p₂ : GExp S'} (h₁ : ds.FRed T e p p₁) (h₂ : ds.FRed T e p p₂) :
    p₁ = p₂ :=
  match h₁ with
  | .ident _ _ => (FRed.id_inv h₂).symm
  | .comp h₁₂ h₁₁ => by
    obtain ⟨_, h₂₂, h₂₁⟩ := FRed.comp_inv h₂
    cases FRed.det h₁₂ h₂₂
    exact FRed.det h₁₁ h₂₁
  | .lnat hl _ _ _ => by
    rcases FRed.nt_inv h₂ with ⟨_, h⟩ | ⟨hr, _⟩
    · exact h.symm
    · rw [hl] at hr; cases hr
  | .rfact hr hu _ _ _ => by
    rcases FRed.fac_inv h₂ with ⟨_, _, h⟩ | ⟨hu', _⟩ | ⟨hl, _⟩
    · exact h.symm
    · exact (hu hu').elim
    · rw [hr] at hl; cases hl
  | .cfact hu hs₁ hs₁' => by
    rcases FRed.fac_inv h₂ with ⟨_, hnu, _⟩ | ⟨_, es₂, hs₂, hs₂', rfl⟩ | ⟨hl, _⟩
    · exact (hnu hu).elim
    · congr 2
      funext k
      by_cases hk : (S'.facPremDom (ds.entry _).fac k).IsVar 0
      · exact FRed.det (hs₁ k hk) (hs₂ k hk)
      · rw [hs₁' k hk, hs₂' k hk]
    · rw [hu.1] at hl; cases hl
  | .lfact hl hred₁ => by
    rcases FRed.fac_inv h₂ with ⟨hr, _⟩ | ⟨hu, _⟩ | ⟨_, j, Ks', p₀, hp, hred₂⟩
    · rw [hl] at hr; cases hr
    · have := hu.1; rw [hl] at this; cases this
    · injection hp with hp₁ hp₂
      obtain ⟨rfl, rfl⟩ := nt_entry_inj hp₁
      obtain rfl := hp₂
      exact FRed.det hred₁ hred₂
  | .rnat hr hd₁ hred₁ => by
    rcases FRed.nt_inv h₂ with ⟨hl, _⟩ | ⟨_, KsR, esR, p'', hd₂, hred₂⟩
    · rw [hr] at hl; cases hl
    · obtain ⟨rfl, rfl, rfl⟩ := FDest.det hd₁ hd₂
      exact FRed.det hred₁ hred₂
  | .fn hred₁ => FRed.det hred₁ (FRed.fn_inv h₂)

/-- The destructuring of FULL-R-NAT is deterministic. -/
theorem FDest.det {i : Fin ds.length} {p : GExp S'} {E : FExp S'.Γ 1}
    {Ks₁ Ks₂ : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
    {es₁ es₂ : Fin (ds.entry i).D.m → GExp S'} {p₁ p₂ : GExp S'}
    (h₁ : ds.FDest T i p E Ks₁ es₁ p₁) (h₂ : ds.FDest T i p E Ks₂ es₂ p₂) :
    Ks₁ = Ks₂ ∧ es₁ = es₂ ∧ p₁ = p₂ :=
  match h₁ with
  | .var _ _ _ _ => by
    have hc := FDest.var_inv h₂
    injection hc with hc₁ hc₂
    obtain ⟨rfl, rfl⟩ := fac_entry_inj hc₁
    exact ⟨rfl, rfl, hc₂⟩
  | .app _ hq _ _ hjq _ hred₁ hd₁ => by
    obtain ⟨q, j, p', p₀'', -, _, hq', _, hj', hred₂, hd₂, rfl⟩ := FDest.app_inv h₂
    obtain rfl := unique_of hq' hq
    obtain rfl := unique_of hj' hjq
    cases FRed.det hred₁ hred₂
    obtain ⟨rfl, rfl, rfl⟩ := FDest.det hd₁ hd₂
    exact ⟨rfl, rfl, rfl⟩

end

end DeclSeq

end CPL
