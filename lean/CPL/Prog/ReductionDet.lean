module

public import CPL.Prog.Reduction

/-!
# Determinism of the reduction rules

`⟨e, c⟩ ⇒ c'` and `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c''⟩` are deterministic (`DeclSeq.Red.det`,
`DeclSeq.Dest.det`): at most one rule applies to each configuration, since the symbols of
different entries are different (`DeclSeq.entry_nt_injective` and friends), and the choices in
R-NAT-F are unique.
-/

@[expose] public section

namespace CPL

open AExp

/-! ### Comparing symbols inside expressions -/

namespace AExp

variable {S : CSig} {V : Type} {l : ℕ}

theorem nt_sigma {k k' : ℕ} {α : S.NT k} {α' : S.NT k'} {Ks : Fin k → FExp S.Γ l}
    {Ks' : Fin k' → FExp S.Γ l} (h : (AExp.nt α Ks : AExp S V l) = .nt α' Ks') :
    (⟨k, α⟩ : S.AnyNT) = ⟨k', α'⟩ := by
  cases h; rfl

theorem fac_sigma {k k' m m' : ℕ} {ψ : S.Fac k m} {ψ' : S.Fac k' m'} {Ks : Fin k → FExp S.Γ l}
    {Ks' : Fin k' → FExp S.Γ l} {es : Fin m → AExp S V l} {es' : Fin m' → AExp S V l}
    (h : (AExp.fac ψ Ks es : AExp S V l) = .fac ψ' Ks' es') :
    (⟨k, m, ψ⟩ : S.AnyFac) = ⟨k', m', ψ'⟩ := by
  cases h; rfl

theorem fn_sigma {k k' : ℕ} {v : Fin k → Var} {v' : Fin k' → Var} {F : S.Γ.Sym k v}
    {F' : S.Γ.Sym k' v'} {es : Fin k → AExp S V l} {es' : Fin k' → AExp S V l}
    (h : (AExp.fn F es : AExp S V l) = .fn F' es') :
    (⟨k, v, F⟩ : S.Γ.AnySym) = ⟨k', v', F'⟩ := by
  cases h; rfl

end AExp

theorem FExp.app_sigma {Γ : FSig} {n k k' : ℕ} {v : Fin k → Var} {v' : Fin k' → Var}
    {F : Γ.Sym k v} {F' : Γ.Sym k' v'} {Es : Fin k → FExp Γ n} {Es' : Fin k' → FExp Γ n}
    (h : FExp.app F Es = .app F' Es') : (⟨k, v, F⟩ : Γ.AnySym) = ⟨k', v', F'⟩ := by
  cases h; rfl

namespace DeclSeq

variable {S S' : CSig} {ds : DeclSeq S S'} {V : Type} {l : ℕ}

theorem nt_entry_index {i i' : Fin ds.length} {j : Fin (ds.entry i).D.m}
    {j' : Fin (ds.entry i').D.m} {Ks : Fin (ds.entry i).D.n → FExp S'.Γ l}
    {Ks' : Fin (ds.entry i').D.n → FExp S'.Γ l}
    (h : (AExp.nt ((ds.entry i).nt j) Ks : AExp S' V l) = .nt ((ds.entry i').nt j') Ks') :
    i = i' :=
  (Sigma.mk.inj_iff.mp (entry_nt_injective (AExp.nt_sigma h))).1

theorem nt_entry_inj {i : Fin ds.length} {j j' : Fin (ds.entry i).D.m}
    {Ks Ks' : Fin (ds.entry i).D.n → FExp S'.Γ l}
    (h : (AExp.nt ((ds.entry i).nt j) Ks : AExp S' V l) = .nt ((ds.entry i).nt j') Ks') :
    j = j' ∧ Ks = Ks' := by
  refine ⟨eq_of_heq (Sigma.mk.inj_iff.mp (entry_nt_injective (AExp.nt_sigma h))).2, ?_⟩
  injection h

theorem fac_entry_index {i i' : Fin ds.length} {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ l}
    {Ks' : Fin ((ds.entry i').D.n + 1) → FExp S'.Γ l} {es : Fin (ds.entry i).D.m → AExp S' V l}
    {es' : Fin (ds.entry i').D.m → AExp S' V l}
    (h : (AExp.fac (ds.entry i).fac Ks es : AExp S' V l) = .fac (ds.entry i').fac Ks' es') :
    i = i' :=
  entry_fac_injective (AExp.fac_sigma h)

theorem fac_entry_inj {i : Fin ds.length} {Ks Ks' : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ l}
    {es es' : Fin (ds.entry i).D.m → AExp S' V l}
    (h : (AExp.fac (ds.entry i).fac Ks es : AExp S' V l) = .fac (ds.entry i).fac Ks' es') :
    Ks = Ks' ∧ es = es' := by
  injection h with _ _ _ hKs hes
  exact ⟨hKs, hes⟩

theorem fn_entry_index {i i' : Fin ds.length} {es : Fin (ds.entry i).D.n → AExp S' V l}
    {es' : Fin (ds.entry i').D.n → AExp S' V l}
    (h : (AExp.fn (ds.entry i).sym es : AExp S' V l) = .fn (ds.entry i').sym es') : i = i' :=
  entry_sym_injective (AExp.fn_sigma h)

theorem fn_entry_inj {i : Fin ds.length} {es es' : Fin (ds.entry i).D.n → AExp S' V l}
    (h : (AExp.fn (ds.entry i).sym es : AExp S' V l) = .fn (ds.entry i).sym es') : es = es' := by
  injection h

theorem app_entry_index {n : ℕ} {i i' : Fin ds.length} {Es : Fin (ds.entry i).D.n → FExp S'.Γ n}
    {Es' : Fin (ds.entry i').D.n → FExp S'.Γ n}
    (h : FExp.app (ds.entry i).sym Es = .app (ds.entry i').sym Es') : i = i' :=
  entry_sym_injective (FExp.app_sigma h)

theorem app_entry_inj {n : ℕ} {i : Fin ds.length} {Es Es' : Fin (ds.entry i).D.n → FExp S'.Γ n}
    (h : FExp.app (ds.entry i).sym Es = .app (ds.entry i).sym Es') : Es = Es' := by
  injection h

/-! ### Inversion -/

variable {T : FExp S'.Γ 0}

theorem Red.id_inv {K : FExp S'.Γ 0} {c c' : GExp S'} (h : ds.Red T (.id K) c c') : c' = c := by
  cases h; rfl

theorem Red.comp_inv {e₁ e₂ c c' : GExp S'} (h : ds.Red T (.comp e₁ e₂) c c') :
    ∃ c'', ds.Red T e₂ c c'' ∧ ds.Red T e₁ c'' c' := by
  cases h with
  | comp h₂ h₁ => exact ⟨_, h₂, h₁⟩

theorem Red.nt_inv {i : Fin ds.length} {j : Fin (ds.entry i).D.m}
    {Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0} {c c' : GExp S'}
    (h : ds.Red T (.nt ((ds.entry i).nt j) Ks) c c') :
    ((ds.entry i).D.side = .left ∧ c' = .comp (.nt ((ds.entry i).nt j) Ks) c) ∨
      ((ds.entry i).D.side = .right ∧ ∃ KsR esR c'',
        ds.Dest T i c ((ds.entry i).rnatDom j Ks) KsR esR c'' ∧
        ds.Red T ((ds.entry i).rnatArg j KsR esR) c'' c') := by
  generalize he : AExp.nt ((ds.entry i).nt j) Ks = e at h
  cases h with
  | lnat hl j' Ks' c =>
    obtain rfl := nt_entry_index he
    obtain ⟨rfl, rfl⟩ := nt_entry_inj he
    exact .inl ⟨hl, rfl⟩
  | rnat hr hd hred =>
    obtain rfl := nt_entry_index he
    obtain ⟨rfl, rfl⟩ := nt_entry_inj he
    exact .inr ⟨hr, _, _, _, hd, hred⟩
  | _ => cases he

theorem Red.fac_inv {i : Fin ds.length} {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
    {es : Fin (ds.entry i).D.m → GExp S'} {c c' : GExp S'}
    (h : ds.Red T (.fac (ds.entry i).fac Ks es) c c') :
    ((ds.entry i).D.side = .right ∧ c' = .comp (.fac (ds.entry i).fac Ks es) c) ∨
      ((ds.entry i).D.side = .left ∧ ∃ j Ks' c₀, c = .comp (.nt ((ds.entry i).nt j) Ks') c₀ ∧
        ds.Red T ((ds.entry i).lfactArg Ks es j) c₀ c') := by
  generalize he : AExp.fac (ds.entry i).fac Ks es = e at h
  cases h with
  | rfact hr Ks' es' c =>
    obtain rfl := fac_entry_index he
    obtain ⟨rfl, rfl⟩ := fac_entry_inj he
    exact .inl ⟨hr, rfl⟩
  | lfact hl hred =>
    obtain rfl := fac_entry_index he
    obtain ⟨rfl, rfl⟩ := fac_entry_inj he
    exact .inr ⟨hl, _, _, _, rfl, hred⟩
  | _ => cases he

theorem Red.fn_inv {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'} {c c' : GExp S'}
    (h : ds.Red T (.fn (ds.entry i).sym es) c c') :
    ds.Red T ((ds.entry i).fnExpand es) c c' := by
  generalize he : AExp.fn (ds.entry i).sym es = e at h
  cases h with
  | fn hred =>
    obtain rfl := fn_entry_index he
    obtain rfl := fn_entry_inj he
    exact hred
  | _ => cases he

theorem Dest.var_inv {i : Fin ds.length} {c : GExp S'}
    {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {es : Fin (ds.entry i).D.m → GExp S'}
    {c'' : GExp S'} (h : ds.Dest T i c (.var 0) Ks es c'') :
    c = .comp (.fac (ds.entry i).fac Ks es) c'' := by
  cases h; rfl

theorem Dest.app_inv {i i' : Fin ds.length} {Es : Fin (ds.entry i').D.n → FExp S'.Γ 1}
    {Ksp : Fin ((ds.entry i').D.n + 1) → FExp S'.Γ 0} {ês : Fin (ds.entry i').D.m → GExp S'}
    {c : GExp S'} {KsR : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
    {esR : Fin (ds.entry i).D.m → GExp S'} {c'' : GExp S'}
    (h : ds.Dest T i (.comp (.fac (ds.entry i').fac Ksp ês) c) (.app (ds.entry i').sym Es) KsR esR
      c'') :
    ∃ q j c' c₀'', (Es q).Occurs 0 ∧ (∀ q', q' ≠ q → ¬ (Es q').Occurs 0) ∧
      (S'.facPremCod (ds.entry i').fac j).Occurs q.succ ∧
      (∀ j', j' ≠ j → ¬ (S'.facPremCod (ds.entry i').fac j').Occurs q.succ) ∧
      ds.Red T ((ds.entry i').rnatArg j Ksp ês) c c' ∧
      ds.Dest T i c'
        ((S'.facPremCod (ds.entry i').fac j).subst (Fin.cons (.app (ds.entry i').sym Es) Es))
        KsR esR c₀'' ∧
      c'' = .comp (.fac (ds.entry i').fac (Fin.cons T fun p => (Es p).subst fun _ => KsR 0)
          ((ds.entry i').natfArgs T Ksp ês c j c₀'')) (.id T) := by
  generalize hE : FExp.app (ds.entry i').sym Es = E at h
  generalize hc : AExp.comp (.fac (ds.entry i').fac Ksp ês) c = c₁ at h
  cases h with
  | var => cases hE
  | app _ hq hq' _ hjq hj' hred hd =>
    obtain rfl := app_entry_index hE
    obtain rfl := app_entry_inj hE
    injection hc with hc₁ hc₂
    obtain rfl := hc₂
    obtain ⟨rfl, rfl⟩ := fac_entry_inj hc₁
    exact ⟨_, _, _, _, hq, hq', hjq, hj', hred, hd, rfl⟩

/-! ### Determinism -/

/-- A choice that is the only one satisfying a property. -/
private theorem unique_of {α : Type} {P : α → Prop} {a b : α}
    (hb : ∀ a', a' ≠ b → ¬ P a') (ha : P a) : a = b :=
  Classical.byContradiction fun h => hb a h ha

mutual

/-- `⟨e, c⟩ ⇒ c'` is deterministic. -/
theorem Red.det {e c c₁ c₂ : GExp S'} (h₁ : ds.Red T e c c₁) (h₂ : ds.Red T e c c₂) :
    c₁ = c₂ :=
  match h₁ with
  | .ident _ _ => (Red.id_inv h₂).symm
  | .comp h₁₂ h₁₁ => by
    obtain ⟨_, h₂₂, h₂₁⟩ := Red.comp_inv h₂
    cases Red.det h₁₂ h₂₂
    exact Red.det h₁₁ h₂₁
  | .lnat hl _ _ _ => by
    rcases Red.nt_inv h₂ with ⟨_, h⟩ | ⟨hr, _⟩
    · exact h.symm
    · rw [hl] at hr; cases hr
  | .rfact hr _ _ _ => by
    rcases Red.fac_inv h₂ with ⟨_, h⟩ | ⟨hl, _⟩
    · exact h.symm
    · rw [hr] at hl; cases hl
  | .lfact hl hred₁ => by
    rcases Red.fac_inv h₂ with ⟨hr, _⟩ | ⟨_, j, Ks', c₀, hc, hred₂⟩
    · rw [hl] at hr; cases hr
    · injection hc with hc₁ hc₂
      obtain ⟨rfl, rfl⟩ := nt_entry_inj hc₁
      obtain rfl := hc₂
      exact Red.det hred₁ hred₂
  | .rnat hr hd₁ hred₁ => by
    rcases Red.nt_inv h₂ with ⟨hl, _⟩ | ⟨_, KsR, esR, c'', hd₂, hred₂⟩
    · rw [hr] at hl; cases hl
    · obtain ⟨rfl, rfl, rfl⟩ := Dest.det hd₁ hd₂
      exact Red.det hred₁ hred₂
  | .fn hred₁ => Red.det hred₁ (Red.fn_inv h₂)

/-- `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c''⟩` is deterministic. -/
theorem Dest.det {i : Fin ds.length} {c : GExp S'} {E : FExp S'.Γ 1}
    {Ks₁ Ks₂ : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
    {es₁ es₂ : Fin (ds.entry i).D.m → GExp S'} {c₁ c₂ : GExp S'}
    (h₁ : ds.Dest T i c E Ks₁ es₁ c₁) (h₂ : ds.Dest T i c E Ks₂ es₂ c₂) :
    Ks₁ = Ks₂ ∧ es₁ = es₂ ∧ c₁ = c₂ :=
  match h₁ with
  | .var _ _ _ _ => by
    have hc := Dest.var_inv h₂
    injection hc with hc₁ hc₂
    obtain ⟨rfl, rfl⟩ := fac_entry_inj hc₁
    exact ⟨rfl, rfl, hc₂⟩
  | .app _ hq _ _ hjq _ hred₁ hd₁ => by
    obtain ⟨q, j, c', c₀'', _, hq', _, hj', hred₂, hd₂, rfl⟩ := Dest.app_inv h₂
    obtain rfl := unique_of hq' hq
    obtain rfl := unique_of hj' hjq
    cases Red.det hred₁ hred₂
    obtain ⟨rfl, rfl, rfl⟩ := Dest.det hd₁ hd₂
    exact ⟨rfl, rfl, rfl⟩

end

end DeclSeq

end CPL
