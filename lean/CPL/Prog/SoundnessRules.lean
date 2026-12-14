module

public import CPL.Prog.REQC

/-!
# Well-definedness of the reduction rules, rule by rule (Hagino, Thm 4.3.1)

The statements of Thm 4.3.1 for `⇒` (`DeclSeq.RedSound`) and `⇝` (`DeclSeq.DestSound`), and their
proofs for each rule of Def 4.1.7 from the statements for the premises, except R-NAT-F
(`CPL/Prog/SoundnessNatF.lean`). The theorem itself is in `CPL/Prog/Soundness.lean`.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

/-! ### Inversion lemmas -/

theorem AExp.HasType.fac_inv' {S : CSig} {V : Type} {l k m : ℕ} {ρ : Ctx S V l}
    {ψ : S.Fac k m} {Ks : Fin k → FExp S.Γ l} {es : Fin m → AExp S V l} {A B : FExp S.Γ l}
    (h : HasType ρ (.fac ψ Ks es) A B) :
    ∀ j, HasType ρ (es j) ((S.facPremDom ψ j).subst Ks) ((S.facPremCod ψ j).subst Ks) := by
  cases h with
  | fac _ _ _ hes => exact hes

theorem FExp.subst_closed {Γ : FSig} {m : ℕ} (K : FExp Γ 0) (f : Fin 0 → FExp Γ m)
    (g : Fin m → FExp Γ 0) : (K.subst f).subst g = K := by
  rw [FExp.subst_subst]
  have : (fun i => (f i).subst g) = FExp.var := funext fun i => i.elim0
  rw [this, FExp.subst_var]

theorem FExp.not_occurs_closed {Γ : FSig} {m : ℕ} (K : FExp Γ 0) (f : Fin 0 → FExp Γ m)
    (x : Fin m) : ¬ (K.subst f).Occurs x := fun h => by
  obtain ⟨i, -, -⟩ := (FExp.occurs_subst K f x).1 h
  exact i.elim0

namespace DeclSeq

variable {S S' : CSig} {ds : DeclSeq S S'}

theorem Canonical.comp_inv {V : Type} {l : ℕ} {a c : AExp S' V l} (h : ds.Canonical (.comp a c)) :
    ds.Canonical c := by
  cases h <;> assumption

end DeclSeq

namespace FExp

variable {S : CSig} {Θ : CTheory S} {n : ℕ}

/-- `E[e⃗] ≡ I` when no variable occurs in `E`. -/
theorem mapE_closed_rel (hΓ : S.Γ.NoFree) (E : FExp S.Γ n) (h : ∀ y, ¬ E.Occurs y)
    (K : Fin n → GFExp S) (es : Fin n → GExp S) :
    Rel Θ (E.subst K) (E.subst K) (E.mapE K es) (.id (E.subst K)) := by
  rw [mapE_congr hΓ E (es' := fun y => .id (K y)) (K' := K) fun y hy => (h y hy).elim]
  exact mapE_id_rel E K

end FExp

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'}

/-! ### The objects of the entries -/

/-- For a left object, `ψL[K⃗](…)` has domain `L(K₁, …, Kₙ)`. -/
theorem facDom_entry_left {i : Fin ds.length} (h : (ds.entry i).D.side = .left) {l : ℕ}
    (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ l) :
    (S'.facDom (ds.entry i).fac).subst Ks = .app (ds.entry i).sym fun p => Ks p.succ := by
  rw [Entry.fac, (ds.entry i).hom.facDom_fac]
  show ((((ds.entry i).D.facDom)).rename _).subst Ks = _
  simp only [Decl.facDom, h]
  rfl

theorem facPremCod_var {i : Fin ds.length} {j : Fin (ds.entry i).D.m}
    (h : ((ds.entry i).D.cod j).IsVar 0) : S'.facPremCod (ds.entry i).fac j = .var 0 := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]
  rw [FExp.isVar_iff] at h
  show ((((ds.entry i).D.cod j).rename _).rename _) = _
  rw [h]
  rfl

theorem occurs_facPremDom (i : Fin ds.length) (j : Fin (ds.entry i).D.m) (x : Fin _) :
    (S'.facPremDom (ds.entry i).fac j).Occurs x ↔ ((ds.entry i).D.dom j).Occurs x := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac]
  exact (FExp.occurs_rename _ _ x).trans (FExp.occurs_rename _ _ x)

theorem occurs_facPremCod (i : Fin ds.length) (j : Fin (ds.entry i).D.m) (x : Fin _) :
    (S'.facPremCod (ds.entry i).fac j).Occurs x ↔ ((ds.entry i).D.cod j).Occurs x := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]
  exact (FExp.occurs_rename _ _ x).trans (FExp.occurs_rename _ _ x)

/-- An expression of the signature of an entry is productive in the final signature iff it is
with the productivity the entry was declared with. -/
theorem productive_entry (i : Fin ds.length) {n : ℕ} (E : FExp (ds.entry i).S.Γ n) (x : Fin n) :
    ((E.rename (ds.entry i).D.inclΓ).rename (ds.entry i).hom.fsig).Productive ds.productive x ↔
      E.Productive (ds.entryProd CSig.emptyProductive i) x :=
  (FExp.productive_rename _ (fun _ _ G => productiveFrom_entry ds _ i G) _ x).trans
    (FExp.productive_rename _ (fun _ _ _ => rfl) _ x)

theorem productive_facPremDom (i : Fin ds.length) (j : Fin (ds.entry i).D.m) (x : Fin _) :
    (S'.facPremDom (ds.entry i).fac j).Productive ds.productive x ↔
      ((ds.entry i).D.dom j).Productive (ds.entryProd CSig.emptyProductive i) x := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac]
  exact productive_entry i _ x

theorem productive_facPremCod (i : Fin ds.length) (j : Fin (ds.entry i).D.m) (x : Fin _) :
    (S'.facPremCod (ds.entry i).fac j).Productive ds.productive x ↔
      ((ds.entry i).D.cod j).Productive (ds.entryProd CSig.emptyProductive i) x := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]
  exact productive_entry i _ x

/-- The productivity of the declared functor of an entry. -/
theorem productive_sym (i : Fin ds.length) (q : Fin (ds.entry i).D.n) :
    ds.productive (ds.entry i).sym q = true ↔
      (ds.entry i).D.ProductiveIn (ds.entryProd CSig.emptyProductive i) q := by
  rw [Entry.sym, DeclSeq.productive, productiveFrom_entry]
  exact decide_eq_true_iff

/-! ### `E_{R,j}` in R-NAT -/

theorem rnatDom_subst (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (X : GFExp S') :
    ((ds.entry i).rnatDom j Ks).subst (fun _ => X) =
      (S'.facPremDom (ds.entry i).fac j).subst (Fin.cons X Ks) := by
  rw [Entry.rnatDom, FExp.subst_subst]
  congr 1
  funext x
  refine Fin.cases rfl (fun p => ?_) x
  exact FExp.subst_closed _ _ _

theorem rnatDom_productive (hC : ds.Computable) {i : Fin ds.length}
    (hr : (ds.entry i).D.side = .right) (j : Fin (ds.entry i).D.m)
    (Ks : Fin (ds.entry i).D.n → GFExp S') :
    ((ds.entry i).rnatDom j Ks).Productive ds.productive 0 := by
  have h := computable_entry ds _ hC i
  unfold Decl.Computable at h
  rw [hr] at h
  refine ((productive_facPremDom i j 0).2 (h j)).subst rfl fun z hz _ => ?_
  revert hz
  refine Fin.cases (fun h => (h rfl).elim) (fun p _ => ?_) z
  exact FExp.not_occurs_closed _ _ _

/-- `E_{R,j}[x/R]`, computed in R-NAT through `E` with one variable, is `E_{R,j}[x/R, I⃗]`. -/
theorem rnatDom_mapE_eqv (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (Ks : Fin (ds.entry i).D.n → GFExp S') {X Y : GFExp S'} {x : GExp S'}
    (hx : HasType (Ctx.empty S' 0) x X Y) :
    Eqv ds.theory (((ds.entry i).rnatDom j Ks).mapE (fun _ => X) fun _ => x)
      (Entry.mapSelf (S'.facPremDom (ds.entry i).fac j) X Ks x) := by
  have hΓ := ds.noFree CSig.empty_noFree
  rw [Entry.rnatDom, FExp.subst_mapE]
  have hK : (fun y => ((Fin.cons (.var 0) fun p => (Ks p).subst Fin.elim0 :
      Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 1) y).subst fun _ => X) = Fin.cons X Ks :=
    funext fun y => Fin.cases rfl (fun p => FExp.subst_closed _ _ _) y
  rw [hK]
  refine (FExp.mapE_rel (Θ := ds.theory) hΓ _ (L := Fin.cons Y Ks) (u := .pos) (.inl rfl)
    fun y => ?_).eqv
  revert y
  refine Fin.cases ?_ (fun p => ?_)
  · rcases varity_facPremDom_zero i j with hv | hv
    · refine .inr (.inr ⟨.inl hv, ?_⟩)
      simp only [hv, Var.pos_mul]
      exact .refl hx
    · exact .inl hv
  · have r := FExp.mapE_closed_rel (Θ := ds.theory) (n := 1) hΓ
      ((Ks p).subst (Fin.elim0 : Fin 0 → FExp S'.Γ 1))
      (fun y => FExp.not_occurs_closed _ _ y) (fun _ => X) fun _ => x
    rw [FExp.subst_closed] at r
    by_cases hf : (S'.facPremDom (ds.entry i).fac j).varity p.succ = .free
    · exact .inl hf
    by_cases hx' : (S'.facPremDom (ds.entry i).fac j).varity p.succ = .fixed
    · exact .inr (.inl ⟨hx', rfl, r⟩)
    · refine .inr (.inr ⟨?_, ?_⟩)
      · revert hf hx'
        generalize (S'.facPremDom (ds.entry i).fac j).varity p.succ = b
        revert b; decide
      · simp only [Fin.cons_succ, Var.src_self, Var.tgt_self]
        exact r

/-! ### The statements -/

variable (ds) (T : GFExp S')

/-- The conclusion of Thm 4.3.1 for `⟨e, c⟩ ⇒ c'`. -/
def RedSound (e c c' : GExp S') : Prop :=
  ∀ K, ds.Canonical c → HasType (Ctx.empty S' 0) (.comp e c) T K →
    ds.Canonical c' ∧ HasType (Ctx.empty S' 0) c' T K ∧ Eqv ds.theory (.comp e c) c'

/-- The conclusion of Thm 4.3.1 for `⟨c, E, R⟩ ⇝ ⟨ψR[K⃗](e⃗), c''⟩`. -/
def DestSound (i : Fin ds.length) (c : GExp S') (E : FExp S'.Γ 1)
    (KsR : Fin ((ds.entry i).D.n + 1) → GFExp S') (esR : Fin (ds.entry i).D.m → GExp S')
    (c'' : GExp S') : Prop :=
  (ds.entry i).D.side = .right → E.Productive ds.productive 0 → ds.Canonical c →
    ∀ Ps, HasType (Ctx.empty S' 0) c T (E.subst fun _ => .app (ds.entry i).sym Ps) →
      (fun p => KsR p.succ) = Ps ∧
      (∀ k, HasType (Ctx.empty S' 0) (esR k) ((S'.facPremDom (ds.entry i).fac k).subst KsR)
        ((S'.facPremCod (ds.entry i).fac k).subst KsR)) ∧
      ds.Canonical c'' ∧ HasType (Ctx.empty S' 0) c'' T (E.subst fun _ => KsR 0) ∧
      Eqv ds.theory c (.comp (E.mapE (fun _ => KsR 0) fun _ => .fac (ds.entry i).fac KsR esR) c'')

variable {ds T}

/-! ### The rules -/

theorem red_ident (K₀ : GFExp S') (c : GExp S') : RedSound ds T (.id K₀) c c := by
  intro K hc ht
  obtain ⟨hid, hcT⟩ := ht.comp_inv
  obtain ⟨-, rfl⟩ := HasType.unique (.id K₀) hid
  exact ⟨hc, hcT, Eqv.id_comp hcT⟩

theorem red_comp {e₁ e₂ c c'' c' : GExp S'} (ih₂ : RedSound ds T e₂ c c'')
    (ih₁ : RedSound ds T e₁ c'' c') : RedSound ds T (.comp e₁ e₂) c c' := by
  intro K hc ht
  have ha := Eqv.assoc (Θ := ds.theory) ht
  obtain ⟨h₁, h₂⟩ := (ha.rel ht).typed.2.comp_inv
  obtain ⟨hc'', ht'', r''⟩ := ih₂ _ hc h₂
  have hb := r''.comp_right (ha.rel ht).typed.2
  obtain ⟨hc', ht', r'⟩ := ih₁ K hc'' (hb.rel (ha.rel ht).typed.2).typed.2
  exact ⟨hc', ht', ha.trans (hb.trans r')⟩

theorem red_lnat {i : Fin ds.length} (hl : (ds.entry i).D.side = .left) (j : Fin (ds.entry i).D.m)
    (Ks : Fin (ds.entry i).D.n → GFExp S') (c : GExp S') :
    RedSound ds T (.nt ((ds.entry i).nt j) Ks) c (.comp (.nt ((ds.entry i).nt j) Ks) c) :=
  fun _ hc ht => ⟨.nt ⟨i, j, hl, rfl⟩ hc, ht, .refl ht⟩

theorem red_rfact {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S') (es : Fin (ds.entry i).D.m → GExp S')
    (c : GExp S') :
    RedSound ds T (.fac (ds.entry i).fac Ks es) c (.comp (.fac (ds.entry i).fac Ks es) c) :=
  fun _ hc ht => ⟨.fac ⟨i, hr, rfl⟩ hc, ht, .refl ht⟩

theorem red_lfact (hLC : ds.LeftComputable) {i : Fin ds.length}
    (hl : (ds.entry i).D.side = .left) {Ks : Fin ((ds.entry i).D.n + 1) → GFExp S'}
    {es : Fin (ds.entry i).D.m → GExp S'} {j : Fin (ds.entry i).D.m}
    {Ks' : Fin (ds.entry i).D.n → GFExp S'} {c c' : GExp S'}
    (ih : RedSound ds T ((ds.entry i).lfactArg Ks es j) c c') :
    RedSound ds T (.fac (ds.entry i).fac Ks es) (.comp (.nt ((ds.entry i).nt j) Ks') c) c' := by
  intro K hc ht
  obtain ⟨hψ, hαc⟩ := ht.comp_inv
  obtain ⟨hα, hcT⟩ := hαc.comp_inv
  have hes := hψ.fac_inv'
  have hPC := facPremCod_var (hLC i hl j)
  -- `Ks' = K₁, …, Kₙ`
  have hcod := (HasType.unique (.nt ((ds.entry i).nt j) Ks') hα).2
  simp only [AExp.type] at hcod
  rw [ntCod_entry ds (hLC i hl j), facDom_entry_left hl] at hcod
  injection hcod with _ _ _ hKs'
  subst hKs'
  have hm : Entry.mapSelf (S'.facPremCod (ds.entry i).fac j)
      (.app (ds.entry i).sym fun p => Ks p.succ) (fun p => Ks p.succ)
      (.fac (ds.entry i).fac Ks es) = .fac (ds.entry i).fac Ks es := by
    rw [hPC]; rfl
  have hl' := (leq_rel hl j hes (by rw [hm]; exact .comp hψ hα)).eqv
  rw [hm] at hl'
  have ha := (Eqv.assoc (Θ := ds.theory) (.comp (.comp hψ hα) hcT)).symm
  have e₁ := ha.trans (hl'.comp_left (.comp (.comp hψ hα) hcT))
  obtain ⟨hc', ht', r'⟩ := ih K hc.comp_inv (e₁.rel ht).typed.2
  exact ⟨hc', ht', e₁.trans r'⟩

theorem red_fn {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'} {c c' : GExp S'}
    (ih : RedSound ds T ((ds.entry i).fnExpand es) c c') :
    RedSound ds T (.fn (ds.entry i).sym es) c c' := by
  intro K hc ht
  have e₁ := (feq_eqv ht.comp_inv.1).comp_left ht
  obtain ⟨hc', ht', r'⟩ := ih K hc (e₁.rel ht).typed.2
  exact ⟨hc', ht', e₁.trans r'⟩

theorem red_rnat (hC : ds.Computable) {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    {j : Fin (ds.entry i).D.m} {Ks : Fin (ds.entry i).D.n → GFExp S'} {c : GExp S'}
    {KsR : Fin ((ds.entry i).D.n + 1) → GFExp S'} {esR : Fin (ds.entry i).D.m → GExp S'}
    {c'' c' : GExp S'}
    (ihd : DestSound ds T i c ((ds.entry i).rnatDom j Ks) KsR esR c'')
    (ihr : RedSound ds T ((ds.entry i).rnatArg j KsR esR) c'' c') :
    RedSound ds T (.nt ((ds.entry i).nt j) Ks) c c' := by
  intro K hc ht
  obtain ⟨hα, hcT⟩ := ht.comp_inv
  have hcT' : HasType (Ctx.empty S' 0) c T
      (((ds.entry i).rnatDom j Ks).subst fun _ => .app (ds.entry i).sym Ks) := by
    rw [rnatDom_subst, ← ntDom_eq]
    exact hcT
  obtain ⟨hKs, hesR, hc'', htc'', heqv⟩ :=
    ihd hr (rnatDom_productive hC hr j Ks) hc Ks hcT'
  subst hKs
  have hψ : HasType (Ctx.empty S' 0) (.fac (ds.entry i).fac KsR esR) (KsR 0)
      (.app (ds.entry i).sym fun p => KsR p.succ) := by
    have := HasType.fac (ρ := Ctx.empty S' 0) _ KsR esR hesR
    rwa [facDom_entry hr, facCod_entry ds hr] at this
  have hconv := rnatDom_mapE_eqv i j (fun p => KsR p.succ) hψ
  have e₁ := heqv.comp_right ht
  have ht₁ := (e₁.rel ht).typed.2
  have e₂ := e₁.trans ((hconv.comp_left ht₁.comp_inv.2).comp_right ht₁)
  have ht₂ := (e₂.rel ht).typed.2
  have e₃ := e₂.trans (Eqv.assoc' ht₂)
  have ht₃ := (e₃.rel ht).typed.2
  have hq := (req_rel hr j hesR ht₃.comp_inv.1).eqv
  have e₄ := e₃.trans (hq.comp_left ht₃)
  obtain ⟨hc', ht', r'⟩ := ihr K hc'' (e₄.rel ht).typed.2
  exact ⟨hc', ht', e₄.trans r'⟩

theorem dest_var (i : Fin ds.length) (Ks : Fin ((ds.entry i).D.n + 1) → GFExp S')
    (es : Fin (ds.entry i).D.m → GExp S') (c : GExp S') :
    DestSound ds T i (.comp (.fac (ds.entry i).fac Ks es) c) (.var 0) Ks es c := by
  intro hr _ hc Ps ht
  obtain ⟨hψ, hcT⟩ := ht.comp_inv
  have hcod := (HasType.unique (.fac _ Ks es hψ.fac_inv') hψ).2
  rw [facCod_entry ds hr] at hcod
  injection hcod with _ _ _ hKs
  refine ⟨hKs, hψ.fac_inv', hc.comp_inv, ?_, .refl ht⟩
  have := hcT
  simp only [AExp.type] at this
  rw [facDom_entry hr] at this
  exact this

end DeclSeq

end CPL
