module

public import CPL.Prog.Entry
public import CPL.Prog.MapExpLemmas
public import CPL.CDT.Theory

/-!
# The entries of a sequence of declarations: equations and productivity

For an entry `Dₖ` of a sequence of declarations (`DeclSeq.entry`):

* the equations of `Dₖ` (`LEQᵢ`, `LCEQ`, `LFEQ`, resp. `REQᵢ`, `RCEQ`, `RFEQ`, Def 3.4.1),
  translated to the final signature, belong to the theory of the sequence
  (`DeclSeq.entry_declEqs_mem`);
* the productivity of the symbols of the final signature, restricted to the symbols of the entry,
  is the one the entry was declared with (`DeclSeq.productiveFrom_entry`), and a computable
  sequence has computable entries (`DeclSeq.computable_entry`);
* productive functorial expressions are covariant in their variable (`FExp.Productive.varity`).
-/

@[expose] public section

namespace CPL

open CategoryTheory

namespace DeclSeq

variable {S S' : CSig}

/-! ### Equations -/

/-- The theory of a sequence contains the translations of the equations it started with. -/
theorem rename_mem_theoryFrom : {S S' : CSig} → (ds : DeclSeq S S') → (hS : S.Γ.NoFree) →
    (Θ : CTheory S) → {φ : CEq S} → φ ∈ Θ → φ.rename ds.hom ∈ ds.theoryFrom hS Θ
  | _, _, .nil _, _, _, φ, h => by
    rw [hom_nil, CEq.rename_id]
    exact h
  | S, _, .cons D hD ds, hS, Θ, φ, h => by
    rw [hom_cons, ← CEq.rename_rename]
    exact rename_mem_theoryFrom ds _ _
      (S.rename_subset_declTheory D hS hD Θ ⟨φ, h, rfl⟩)

/-- The signature extended by an entry has no free-variant functor symbols. -/
theorem entry_noFree : {S S' : CSig} → (ds : DeclSeq S S') → S.Γ.NoFree →
    (i : Fin ds.length) → (ds.entry i).S.Γ.NoFree
  | _, _, .nil _, _, i => i.elim0
  | _, _, .cons D hD ds, hS, i =>
    Fin.cases (motive := fun i => ((DeclSeq.cons D hD ds).entry i).S.Γ.NoFree) hS
      (fun i => entry_noFree ds (D.extΓ_noFree hS) i) i

/-- The equations of each entry, translated to the final signature, belong to the theory of the
sequence. -/
theorem entry_declEqs_mem : {S S' : CSig} → (ds : DeclSeq S S') → (hS : S.Γ.NoFree) →
    (Θ : CTheory S) → (i : Fin ds.length) → {φ : CEq ((ds.entry i).S.extend (ds.entry i).D)} →
    φ ∈ (ds.entry i).S.declEqs (ds.entry i).D (ds.entry_noFree hS i) (ds.entry i).valid →
    φ.rename (ds.entry i).hom ∈ ds.theoryFrom hS Θ
  | _, _, .nil _, _, _, i, _, _ => i.elim0
  | S, _, .cons D hD ds, hS, Θ, i, φ, h => by
    revert φ
    refine Fin.cases (fun φ h => ?_) (fun i φ h => ?_) i
    · exact rename_mem_theoryFrom ds _ _ (S.declEqs_subset_declTheory D hS hD Θ h)
    · exact entry_declEqs_mem ds _ _ i h

theorem entry_declEqs_mem_theory {ds : DeclSeq CSig.empty S'} (i : Fin ds.length)
    {φ : CEq ((ds.entry i).S.extend (ds.entry i).D)}
    (h : φ ∈ (ds.entry i).S.declEqs (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
      (ds.entry i).valid) :
    φ.rename (ds.entry i).hom ∈ ds.theory :=
  entry_declEqs_mem ds _ _ i h

/-! ### Productivity -/

/-- The productivity of the symbols of the signature extended by an entry. -/
def entryProd : {S S' : CSig} → (ds : DeclSeq S S') → SymPred S.Γ → (i : Fin ds.length) →
    SymPred (ds.entry i).S.Γ
  | _, _, .nil _, _, i => i.elim0
  | _, _, .cons D hD ds, p, i =>
    Fin.cases (motive := fun i => SymPred ((DeclSeq.cons D hD ds).entry i).S.Γ) p
      (fun i => entryProd ds (D.extProductive p) i) i

theorem productiveFrom_hom : {S S' : CSig} → (ds : DeclSeq S S') → (p : SymPred S.Γ) →
    {k : ℕ} → {v : Fin k → Var} → (G : S.Γ.Sym k v) →
    ds.productiveFrom p (ds.hom.fsig.map G) = p G
  | _, _, .nil _, _, _, _, _ => rfl
  | _, _, .cons D _ ds, p, _, _, G => productiveFrom_hom ds (D.extProductive p) (ExtSym.old G)

/-- The productivity of the symbols of an entry, seen in the final signature, is the one given
by the declarations before it. -/
theorem productiveFrom_entry : {S S' : CSig} → (ds : DeclSeq S S') → (p : SymPred S.Γ) →
    (i : Fin ds.length) → {k : ℕ} → {v : Fin k → Var} →
    (G : ((ds.entry i).S.extend (ds.entry i).D).Γ.Sym k v) →
    ds.productiveFrom p ((ds.entry i).hom.fsig.map G) =
      (ds.entry i).D.extProductive (ds.entryProd p i) G
  | _, _, .nil _, _, i, _, _, _ => i.elim0
  | _, _, .cons D hD ds, p, i, k, v, G => by
    revert G
    refine Fin.cases (fun G => ?_) (fun i G => ?_) i
    · exact productiveFrom_hom ds (D.extProductive p) G
    · exact productiveFrom_entry ds (D.extProductive p) i G

/-- The entries of a computable sequence are computable. -/
theorem computable_entry : {S S' : CSig} → (ds : DeclSeq S S') → (p : SymPred S.Γ) →
    ds.ComputableFrom p → (i : Fin ds.length) → (ds.entry i).D.Computable (ds.entryProd p i)
  | _, _, .nil _, _, _, i => i.elim0
  | _, _, .cons D hD ds, p, h, i =>
    Fin.cases (motive := fun i => ((DeclSeq.cons D hD ds).entry i).D.Computable
      ((DeclSeq.cons D hD ds).entryProd p i)) h.1
      (fun i => computable_entry ds (D.extProductive p) h.2 i) i

end DeclSeq

/-! ### Productive expressions are covariant -/

/-- A productivity predicate is sound if a functor is covariant in every argument it is said to be
productive in. -/
def SymPred.Sound {Γ : FSig} (p : SymPred Γ) : Prop :=
  ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : Γ.Sym k v) (j : Fin k), p F j = true → v j = .pos

namespace FExp

variable {Γ Γ' : FSig} {n : ℕ}

/-- A productive expression is covariant in its variable. -/
theorem Productive.varity (hΓ : Γ.NoFree) {p : SymPred Γ} (hp : p.Sound) :
    {E : FExp Γ n} → {x : Fin n} → E.Productive p x → E.varity x = .pos
  | var _, _, h => by
    cases h
    simp only [varity_var, Pi.single_eq_same]
    rfl
  | @app _ _ _ v F Es, x, ⟨i, hpi, hi, hj⟩ => by
    show (∑ j, v j * (Matrix.of fun k => (Es k).varity) j x) = Var.pos
    rw [Fintype.sum_eq_single i fun j hji => by
      rw [Matrix.of_apply, varity_eq_free_of_not_occurs (Es j) (hj j hji)]
      exact mul_zero _]
    rw [Matrix.of_apply, hp F i hpi, hi.varity hΓ hp]
    rfl

/-- Productivity is preserved by renaming along a map of symbols that preserves productivity. -/
theorem productive_rename (σ : Γ.Hom Γ') {p : SymPred Γ} {p' : SymPred Γ'}
    (hp : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : Γ.Sym k v), p' (σ.map F) = p F) :
    (E : FExp Γ n) → (x : Fin n) → ((E.rename σ).Productive p' x ↔ E.Productive p x)
  | var _, _ => Iff.rfl
  | app F Es, x => by
    simp only [rename_app, Productive, hp F]
    refine exists_congr fun i => and_congr Iff.rfl (and_congr (productive_rename σ hp (Es i) x)
      (forall_congr' fun j => imp_congr Iff.rfl (not_congr (occurs_rename σ (Es j) x))))

/-- Substituting into a productive expression: `E[G⃗]` is productive in `x` if `E` is productive
in `y`, `G_y` is productive in `x`, and `x` occurs in no other `G_z` for `z` occurring in `E`. -/
theorem Productive.subst {p : SymPred Γ} {m : ℕ} :
    {E : FExp Γ n} → {y : Fin n} → E.Productive p y → {Gs : Fin n → FExp Γ m} → {x : Fin m} →
    (Gs y).Productive p x → (∀ z, z ≠ y → E.Occurs z → ¬ (Gs z).Occurs x) →
    (E.subst Gs).Productive p x
  | var _, _, h, _, _, hG, _ => by cases h; exact hG
  | app F Es, y, ⟨i, hpi, hi, hj⟩, Gs, x, hG, hz => by
    refine ⟨i, hpi, hi.subst hG fun z hzy hz' => hz z hzy ⟨i, hz'⟩, fun j hji hocc => ?_⟩
    obtain ⟨z, hzj, hzx⟩ := (occurs_subst (Es j) Gs x).1 hocc
    by_cases hzy : z = y
    · subst hzy; exact hj j hji hzj
    · exact hz z hzy ⟨j, hzj⟩ hzx

end FExp

namespace Decl

variable {Γ : FSig} (D : Decl Γ)

/-- The form (P) makes the declared functor covariant in the argument. -/
theorem extVar_of_productiveIn (hΓ : Γ.NoFree) {p : SymPred Γ} (hp : p.Sound) {j : Fin D.n}
    (h : D.ProductiveIn p j) : D.extVar j = .pos := by
  obtain ⟨hr, -, hdom, i, hcod, hcod'⟩ := h
  have hd : ∀ i, D.paramVarDom i j = .free := fun i =>
    FExp.varity_eq_free_of_not_occurs _ fun h => by
      rw [FExp.isVar_iff.1 (hdom i)] at h
      exact Fin.succ_ne_zero j h.symm
  have hc : ∀ i', i' ≠ i → D.paramVarCod i' j = .free := fun i' hi' =>
    FExp.varity_eq_free_of_not_occurs _ (hcod' i' hi')
  have hci : D.paramVarCod i j = .pos := hcod.varity hΓ hp
  have hv : D.var j = .pos := by
    simp only [var, hr]
    rw [Finset.sup_apply]
    refine le_antisymm (Finset.sup_le fun i' _ => ?_) ?_
    · simp only [Pi.sup_apply, negSeq, hd i']
      by_cases hi' : i' = i
      · subst hi'; rw [hci]; decide
      · rw [hc i' hi']; decide
    · have := Finset.le_sup (f := fun i => (negSeq (D.paramVarDom i) ⊔ D.paramVarCod i) j)
        (Finset.mem_univ i)
      simp only [Pi.sup_apply, hci] at this
      exact le_trans le_sup_right this
  simp only [extVar, hv]
  rfl

theorem extProductive_sound (hΓ : Γ.NoFree) {p : SymPred Γ} (hp : p.Sound) :
    (D.extProductive p).Sound := by
  intro k v F j h
  cases F with
  | old F => exact hp F j h
  | new => exact D.extVar_of_productiveIn hΓ hp (of_decide_eq_true h)

end Decl

namespace DeclSeq

theorem productiveFrom_sound : {S S' : CSig} → (ds : DeclSeq S S') → S.Γ.NoFree →
    (p : SymPred S.Γ) → p.Sound → (ds.productiveFrom p).Sound
  | _, _, .nil _, _, _, hp => hp
  | _, _, .cons D _ ds, hS, _, hp =>
    productiveFrom_sound ds (D.extΓ_noFree hS) _ (D.extProductive_sound hS hp)

theorem entryProd_sound : {S S' : CSig} → (ds : DeclSeq S S') → S.Γ.NoFree →
    (p : SymPred S.Γ) → p.Sound → (i : Fin ds.length) → (ds.entryProd p i).Sound
  | _, _, .nil _, _, _, _, i => i.elim0
  | _, _, .cons D hD ds, hS, p, hp, i =>
    Fin.cases (motive := fun i => ((DeclSeq.cons D hD ds).entryProd p i).Sound) hp
      (fun i => entryProd_sound ds (D.extΓ_noFree hS) _ (D.extProductive_sound hS hp) i) i

variable {S' : CSig} (ds : DeclSeq CSig.empty S')

theorem productive_sound : ds.productive.Sound :=
  productiveFrom_sound ds CSig.empty_noFree _ fun _ _ F => nomatch F

end DeclSeq

end CPL
