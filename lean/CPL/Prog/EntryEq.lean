module

public import CPL.Prog.EntryTheory
public import CPL.Prog.Reduction
public import CPL.CSL.FreeMapE

/-!
# The equations of the entries, in the free category

For an entry `Dₖ` of a sequence of declarations `ds` starting from the empty signature, the
instances of its equations (Def 3.4.1) hold in the free category of the theory of `ds`
(Section 2.6), in the form used by the reduction rules (Def 4.1.7):

* `DeclSeq.leq_rel`: `E'ⱼ[ψ(e⃗)/L] ∘ αⱼ ≡ eⱼ ∘ Eⱼ[ψ(e⃗)/L]` (`LEQⱼ`), the right-hand side being the
  premise of L-FACT;
* `DeclSeq.req_rel`: `αⱼ ∘ Eⱼ[ψ(e⃗)/R] ≡ E'ⱼ[ψ(e⃗)/R] ∘ eⱼ` (`REQⱼ`), used for R-NAT;
* `DeclSeq.rceq_rel`: `RCEQ`;
* `DeclSeq.feq_eqv`: `F(e⃗) ≡` the expansion of `F(e⃗)` by `LFEQ`/`RFEQ` (`Entry.fnExpand`), used for
  the rule FN.

Prop 4.1.4 (REQC) is derived from `RCEQ` and `REQⱼ` in `CPL/Prog/REQC.lean`.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace FreeCat

variable {S : CSig} {Θ : CTheory S}

/-- Transport a relation between two expressions along equalities of the expressions, to the type
of the first one. -/
theorem Rel.of_eq {K L A B : GFExp S} {a b a' b' : GExp S} (r : Rel Θ K L a b) (ha : a = a')
    (hb : b = b') (h : HasType (Ctx.empty S 0) a' A B) : Rel Θ A B a' b' := by
  subst ha hb
  obtain ⟨rfl, rfl⟩ := r.typed.1.unique h
  exact r

end FreeCat

namespace DeclSeq

variable {S' : CSig} (ds : DeclSeq CSig.empty S')

/-- An unconditional equation of an entry, translated to the final signature, holds in the free
category at every instance. -/
theorem rel_inst_entry (i : Fin ds.length) {φ : CEq ((ds.entry i).S.extend (ds.entry i).D)}
    (hφ : φ ∈ (ds.entry i).S.declEqs (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
      (ds.entry i).valid) (hn : φ.n = 0) (Ms : Fin φ.l → GFExp S') (σ : φ.V → GExp S')
    (hσ : ∀ f, HasType (Ctx.empty S' 0) (σ f) (((φ.rename (ds.entry i).hom).ρ f).1.subst Ms)
      (((φ.rename (ds.entry i).hom).ρ f).2.subst Ms)) :
    Rel ds.theory ((φ.rename (ds.entry i).hom).concl.inst Ms σ hσ).dom
      ((φ.rename (ds.entry i).hom).concl.inst Ms σ hσ).cod
      ((φ.rename (ds.entry i).hom).concl.inst Ms σ hσ).lhs
      ((φ.rename (ds.entry i).hom).concl.inst Ms σ hσ).rhs :=
  Rel.inst (entry_declEqs_mem_theory i hφ) Ms σ hσ fun k => (hn ▸ k).elim0

variable {ds}

theorem leq_mem {i : Fin ds.length} (hl : (ds.entry i).D.side = .left) (j : Fin (ds.entry i).D.m) :
    DeclEq.leq (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid hl j ∈
      (ds.entry i).S.declEqs (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid := by
  unfold CSig.declEqs
  split
  · exact .inl ⟨j, rfl⟩
  · next h => rw [hl] at h; cases h

/-! ### `LEQ` -/

/-- Hagino, `LEQⱼ` of a left object, in the free category of the sequence:
`E'ⱼ[ψ(e⃗)/L] ∘ αⱼ ≡ eⱼ ∘ Eⱼ[ψ(e⃗)/L]`. -/
theorem leq_rel {i : Fin ds.length} (hl : (ds.entry i).D.side = .left) (j : Fin (ds.entry i).D.m)
    {Ks : Fin ((ds.entry i).D.n + 1) → GFExp S'} {es : Fin (ds.entry i).D.m → GExp S'}
    (hes : ∀ k, HasType (Ctx.empty S' 0) (es k)
      ((S'.facPremDom (ds.entry i).fac k).subst Ks) ((S'.facPremCod (ds.entry i).fac k).subst Ks))
    {A B : GFExp S'}
    (h : HasType (Ctx.empty S' 0)
      (.comp (Entry.mapSelf (S'.facPremCod (ds.entry i).fac j)
          (.app (ds.entry i).sym fun p => Ks p.succ) (fun p => Ks p.succ)
          (.fac (ds.entry i).fac Ks es))
        (.nt ((ds.entry i).nt j) fun p => Ks p.succ)) A B) :
    Rel ds.theory A B
      (.comp (Entry.mapSelf (S'.facPremCod (ds.entry i).fac j)
          (.app (ds.entry i).sym fun p => Ks p.succ) (fun p => Ks p.succ)
          (.fac (ds.entry i).fac Ks es))
        (.nt ((ds.entry i).nt j) fun p => Ks p.succ))
      ((ds.entry i).lfactArg Ks es j) := by
  have hψ : HasType (Ctx.empty S' 0) (.fac (ds.entry i).fac Ks es)
      ((S'.facDom (ds.entry i).fac).subst Ks) ((S'.facCod (ds.entry i).fac).subst Ks) :=
    .fac _ _ _ hes
  let σ : Option (Fin (ds.entry i).D.m) → GExp S' := fun f => match f with
    | some k => es k
    | none => .fac (ds.entry i).fac Ks es
  have r := ds.rel_inst_entry i (leq_mem hl j) rfl Ks σ fun f => by
    cases f with
    | some k =>
      have := hes k
      rw [Entry.fac, (ds.entry i).hom.facPremDom_fac, (ds.entry i).hom.facPremCod_fac] at this
      exact this
    | none =>
      have := hψ
      rw [Entry.fac, (ds.entry i).hom.facDom_fac, (ds.entry i).hom.facCod_fac] at this
      exact this
  refine r.of_eq ?_ ?_ h
  · simp only [CEq.rename, DeclEq.leq, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.leqT, AExp.rename,
      AExp.subst, AExp.bind, DeclEq.mapL, FExp.mapE_rename, FExp.mapE_subst, FExp.mapE_bind]
    refine congrArg₂ AExp.comp ?_ rfl
    rw [Entry.mapSelf, Entry.fac, (ds.entry i).hom.facPremCod_fac]
    congr 1
    · funext x; exact Fin.cases rfl (fun p => rfl) x
    · funext x; exact Fin.cases rfl (fun p => rfl) x
  · simp only [CEq.rename, DeclEq.leq, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.leqT, AExp.rename,
      AExp.subst, AExp.bind, DeclEq.mapL, FExp.mapE_rename, FExp.mapE_subst, FExp.mapE_bind]
    refine congrArg₂ AExp.comp rfl ?_
    rw [Entry.mapSelf, Entry.fac, (ds.entry i).hom.facPremDom_fac]
    congr 1
    · funext x; exact Fin.cases rfl (fun p => rfl) x
    · funext x; exact Fin.cases rfl (fun p => rfl) x

theorem req_mem {i : Fin ds.length} (hr : (ds.entry i).D.side = .right) (j : Fin (ds.entry i).D.m) :
    DeclEq.req (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid hr j ∈
      (ds.entry i).S.declEqs (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid := by
  unfold CSig.declEqs
  split
  · next h => rw [hr] at h; cases h
  · exact .inl ⟨j, rfl⟩

theorem rceq_mem {i : Fin ds.length} (hr : (ds.entry i).D.side = .right) :
    DeclEq.rceq (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid hr ∈
      (ds.entry i).S.declEqs (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid := by
  unfold CSig.declEqs
  split
  · next h => rw [hr] at h; cases h
  · exact .inr (.inl rfl)

/-! ### The objects of the factorizer of an entry -/

theorem varity_facPremDom_zero (i : Fin ds.length) (k : Fin (ds.entry i).D.m) :
    (S'.facPremDom (ds.entry i).fac k).varity 0 = .pos ∨
      (S'.facPremDom (ds.entry i).fac k).varity 0 = .free := by
  rw [Entry.fac, (ds.entry i).hom.facPremDom_fac, FExp.varity_rename]
  exact DeclEq.varity_E_zero (ds.entry i).valid k

theorem varity_facPremCod_zero (i : Fin ds.length) (k : Fin (ds.entry i).D.m) :
    (S'.facPremCod (ds.entry i).fac k).varity 0 = .pos ∨
      (S'.facPremCod (ds.entry i).fac k).varity 0 = .free := by
  rw [Entry.fac, (ds.entry i).hom.facPremCod_fac, FExp.varity_rename]
  exact DeclEq.varity_E'_zero (ds.entry i).valid k

/-- For a right object, `ψR[K⃗](…)` has domain `K₀`. -/
theorem facDom_entry {i : Fin ds.length} (h : (ds.entry i).D.side = .right) {l : ℕ}
    (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ l) :
    (S'.facDom (ds.entry i).fac).subst Ks = Ks 0 := by
  rw [Entry.fac, (ds.entry i).hom.facDom_fac]
  show ((((ds.entry i).D.facDom)).rename _).subst Ks = _
  simp only [Decl.facDom, h]
  rfl

/-- `αⱼ[A⃗]` has domain `Eⱼ[L(A⃗)/X, A⃗/X⃗]`. -/
theorem ntDom_eq (i : Fin ds.length) (j : Fin (ds.entry i).D.m) {l : ℕ}
    (As : Fin (ds.entry i).D.n → FExp S'.Γ l) :
    (S'.ntDom ((ds.entry i).nt j)).subst As =
      (S'.facPremDom (ds.entry i).fac j).subst (Fin.cons (.app (ds.entry i).sym As) As) := by
  rw [Entry.nt, (ds.entry i).hom.ntDom_nt, Entry.fac, (ds.entry i).hom.facPremDom_fac]
  show (((ds.entry i).D.substSelf ((ds.entry i).D.dom j)).rename _).subst As =
    ((((ds.entry i).D.dom j).rename _).rename _).subst _
  rw [Decl.substSelf, FExp.rename_subst, FExp.subst_subst]
  congr 1
  funext x
  exact Fin.cases rfl (fun _ => rfl) x

/-- `αⱼ[A⃗]` has codomain `E'ⱼ[L(A⃗)/X, A⃗/X⃗]`. -/
theorem ntCod_eq (i : Fin ds.length) (j : Fin (ds.entry i).D.m) {l : ℕ}
    (As : Fin (ds.entry i).D.n → FExp S'.Γ l) :
    (S'.ntCod ((ds.entry i).nt j)).subst As =
      (S'.facPremCod (ds.entry i).fac j).subst (Fin.cons (.app (ds.entry i).sym As) As) := by
  rw [Entry.nt, (ds.entry i).hom.ntCod_nt, Entry.fac, (ds.entry i).hom.facPremCod_fac]
  show (((ds.entry i).D.substSelf ((ds.entry i).D.cod j)).rename _).subst As =
    ((((ds.entry i).D.cod j).rename _).rename _).subst _
  rw [Decl.substSelf, FExp.rename_subst, FExp.subst_subst]
  congr 1
  funext x
  exact Fin.cases rfl (fun _ => rfl) x

theorem nt_hasType (i : Fin ds.length) (j : Fin (ds.entry i).D.m)
    (As : Fin (ds.entry i).D.n → GFExp S') :
    HasType (Ctx.empty S' 0) (.nt ((ds.entry i).nt j) As)
      ((S'.facPremDom (ds.entry i).fac j).subst (Fin.cons (.app (ds.entry i).sym As) As))
      ((S'.facPremCod (ds.entry i).fac j).subst (Fin.cons (.app (ds.entry i).sym As) As)) := by
  rw [← ntDom_eq, ← ntCod_eq]
  exact .nt _ _

/-- `E[x/X, I⃗/X⃗] ≡ I` when `X` does not occur in `E`. -/
theorem mapE_cons_id_eqv {n : ℕ} (F : FExp S'.Γ (n + 1)) (h0 : ¬ F.Occurs 0)
    (Ms : Fin (n + 1) → GFExp S') (x : GExp S') :
    Eqv ds.theory (F.mapE Ms (Fin.cons x fun p => .id (Ms p.succ))) (.id (F.subst Ms)) := by
  have : F.mapE Ms (Fin.cons x fun p => .id (Ms p.succ)) = F.mapE Ms fun p => .id (Ms p) :=
    FExp.mapE_congr (ds.noFree CSig.empty_noFree) F fun p hp => by
      refine ⟨?_, fun _ => rfl⟩
      revert hp
      exact Fin.cases (fun hp => (h0 hp).elim) (fun _ _ => rfl) p
  rw [this]
  exact (FExp.mapE_id_rel F Ms).eqv

/-! ### `REQ` -/

/-- Hagino, `REQⱼ` of a right object, in the free category of the sequence:
`αⱼ ∘ Eⱼ[ψ(e⃗)/R] ≡ E'ⱼ[ψ(e⃗)/R] ∘ eⱼ`. -/
theorem req_rel {i : Fin ds.length} (hr : (ds.entry i).D.side = .right) (j : Fin (ds.entry i).D.m)
    {Ks : Fin ((ds.entry i).D.n + 1) → GFExp S'} {es : Fin (ds.entry i).D.m → GExp S'}
    (hes : ∀ k, HasType (Ctx.empty S' 0) (es k)
      ((S'.facPremDom (ds.entry i).fac k).subst Ks) ((S'.facPremCod (ds.entry i).fac k).subst Ks))
    {A B : GFExp S'}
    (h : HasType (Ctx.empty S' 0)
      (.comp (.nt ((ds.entry i).nt j) fun p => Ks p.succ)
        (Entry.mapSelf (S'.facPremDom (ds.entry i).fac j) (Ks 0) (fun p => Ks p.succ)
          (.fac (ds.entry i).fac Ks es))) A B) :
    Rel ds.theory A B
      (.comp (.nt ((ds.entry i).nt j) fun p => Ks p.succ)
        (Entry.mapSelf (S'.facPremDom (ds.entry i).fac j) (Ks 0) (fun p => Ks p.succ)
          (.fac (ds.entry i).fac Ks es)))
      ((ds.entry i).rnatArg j Ks es) := by
  have hψ : HasType (Ctx.empty S' 0) (.fac (ds.entry i).fac Ks es)
      ((S'.facDom (ds.entry i).fac).subst Ks) ((S'.facCod (ds.entry i).fac).subst Ks) :=
    .fac _ _ _ hes
  let σ : Option (Fin (ds.entry i).D.m) → GExp S' := fun f => match f with
    | some k => es k
    | none => .fac (ds.entry i).fac Ks es
  have r := ds.rel_inst_entry i (req_mem hr j) rfl Ks σ fun f => by
    cases f with
    | some k =>
      have := hes k
      rw [Entry.fac, (ds.entry i).hom.facPremDom_fac, (ds.entry i).hom.facPremCod_fac] at this
      exact this
    | none =>
      have := hψ
      rw [Entry.fac, (ds.entry i).hom.facDom_fac, (ds.entry i).hom.facCod_fac] at this
      exact this
  refine r.of_eq ?_ ?_ h
  · simp only [CEq.rename, DeclEq.req, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.reqT, AExp.rename,
      AExp.subst, AExp.bind, DeclEq.mapR, FExp.mapE_rename, FExp.mapE_subst, FExp.mapE_bind]
    refine congrArg₂ AExp.comp rfl ?_
    rw [Entry.mapSelf, Entry.fac, (ds.entry i).hom.facPremDom_fac]
    congr 1
    · funext x; exact Fin.cases rfl (fun p => rfl) x
    · funext x; exact Fin.cases rfl (fun p => rfl) x
  · simp only [CEq.rename, DeclEq.req, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.reqT, AExp.rename,
      AExp.subst, AExp.bind, DeclEq.mapR, FExp.mapE_rename, FExp.mapE_subst, FExp.mapE_bind]
    refine congrArg₂ AExp.comp ?_ rfl
    rw [Entry.mapSelf, Entry.fac, (ds.entry i).hom.facPremCod_fac]
    congr 1
    · funext x; exact Fin.cases rfl (fun p => rfl) x
    · funext x; exact Fin.cases rfl (fun p => rfl) x

/-! ### `RCEQ` -/

/-- Hagino, `RCEQ` of a right object, in the free category of the sequence: if
`αₖ ∘ Eₖ[g/R] ≡ E'ₖ[g/R] ∘ fₖ` for every `k`, then `g ≡ ψ(f⃗)`. -/
theorem rceq_rel {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    {Ms : Fin ((ds.entry i).D.n + 1) → GFExp S'} {g : GExp S'} {fs : Fin (ds.entry i).D.m → GExp S'}
    (hg : HasType (Ctx.empty S' 0) g ((S'.facDom (ds.entry i).fac).subst Ms)
      ((S'.facCod (ds.entry i).fac).subst Ms))
    (hfs : ∀ k, HasType (Ctx.empty S' 0) (fs k)
      ((S'.facPremDom (ds.entry i).fac k).subst Ms) ((S'.facPremCod (ds.entry i).fac k).subst Ms))
    (hprem : ∀ k, ∃ A B, Rel ds.theory A B
      (.comp (.nt ((ds.entry i).nt k) fun p => Ms p.succ)
        ((S'.facPremDom (ds.entry i).fac k).mapE Ms (Fin.cons g fun p => .id (Ms p.succ))))
      (.comp ((S'.facPremCod (ds.entry i).fac k).mapE Ms (Fin.cons g fun p => .id (Ms p.succ)))
        (fs k))) :
    Rel ds.theory ((S'.facDom (ds.entry i).fac).subst Ms) ((S'.facCod (ds.entry i).fac).subst Ms)
      g (.fac (ds.entry i).fac Ms fs) := by
  let σ : Option (Fin (ds.entry i).D.m) → GExp S' := fun f => match f with
    | some k => fs k
    | none => g
  have hσ : ∀ f, HasType (Ctx.empty S' 0) (σ f)
      ((((DeclEq.rceq (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid hr).rename (ds.entry i).hom).ρ f).1.subst Ms)
      ((((DeclEq.rceq (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid hr).rename (ds.entry i).hom).ρ f).2.subst Ms) := fun f => by
    cases f with
    | some k =>
      have := hfs k
      rw [Entry.fac, (ds.entry i).hom.facPremDom_fac, (ds.entry i).hom.facPremCod_fac] at this
      exact this
    | none =>
      have := hg
      rw [Entry.fac, (ds.entry i).hom.facDom_fac, (ds.entry i).hom.facCod_fac] at this
      exact this
  have r := Rel.inst (entry_declEqs_mem_theory i (rceq_mem hr)) Ms σ hσ
      fun (k : Fin (ds.entry i).D.m) => by
    obtain ⟨A, B, rk⟩ := hprem k
    refine rk.of_eq ?_ ?_ (TEq.lhs_ty _)
    · simp only [CEq.rename, DeclEq.rceq, TEq.inst, TEq.rename, DeclEq.reqT, AExp.rename,
        AExp.subst, AExp.bind, DeclEq.mapR, FExp.mapE_rename, FExp.mapE_subst, FExp.mapE_bind]
      refine congrArg₂ AExp.comp rfl ?_
      rw [Entry.fac, (ds.entry i).hom.facPremDom_fac]
      congr 1
      funext x; exact Fin.cases rfl (fun p => rfl) x
    · simp only [CEq.rename, DeclEq.rceq, TEq.inst, TEq.rename, DeclEq.reqT, AExp.rename,
        AExp.subst, AExp.bind, DeclEq.mapR, FExp.mapE_rename, FExp.mapE_subst, FExp.mapE_bind]
      refine congrArg₂ AExp.comp ?_ rfl
      rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]
      congr 1
      funext x; exact Fin.cases rfl (fun p => rfl) x
  exact r.of_eq rfl rfl hg

/-! ### `LFEQ`, `RFEQ` -/

theorem feq_mem {i : Fin ds.length} (left : Bool)
    (hside : (ds.entry i).D.side = if left then .left else .right) :
    DeclEq.feq (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i) left hside ∈
      (ds.entry i).S.declEqs (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i)
        (ds.entry i).valid := by
  unfold CSig.declEqs
  split
  · next h =>
    cases left
    · simp only [Bool.false_eq_true, ↓reduceIte] at hside; rw [hside] at h; cases h
    · exact .inr (.inr rfl)
  · next h =>
    cases left
    · exact .inr (.inr rfl)
    · simp only [↓reduceIte] at hside; rw [hside] at h; cases h

/-- Inversion of the typing of `F(e⃗)`. -/
theorem _root_.CPL.AExp.HasType.fn_inv' {S : CSig} {V : Type} {l k : ℕ} {ρ : Ctx S V l}
    {v : Fin k → Var} {F : S.Γ.Sym k v} {es : Fin k → AExp S V l} {A B : FExp S.Γ l}
    (h : HasType ρ (.fn F es) A B) :
    ∃ Ks Ls : Fin k → FExp S.Γ l,
      (∀ j, HasType ρ (es j) ((v j).src (Ks j) (Ls j)) ((v j).tgt (Ks j) (Ls j))) ∧
      (∀ j, v j = .fixed → es j = .id (Ks j)) ∧ A = .app F Ks ∧ B = .app F Ls := by
  cases h with
  | fn _ _ Ks Ls hes hfix => exact ⟨Ks, Ls, hes, hfix, rfl, rfl⟩

/-- `LFEQ`/`RFEQ` in the free category of the sequence: `F(e⃗)` is its expansion
(`Entry.fnExpand`). -/
theorem feq_eqv {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'} {A B : GFExp S'}
    (h : HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) A B) :
    Eqv ds.theory (.fn (ds.entry i).sym es) ((ds.entry i).fnExpand es) := by
  obtain ⟨Ks, Ls, hes, hfix, rfl, rfl⟩ := h.fn_inv'
  have hKL : ∀ p, (ds.entry i).D.extVar p = .fixed → Ks p = Ls p := fun p hp => by
    have := hes p
    rw [hfix p hp, hp] at this
    exact (HasType.unique (.id _) this).2
  have hA : (ds.entry i).fnObjA es = Ks := funext fun p => by
    simp only [Entry.fnObjA, ← (hes p).eq_type, Var.src_src_tgt]
  have hB : (ds.entry i).fnObjB es = Ls := funext fun p => by
    by_cases hp : (ds.entry i).D.extVar p = .fixed
    · simp only [Entry.fnObjB, hp, ↓reduceIte, hA, hKL p hp]
    · simp only [Entry.fnObjB, hp, ↓reduceIte, ← (hes p).eq_type, Var.tgt_src_tgt]
  have hArg : (ds.entry i).fnArg es = es := funext fun p => by
    by_cases hp : (ds.entry i).D.extVar p = .fixed
    · simp only [Entry.fnArg, hp, ↓reduceIte, hA, hfix p hp]
    · simp only [Entry.fnArg, hp, ↓reduceIte]
  have hoA : ∀ j, ((DeclEq.objA (ds.entry i).S (ds.entry i).D j).rename
      (ds.entry i).hom.fsig).subst (Fin.append Ks Ls) = Ks j := fun j => Fin.append_left _ _ _
  have hoB : ∀ j, ((DeclEq.objB (ds.entry i).S (ds.entry i).D j).rename
      (ds.entry i).hom.fsig).subst (Fin.append Ks Ls) = Ls j := fun j => by
    unfold DeclEq.objB
    split
    · next hj => exact (hoA j).trans (hKL j hj)
    · exact Fin.append_right _ _ _
  have hσ : ∀ left (hside : (ds.entry i).D.side = if left then .left else .right) j,
      HasType (Ctx.empty S' 0) (es j)
        ((((DeclEq.feq (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i) left
          hside).rename (ds.entry i).hom).ρ j).1.subst (Fin.append Ks Ls))
        ((((DeclEq.feq (ds.entry i).S (ds.entry i).D (ds.entry_noFree CSig.empty_noFree i) left
          hside).rename (ds.entry i).hom).ρ j).2.subst (Fin.append Ks Ls)) := fun left hside j => by
    simp only [CEq.rename, DeclEq.feq, CEq.ofTEq, Ctx.rename, DeclEq.ρ₂, Var.src_rename,
      Var.tgt_rename]
    have h := hes j
    rw [← hoA j, ← hoB j] at h
    revert h
    cases (ds.entry i).D.extVar j <;> exact id
  have ht : HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) (.app (ds.entry i).sym Ks)
      (.app (ds.entry i).sym Ls) := .fn _ _ _ _ hes hfix
  rcases hs : (ds.entry i).D.side with _ | _
  · have hside : (ds.entry i).D.side = if true then .left else .right := hs
    refine (ds.rel_inst_entry i (feq_mem true hside) rfl _ es (hσ true hside)).of_eq ?_ ?_ ht |>.eqv
    · simp only [CEq.rename, DeclEq.feq, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.fnH,
        AExp.rename, AExp.subst, AExp.bind]
      refine congrArg (AExp.fn _) (funext fun j => ?_)
      unfold DeclEq.hArg
      split
      · next hj => simp only [AExp.rename, AExp.subst, AExp.bind, hoA, hfix j hj]
      · rfl
    · simp only [CEq.rename, DeclEq.feq, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.psiH,
        DeclEq.fArg, DeclEq.mapH, AExp.rename, AExp.subst, AExp.bind, FExp.mapE_rename,
        FExp.mapE_subst, FExp.mapE_bind, Entry.fnExpand, Entry.fnMap, Entry.fnFacObjs,
        Entry.fnObjX, Entry.fnParams, hs, hA, hB, hArg]
      have hK : (fun x => ((DeclEq.KA (ds.entry i).S (ds.entry i).D true x).rename
          (ds.entry i).hom.fsig).subst (Fin.append Ks Ls)) = Fin.cons (.app (ds.entry i).sym Ls) Ks :=
        funext fun x => Fin.cases (congrArg (FExp.app _) (funext hoB)) hoA x
      have hX : (fun x => (AExp.rename (ds.entry i).hom (DeclEq.argsH (ds.entry i).S (ds.entry i).D
          true x)).subst (Fin.append Ks Ls) |>.bind es) =
          Fin.cons (.id (.app (ds.entry i).sym Ls)) es :=
        funext fun x => Fin.cases (congrArg AExp.id (congrArg (FExp.app _) (funext hoB)))
          (fun j => by
            show ((AExp.rename _ (DeclEq.hArg _ _ j)).subst _).bind es = es j
            unfold DeclEq.hArg
            split
            · next hj => simp only [AExp.rename, AExp.subst, AExp.bind, hoA, hfix j hj]
            · rfl) x
      simp only [DeclEq.KPsi, ↓reduceIte, hK, hX, Entry.fac, Entry.nt,
        (ds.entry i).hom.facPremCod_fac, (ds.entry i).hom.facPremDom_fac, hoB]
      rfl
  · have hside : (ds.entry i).D.side = if false then .left else .right := hs
    refine (ds.rel_inst_entry i (feq_mem false hside) rfl _ es (hσ false hside)).of_eq ?_ ?_ ht |>.eqv
    · simp only [CEq.rename, DeclEq.feq, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.fnH,
        AExp.rename, AExp.subst, AExp.bind]
      refine congrArg (AExp.fn _) (funext fun j => ?_)
      unfold DeclEq.hArg
      split
      · next hj => simp only [AExp.rename, AExp.subst, AExp.bind, hoA, hfix j hj]
      · rfl
    · simp only [CEq.rename, DeclEq.feq, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.psiH,
        DeclEq.fArg, DeclEq.mapH, AExp.rename, AExp.subst, AExp.bind, FExp.mapE_rename,
        FExp.mapE_subst, FExp.mapE_bind, Entry.fnExpand, Entry.fnMap, Entry.fnFacObjs,
        Entry.fnObjX, Entry.fnParams, hs, hA, hB, hArg]
      have hK : (fun x => ((DeclEq.KA (ds.entry i).S (ds.entry i).D false x).rename
          (ds.entry i).hom.fsig).subst (Fin.append Ks Ls)) = Fin.cons (.app (ds.entry i).sym Ks) Ks :=
        funext fun x => Fin.cases (congrArg (FExp.app _) (funext hoA)) hoA x
      have hKB : (fun x => ((DeclEq.KB (ds.entry i).S (ds.entry i).D false x).rename
          (ds.entry i).hom.fsig).subst (Fin.append Ks Ls)) = Fin.cons (.app (ds.entry i).sym Ks) Ls :=
        funext fun x => Fin.cases (congrArg (FExp.app _) (funext hoA)) hoB x
      have hX : (fun x => (AExp.rename (ds.entry i).hom (DeclEq.argsH (ds.entry i).S (ds.entry i).D
          false x)).subst (Fin.append Ks Ls) |>.bind es) =
          Fin.cons (.id (.app (ds.entry i).sym Ks)) es :=
        funext fun x => Fin.cases (congrArg AExp.id (congrArg (FExp.app _) (funext hoA)))
          (fun j => by
            show ((AExp.rename _ (DeclEq.hArg _ _ j)).subst _).bind es = es j
            unfold DeclEq.hArg
            split
            · next hj => simp only [AExp.rename, AExp.subst, AExp.bind, hoA, hfix j hj]
            · rfl) x
      simp only [DeclEq.KPsi, Bool.false_eq_true, ↓reduceIte, hK, hKB, hX, Entry.fac, Entry.nt,
        (ds.entry i).hom.facPremCod_fac, (ds.entry i).hom.facPremDom_fac, hoA]
      rfl

/-- The objects and arguments of the expansion of a typed `F(e⃗) : F(K⃗) → F(L⃗)`. -/
theorem fn_objs {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'}
    {Ks Ls : Fin (ds.entry i).D.n → GFExp S'}
    (h : HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) (.app (ds.entry i).sym Ks)
      (.app (ds.entry i).sym Ls)) :
    (ds.entry i).fnObjA es = Ks ∧ (ds.entry i).fnObjB es = Ls ∧ (ds.entry i).fnArg es = es := by
  obtain ⟨Ks', Ls', hes, hfix, hK, hL⟩ := h.fn_inv'
  injection hK with _ _ _ hK
  injection hL with _ _ _ hL
  subst hK hL
  have hKL : ∀ p, (ds.entry i).D.extVar p = .fixed → Ks p = Ls p := fun p hp => by
    have := hes p
    rw [hfix p hp, hp] at this
    exact (HasType.unique (.id _) this).2
  have hA : (ds.entry i).fnObjA es = Ks := funext fun p => by
    simp only [Entry.fnObjA, ← (hes p).eq_type, Var.src_src_tgt]
  refine ⟨hA, funext fun p => ?_, funext fun p => ?_⟩
  · by_cases hp : (ds.entry i).D.extVar p = .fixed
    · simp only [Entry.fnObjB, hp, ↓reduceIte, hA, hKL p hp]
    · simp only [Entry.fnObjB, hp, ↓reduceIte, ← (hes p).eq_type, Var.tgt_src_tgt]
  · by_cases hp : (ds.entry i).D.extVar p = .fixed
    · simp only [Entry.fnArg, hp, ↓reduceIte, hA, hfix p hp]
    · simp only [Entry.fnArg, hp, ↓reduceIte]

/-- The expansion of `R(e⃗) : R(K⃗) → R(L⃗)` for a right object `R`, by `RFEQ`. -/
theorem fnExpand_right {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
    {es : Fin (ds.entry i).D.n → GExp S'} {Ks Ls : Fin (ds.entry i).D.n → GFExp S'}
    (h : HasType (Ctx.empty S' 0) (.fn (ds.entry i).sym es) (.app (ds.entry i).sym Ks)
      (.app (ds.entry i).sym Ls)) :
    (ds.entry i).fnExpand es = .fac (ds.entry i).fac (Fin.cons (.app (ds.entry i).sym Ks) Ls)
      fun k => .comp ((S'.facPremCod (ds.entry i).fac k).mapE
          (Fin.cons (.app (ds.entry i).sym Ks) Ks) (Fin.cons (.id (.app (ds.entry i).sym Ks)) es))
        (.comp (.nt ((ds.entry i).nt k) Ks) ((S'.facPremDom (ds.entry i).fac k).mapE
          (Fin.cons (.app (ds.entry i).sym Ks) Ks) (Fin.cons (.id (.app (ds.entry i).sym Ks)) es))) := by
  obtain ⟨hA, hB, hArg⟩ := fn_objs h
  simp only [Entry.fnExpand, Entry.fnMap, Entry.fnFacObjs, Entry.fnObjX, Entry.fnParams, hr, hA,
    hB, hArg]

end DeclSeq

end CPL
