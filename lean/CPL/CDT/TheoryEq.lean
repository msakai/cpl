module

public import CPL.CDT.Decl
public import CPL.CSL.MapExp
public import CPL.CSL.Rename
public import CPL.CSL.FreeInitial

/-!
# The equations `LEQᵢ`, `LCEQ`, `REQᵢ`, `RCEQ` of a CDT declaration (Hagino, Def 3.4.1)

A declaration `D` over `⟨Γ, Δ, Ψ⟩` gives, in the extended signature, the equations

* for a left object: `LEQᵢ` (`DeclEq.leq`) and `LCEQ` (`DeclEq.lceq`),
* for a right object: `REQᵢ` (`DeclEq.req`) and `RCEQ` (`DeclEq.rceq`).

They have `n + 1` object variables `X, A₁, …, Aₙ` (variable `0` is `X`) and the morphism
variables `fᵢ : Eᵢ[X, A⃗] → Eᵢ'[X, A⃗]` (`some i`) and `g : L(A⃗) → X` (resp. `X → R(A⃗)`)
(`none`): the premises and the conclusion of `ψ`.

The equations use `E[e⃗]` (`FExp.mapE`), which needs the signature to have no free-variant functor
symbols (`FSig.NoFree`). This holds for the empty signature and is preserved by declarations
(`Decl.extΓ_noFree`, thanks to `Decl.extVar`).

The functor equations `LFEQ`/`RFEQ` are in `CPL/CDT/TheoryFEQ.lean`, the theory extension in
`CPL/CDT/Theory.lean`.
-/

@[expose] public section

namespace CPL

open CategoryTheory FExp AExp

namespace Decl

variable {Γ : FSig} (D : Decl Γ)

/-- Declarations preserve the absence of free-variant functor symbols. -/
theorem extΓ_noFree (hΓ : Γ.NoFree) : D.extΓ.NoFree := by
  intro k v F j
  cases F with
  | old F => exact hΓ F j
  | new => exact D.extVar_ne_free j

/-! ### Bounds on the variances of the parameters -/

theorem le_var_left (h : D.side = .left) (i : Fin D.m) (j : Fin D.n) :
    D.paramVarDom i j ≤ D.var j ∧ .neg * D.paramVarCod i j ≤ D.var j := by
  have := Finset.le_sup (f := fun i => D.paramVarDom i ⊔ negSeq (D.paramVarCod i))
    (Finset.mem_univ i) j
  simp only [var, h]
  exact ⟨le_trans le_sup_left this, le_trans le_sup_right this⟩

theorem le_var_right (h : D.side = .right) (i : Fin D.m) (j : Fin D.n) :
    .neg * D.paramVarDom i j ≤ D.var j ∧ D.paramVarCod i j ≤ D.var j := by
  have := Finset.le_sup (f := fun i => negSeq (D.paramVarDom i) ⊔ D.paramVarCod i)
    (Finset.mem_univ i) j
  simp only [var, h]
  exact ⟨le_trans le_sup_left this, le_trans le_sup_right this⟩

end Decl

namespace FExp

variable {S : CSig} {V : Type} {l : ℕ}

/-- An identity satisfies `ArgOK` for every variance. -/
theorem ArgOK.id {ρ : AExp.Ctx S V l} (u w : Var) (K : FExp S.Γ l) :
    ArgOK ρ u w (.id K) K K := by
  cases w
  · exact .inr (.inr ⟨.inl rfl, by rw [Var.src_self, Var.tgt_self]; exact .id K⟩)
  · exact .inr (.inr ⟨.inr rfl, by rw [Var.src_self, Var.tgt_self]; exact .id K⟩)
  · exact .inl rfl
  · exact .inr (.inl ⟨rfl, rfl, rfl⟩)

end FExp

namespace DeclEq

variable (S : CSig) (D : Decl S.Γ)

/-- `Eᵢ` as an expression of the extended signature, in the variables `L, X₁, …, Xₙ`. -/
abbrev E (i : Fin D.m) : FExp (S.extend D).Γ (D.n + 1) := D.facPremDom i

/-- `Eᵢ'` as an expression of the extended signature. -/
abbrev E' (i : Fin D.m) : FExp (S.extend D).Γ (D.n + 1) := D.facPremCod i

/-! ### `LEQᵢ`, `LCEQ`, `REQᵢ`, `RCEQ` -/

/-- The morphism variables `fᵢ` (`some i`) and `g` (`none`), over the object variables
`X, A₁, …, Aₙ`. -/
def ρ₁ : AExp.Ctx (S.extend D) (Option (Fin D.m)) (D.n + 1)
  | some i => (D.facPremDom i, D.facPremCod i)
  | none => (D.facDom, D.facCod)

/-- The substitution `L(A⃗)/L, A⃗/X⃗`. -/
abbrev selfK : Fin (D.n + 1) → FExp (S.extend D).Γ (D.n + 1) :=
  Fin.cons D.newAppParams fun j => .var j.succ

/-- `ψ(f₁, …, fₘ) : L(A⃗) → X` (resp. `X → R(A⃗)`). -/
def psiF : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1) :=
  .fac (S.newFac D) .var fun i => .var (some i)

theorem psiF_hasType : HasType (ρ₁ S D) (psiF S D) D.facDom D.facCod := by
  have h := HasType.fac (ρ := ρ₁ S D) (S.newFac D) .var (fun i => .var (some i))
    (fun i => by
      rw [FExp.subst_var, FExp.subst_var]
      exact HasType.var (ρ := ρ₁ S D) (some i))
  rw [FExp.subst_var, FExp.subst_var] at h
  exact h

theorem g_hasType : HasType (ρ₁ S D) (.var none) D.facDom D.facCod :=
  HasType.var (ρ := ρ₁ S D) none

/-- `αᵢ` at `A⃗ = X₁, …, Xₙ`. -/
def alphaA (i : Fin D.m) : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1) :=
  .nt (S.newNT D i) fun j => .var j.succ

theorem substSelf_subst {l : ℕ} (F : FExp S.Γ (D.n + 1)) (Bs : Fin D.n → FExp D.extΓ l) :
    (D.substSelf F).subst Bs = (F.rename D.inclΓ).subst (Fin.cons (D.newApp Bs) Bs) := by
  rw [Decl.substSelf, FExp.subst_subst]
  congr 1
  funext x
  refine Fin.cases rfl (fun j => rfl) x

theorem alphaA_hasType (i : Fin D.m) :
    HasType (ρ₁ S D) (alphaA S D i) ((E S D i).subst (selfK S D))
      ((E' S D i).subst (selfK S D)) := by
  have h := HasType.nt (ρ := ρ₁ S D) (S.newNT D i) fun j => .var j.succ
  have e₁ := substSelf_subst S D (D.dom i) fun j => .var j.succ
  have e₂ := substSelf_subst S D (D.cod i) fun j => .var j.succ
  exact (congrArg₂ (HasType (ρ₁ S D) (alphaA S D i)) e₁ e₂) ▸ h

variable {S D}

theorem varity_E (i : Fin D.m) (j : Fin D.n) : (E S D i).varity j.succ = D.paramVarDom i j := by
  exact congrFun (FExp.varity_rename _ _) _

theorem varity_E' (i : Fin D.m) (j : Fin D.n) : (E' S D i).varity j.succ = D.paramVarCod i j := by
  exact congrFun (FExp.varity_rename _ _) _

theorem varity_E_zero (hD : D.Valid) (i : Fin D.m) :
    (E S D i).varity 0 = .pos ∨ (E S D i).varity 0 = .free := by
  have := ((D.valid_iff.1 hD) i).1
  rwa [E, Decl.facPremDom, FExp.varity_rename]

theorem varity_E'_zero (hD : D.Valid) (i : Fin D.m) :
    (E' S D i).varity 0 = .pos ∨ (E' S D i).varity 0 = .free := by
  have := ((D.valid_iff.1 hD) i).2.1
  rwa [E', Decl.facPremCod, FExp.varity_rename]

variable (S D)

/-- The arguments `x/L, I/X₁, …, I/Xₙ` of `Eᵢ[x/L]` (Hagino's footnote 8). -/
abbrev argsX (x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)) :
    Fin (D.n + 1) → AExp (S.extend D) (Option (Fin D.m)) (D.n + 1) :=
  Fin.cons x fun j => .id (.var j.succ)

/-- `F[x/L]` for a left object, `x : L(A⃗) → X`. -/
def mapL (x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)) (F : FExp (S.extend D).Γ (D.n + 1)) :
    AExp (S.extend D) (Option (Fin D.m)) (D.n + 1) :=
  F.mapE (selfK S D) (argsX S D x)

/-- `F[x/R]` for a right object, `x : X → R(A⃗)`. -/
def mapR (x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)) (F : FExp (S.extend D).Γ (D.n + 1)) :
    AExp (S.extend D) (Option (Fin D.m)) (D.n + 1) :=
  F.mapE .var (argsX S D x)

variable {S D}

theorem facDom_left (hl : D.side = .left) : D.facDom = D.newAppParams := by
  simp [Decl.facDom, hl]

theorem facCod_left (hl : D.side = .left) : D.facCod = .var 0 := by
  simp [Decl.facCod, hl]

theorem facDom_right (hr : D.side = .right) : D.facDom = .var 0 := by
  simp [Decl.facDom, hr]

theorem facCod_right (hr : D.side = .right) : D.facCod = D.newAppParams := by
  simp [Decl.facCod, hr]

theorem cons_var_zero {Γ' : FSig} {n : ℕ} :
    (Fin.cons (.var 0) fun j : Fin n => .var j.succ : Fin (n + 1) → FExp Γ' (n + 1)) = .var :=
  Fin.cons_self_tail _

theorem mapL_hasType (hS : S.Γ.NoFree) (hl : D.side = .left)
    {x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)}
    (hx : HasType (ρ₁ S D) x D.facDom D.facCod) (F : FExp (S.extend D).Γ (D.n + 1))
    (hF : F.varity 0 = .pos ∨ F.varity 0 = .free) :
    HasType (ρ₁ S D) (mapL S D x F) (F.subst (selfK S D)) F := by
  have h := mapE_hasType (ρ := ρ₁ S D) (D.extΓ_noFree hS) F (K := selfK S D) (L := .var)
    (es := argsX S D x)
    (u := .pos) (.inl rfl) fun i => by
      refine Fin.cases ?_ (fun j => ?_) i
      · rcases hF with hF | hF
        · refine .inr (.inr ⟨.inl hF, ?_⟩)
          rw [hF]
          rw [facDom_left hl, facCod_left hl] at hx
          exact hx
        · exact .inl hF
      · exact ArgOK.id _ _ _
  rw [FExp.subst_var] at h
  exact h

theorem mapR_hasType (hS : S.Γ.NoFree) (hr : D.side = .right)
    {x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)}
    (hx : HasType (ρ₁ S D) x D.facDom D.facCod) (F : FExp (S.extend D).Γ (D.n + 1))
    (hF : F.varity 0 = .pos ∨ F.varity 0 = .free) :
    HasType (ρ₁ S D) (mapR S D x F) F (F.subst (selfK S D)) := by
  have h := mapE_hasType (ρ := ρ₁ S D) (D.extΓ_noFree hS) F (K := .var) (L := selfK S D)
    (es := argsX S D x)
    (u := .pos) (.inl rfl) fun i => by
      refine Fin.cases ?_ (fun j => ?_) i
      · rcases hF with hF | hF
        · refine .inr (.inr ⟨.inl hF, ?_⟩)
          rw [hF]
          rw [facDom_right hr, facCod_right hr] at hx
          exact hx
        · exact .inl hF
      · exact ArgOK.id _ _ _
  rw [FExp.subst_var] at h
  exact h

variable (S D)

/-- The equation `Eᵢ'[x/L] ∘ αᵢ = fᵢ ∘ Eᵢ[x/L]` of a left object: `LEQᵢ` for `x = ψ(f⃗)`, and
the `i`-th premise of `LCEQ` for `x = g`. -/
def leqT (hS : S.Γ.NoFree) (hD : D.Valid) (hl : D.side = .left)
    (x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1))
    (hx : HasType (ρ₁ S D) x D.facDom D.facCod) (i : Fin D.m) : TEq (ρ₁ S D) where
  lhs := .comp (mapL S D x (E' S D i)) (alphaA S D i)
  rhs := .comp (.var (some i)) (mapL S D x (E S D i))
  dom := (E S D i).subst (selfK S D)
  cod := E' S D i
  lhs_ty := .comp (mapL_hasType hS hl hx _ (varity_E'_zero hD i)) (alphaA_hasType S D i)
  rhs_ty := .comp (HasType.var (ρ := ρ₁ S D) (some i))
    (mapL_hasType hS hl hx _ (varity_E_zero hD i))

/-- The equation `αᵢ ∘ Eᵢ[x/R] = Eᵢ'[x/R] ∘ fᵢ` of a right object: `REQᵢ` for `x = ψ(f⃗)`, and
the `i`-th premise of `RCEQ` for `x = g`. -/
def reqT (hS : S.Γ.NoFree) (hD : D.Valid) (hr : D.side = .right)
    (x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1))
    (hx : HasType (ρ₁ S D) x D.facDom D.facCod) (i : Fin D.m) : TEq (ρ₁ S D) where
  lhs := .comp (alphaA S D i) (mapR S D x (E S D i))
  rhs := .comp (mapR S D x (E' S D i)) (.var (some i))
  dom := E S D i
  cod := (E' S D i).subst (selfK S D)
  lhs_ty := .comp (alphaA_hasType S D i) (mapR_hasType hS hr hx _ (varity_E_zero hD i))
  rhs_ty := .comp (mapR_hasType hS hr hx _ (varity_E'_zero hD i))
    (HasType.var (ρ := ρ₁ S D) (some i))

/-- The conclusion `g = ψ(f₁, …, fₘ)` of `LCEQ` and `RCEQ`. -/
def uniqT : TEq (ρ₁ S D) where
  lhs := .var none
  rhs := psiF S D
  dom := D.facDom
  cod := D.facCod
  lhs_ty := g_hasType S D
  rhs_ty := psiF_hasType S D

/-- Hagino, Def 3.4.1: `LEQᵢ`: `Eᵢ'[ψ(f⃗)/L] ∘ αᵢ = fᵢ ∘ Eᵢ[ψ(f⃗)/L]`. -/
def leq (hS : S.Γ.NoFree) (hD : D.Valid) (hl : D.side = .left) (i : Fin D.m) :
    CEq (S.extend D) :=
  .ofTEq (leqT S D hS hD hl (psiF S D) (psiF_hasType S D) i)

/-- Hagino, Def 3.4.1: `LCEQ`,
`E₁'[g/L] ∘ α₁ = f₁ ∘ E₁[g/L] ∧ … ⇒ g = ψ(f₁, …, fₘ)`. -/
def lceq (hS : S.Γ.NoFree) (hD : D.Valid) (hl : D.side = .left) : CEq (S.extend D) :=
  ⟨D.n + 1, Option (Fin D.m), ρ₁ S D, D.m,
    leqT S D hS hD hl (.var none) (g_hasType S D), uniqT S D⟩

/-- Hagino, Def 3.4.1: `REQᵢ`: `αᵢ ∘ Eᵢ[ψ(f⃗)/R] = Eᵢ'[ψ(f⃗)/R] ∘ fᵢ`. -/
def req (hS : S.Γ.NoFree) (hD : D.Valid) (hr : D.side = .right) (i : Fin D.m) :
    CEq (S.extend D) :=
  .ofTEq (reqT S D hS hD hr (psiF S D) (psiF_hasType S D) i)

/-- Hagino, Def 3.4.1: `RCEQ`,
`α₁ ∘ E₁[g/R] = E₁'[g/R] ∘ f₁ ∧ … ⇒ g = ψ(f₁, …, fₘ)`. -/
def rceq (hS : S.Γ.NoFree) (hD : D.Valid) (hr : D.side = .right) : CEq (S.extend D) :=
  ⟨D.n + 1, Option (Fin D.m), ρ₁ S D, D.m,
    reqT S D hS hD hr (.var none) (g_hasType S D), uniqT S D⟩

end DeclEq

end CPL
