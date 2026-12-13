module

public import CPL.CDT.Decl
public import CPL.CSL.MapExp
public import CPL.CSL.Rename
public import CPL.CSL.FreeInitial

/-!
# CDT declarations as CSL theory extensions (Hagino, Section 3.4)

A declaration `D` over `⟨Γ, Δ, Ψ⟩` gives the equations

* for a left object: `LEQᵢ`, `LCEQ`, `LFEQ`,
* for a right object: `REQᵢ`, `RCEQ`, `RFEQ`,

in the extended signature (`Decl.eqs`), and the theory extension
`⟨Γ, Δ, Ψ, Θ⟩ → ⟨Γ ∪ {L}, Δ ∪ {α⃗}, Ψ ∪ {ψ}, σΘ ∪ {…}⟩` (Def 3.4.1, `Decl.theory`). A sequence of
declarations gives a sequence of theory extensions starting from the empty theory
(Def 3.4.3, `DeclSeq.theory`).

The equations use `E[e⃗]` (`FExp.mapE`), which needs the signature to have no free-variant functor
symbols (`FSig.NoFree`). This holds for the empty signature and is preserved by declarations
(`Decl.extΓ_noFree`, thanks to `Decl.extVar`).

## Variables of the equations

* `LEQᵢ`, `LCEQ` (and `REQᵢ`, `RCEQ`) have `n + 1` object variables `X, A₁, …, Aₙ` (variable `0`
  is `X`) and the morphism variables `fᵢ : Eᵢ[X, A⃗] → Eᵢ'[X, A⃗]` (`some i`) and
  `g : L(A⃗) → X` (resp. `X → R(A⃗)`) (`none`): the premises and the conclusion of `ψ`.
* `LFEQ` (and `RFEQ`) has `2n` object variables `A₁, …, Aₙ, B₁, …, Bₙ` and the morphism variables
  `hⱼ : Aⱼ →^{vⱼ} Bⱼ`, where `vⱼ` is the variance of `L` in `Xⱼ`. For `vⱼ = ⊤`, `Bⱼ` is `Aⱼ` and
  `hⱼ` is the identity, as the typing rule of `L(h₁, …, hₙ)` demands.
-/

@[expose] public section

namespace CPL

open CategoryTheory FExp AExp

universe v u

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

@[simp] theorem Var.pos_mul (a : Var) : Var.pos * a = a := by cases a <;> rfl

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

/-! ### `LFEQ`, `RFEQ` -/

/-- The object variable `Aⱼ` of `LFEQ`/`RFEQ`. -/
abbrev objA (j : Fin D.n) : FExp (S.extend D).Γ (D.n + D.n) := .var (Fin.castAdd D.n j)

/-- The object variable `Bⱼ` of `LFEQ`/`RFEQ`; it is `Aⱼ` when `L` has fixed variance in `Xⱼ`. -/
def objB (j : Fin D.n) : FExp (S.extend D).Γ (D.n + D.n) :=
  if D.extVar j = .fixed then objA S D j else .var (Fin.natAdd D.n j)

/-- The morphism variables `hⱼ : Aⱼ →^{vⱼ} Bⱼ`. -/
def ρ₂ : AExp.Ctx (S.extend D) (Fin D.n) (D.n + D.n) :=
  fun j => ((D.extVar j).src (objA S D j) (objB S D j), (D.extVar j).tgt (objA S D j) (objB S D j))

/-- `hⱼ`, or the identity when `L` has fixed variance in `Xⱼ`. -/
def hArg (j : Fin D.n) : AExp (S.extend D) (Fin D.n) (D.n + D.n) :=
  if D.extVar j = .fixed then .id (objA S D j) else .var j

theorem hArg_hasType (j : Fin D.n) :
    HasType (ρ₂ S D) (hArg S D j) ((D.extVar j).src (objA S D j) (objB S D j))
      ((D.extVar j).tgt (objA S D j) (objB S D j)) := by
  by_cases h : D.extVar j = .fixed
  · simp only [hArg, objB, h, ↓reduceIte, Var.src_self, Var.tgt_self]
    exact .id _
  · simp only [hArg, h, ↓reduceIte]
    exact HasType.var (ρ := ρ₂ S D) j

/-- `hⱼ` may be put in a position of `Eᵢ` or `Eᵢ'` where `Xⱼ` has variance `w`, in direction
`d`, as soon as `d • w ⊑ vⱼ`. -/
theorem hArg_argOK {d w : Var} (hd : d = .pos ∨ d = .neg) (j : Fin D.n)
    (hw : d * w ≤ D.var j) : ArgOK (ρ₂ S D) d w (hArg S D j) (objA S D j) (objB S D j) := by
  by_cases hf : D.extVar j = .fixed
  · have hB : objB S D j = objA S D j := by simp [objB, hf]
    simp only [hArg, hf, ↓reduceIte]
    rw [hB]
    exact ArgOK.id _ _ _
  · by_cases hw0 : w = .free
    · exact .inl hw0
    have hle := le_trans hw (D.var_le_extVar j)
    have hne := D.extVar_ne_free j
    have key : (w = .pos ∨ w = .neg) ∧ d * w = D.extVar j := by
      revert hd hle hne hf hw0
      generalize D.extVar j = a; generalize d = b; generalize w = c
      revert a b c; decide
    refine .inr (.inr ⟨key.1, ?_⟩)
    simp only [hArg, hf, ↓reduceIte, key.2]
    exact HasType.var (ρ := ρ₂ S D) j

/-- `L(h₁, …, hₙ) : L(A⃗) → L(B⃗)`. -/
def fnH : AExp (S.extend D) (Fin D.n) (D.n + D.n) := .fn (S.newSym D) (hArg S D)

theorem fnH_hasType :
    HasType (ρ₂ S D) (fnH S D) (.app (S.newSym D) (objA S D)) (.app (S.newSym D) (objB S D)) :=
  .fn _ _ _ _ (hArg_hasType S D) fun j hj => by simp [hArg, hj]

/-- `L(B⃗)` (for `LFEQ`) or `R(A⃗)` (for `RFEQ`): the object at which `ψ` is taken. -/
abbrev objX (left : Bool) : FExp (S.extend D).Γ (D.n + D.n) :=
  .app (S.newSym D) (if left then objB S D else objA S D)

/-- The substitution `X/L, A⃗/X⃗`. -/
abbrev KA (left : Bool) : Fin (D.n + 1) → FExp (S.extend D).Γ (D.n + D.n) :=
  Fin.cons (objX S D left) (objA S D)

/-- The substitution `X/L, B⃗/X⃗`. -/
abbrev KB (left : Bool) : Fin (D.n + 1) → FExp (S.extend D).Γ (D.n + D.n) :=
  Fin.cons (objX S D left) (objB S D)

/-- The arguments `I/L, h⃗/X⃗` of `Eᵢ[I/L, h⃗/X⃗]` (Hagino's footnote 9). -/
abbrev argsH (left : Bool) : Fin (D.n + 1) → AExp (S.extend D) (Fin D.n) (D.n + D.n) :=
  Fin.cons (.id (objX S D left)) (hArg S D)

/-- `F[I/L, h⃗/X⃗]`. -/
def mapH (left : Bool) (F : FExp (S.extend D).Γ (D.n + 1)) :
    AExp (S.extend D) (Fin D.n) (D.n + D.n) :=
  F.mapE (KA S D left) (argsH S D left)

variable {S D}

theorem mapH_hasType (hS : S.Γ.NoFree) (left : Bool) (F : FExp (S.extend D).Γ (D.n + 1))
    {d : Var} (hd : d = .pos ∨ d = .neg) (hF : ∀ j, d * F.varity j.succ ≤ D.var j) :
    HasType (ρ₂ S D) (mapH S D left F) (d.src (F.subst (KA S D left)) (F.subst (KB S D left)))
      (d.tgt (F.subst (KA S D left)) (F.subst (KB S D left))) :=
  mapE_hasType (ρ := ρ₂ S D) (D.extΓ_noFree hS) F hd fun i =>
    Fin.cases (ArgOK.id _ _ _) (fun j => hArg_argOK S D hd j (hF j)) i

theorem subst_KB_eq (left : Bool) (F : FExp S.Γ (D.n + 1)) :
    (D.substSelf F).subst (if left then objB S D else objA S D) =
      (F.rename D.inclΓ).subst (if left then KB S D left else KA S D left) := by
  rw [substSelf_subst]
  cases left <;> rfl

variable (S D)

/-- `Eᵢ'[I/L, h⃗/X⃗] ∘ αᵢ[B⃗] ∘ Eᵢ[I/L, h⃗/X⃗]`, the `i`-th argument of `ψ` in `LFEQ`
(`left = true`, at `B⃗`), and `Eᵢ'[I/R, h⃗/X⃗] ∘ αᵢ[A⃗] ∘ Eᵢ[I/R, h⃗/X⃗]` in `RFEQ`
(`left = false`, at `A⃗`). -/
def fArg (left : Bool) (i : Fin D.m) : AExp (S.extend D) (Fin D.n) (D.n + D.n) :=
  .comp (mapH S D left (E' S D i))
    (.comp (.nt (S.newNT D i) (if left then objB S D else objA S D)) (mapH S D left (E S D i)))

/-- The substitution at which `ψ` is taken: `L(B⃗), A⃗` for `LFEQ` and `R(A⃗), B⃗` for `RFEQ`. -/
abbrev KPsi (left : Bool) : Fin (D.n + 1) → FExp (S.extend D).Γ (D.n + D.n) :=
  if left then KA S D left else KB S D left

/-- `ψ(…)` on the right of `LFEQ`/`RFEQ`. -/
def psiH (left : Bool) : AExp (S.extend D) (Fin D.n) (D.n + D.n) :=
  .fac (S.newFac D) (KPsi S D left) (fArg S D left)

variable {S D}

theorem fArg_hasType (hS : S.Γ.NoFree) (left : Bool)
    (hside : D.side = if left then .left else .right)
    (i : Fin D.m) :
    HasType (ρ₂ S D) (fArg S D left i) ((E S D i).subst (KPsi S D left))
      ((E' S D i).subst (KPsi S D left)) := by
  have hα := HasType.nt (ρ := ρ₂ S D) (S.newNT D i) (if left then objB S D else objA S D)
  have e₁ := subst_KB_eq (S := S) (D := D) left (D.dom i)
  have e₂ := subst_KB_eq (S := S) (D := D) left (D.cod i)
  cases left
  · simp only [Bool.false_eq_true, ↓reduceIte] at hside e₁ e₂ ⊢
    have hE := mapH_hasType hS false (E S D i) (d := .neg) (.inr rfl) fun j => by
      rw [varity_E]; exact (D.le_var_right hside i j).1
    have hE' := mapH_hasType hS false (E' S D i) (d := .pos) (.inl rfl) fun j => by
      rw [varity_E', Var.pos_mul]; exact (D.le_var_right hside i j).2
    exact .comp hE' (.comp (e₁ ▸ e₂ ▸ hα) hE)
  · simp only [↓reduceIte] at hside e₁ e₂ ⊢
    have hE := mapH_hasType hS true (E S D i) (d := .pos) (.inl rfl) fun j => by
      rw [varity_E, Var.pos_mul]; exact (D.le_var_left hside i j).1
    have hE' := mapH_hasType hS true (E' S D i) (d := .neg) (.inr rfl) fun j => by
      rw [varity_E']; exact (D.le_var_left hside i j).2
    exact .comp hE' (.comp (e₁ ▸ e₂ ▸ hα) hE)

theorem psiH_hasType (hS : S.Γ.NoFree) (left : Bool)
    (hside : D.side = if left then .left else .right) :
    HasType (ρ₂ S D) (psiH S D left) (.app (S.newSym D) (objA S D))
      (.app (S.newSym D) (objB S D)) := by
  have h := HasType.fac (ρ := ρ₂ S D) (S.newFac D) (KPsi S D left) (fArg S D left)
    (fArg_hasType hS left hside)
  cases left
  · simp only [Bool.false_eq_true, ↓reduceIte] at hside
    change HasType (S := S.extend D) _ _ (D.facDom.subst _) (D.facCod.subst _) at h
    rw [facDom_right hside, facCod_right hside] at h
    exact h
  · simp only [↓reduceIte] at hside
    change HasType (S := S.extend D) _ _ (D.facDom.subst _) (D.facCod.subst _) at h
    rw [facDom_left hside, facCod_left hside] at h
    exact h

variable (S D)

/-- Hagino, Def 3.4.1: `LFEQ` (`left = true`),
`L(h₁, …, hₙ) = ψ(E₁'[I/L, h⃗/X⃗] ∘ α₁ ∘ E₁[I/L, h⃗/X⃗], …)`, and `RFEQ` (`left = false`). -/
def feq (hS : S.Γ.NoFree) (left : Bool) (hside : D.side = if left then .left else .right) :
    CEq (S.extend D) :=
  .ofTEq (ρ := ρ₂ S D)
    { lhs := fnH S D
      rhs := psiH S D left
      dom := .app (S.newSym D) (objA S D)
      cod := .app (S.newSym D) (objB S D)
      lhs_ty := fnH_hasType S D
      rhs_ty := psiH_hasType hS left hside }

end DeclEq

namespace CSig

variable (S : CSig) (D : Decl S.Γ)

/-- The equations given by the declaration `D`: `LEQ₁, …, LEQₘ, LCEQ, LFEQ` for a left object
and `REQ₁, …, REQₘ, RCEQ, RFEQ` for a right object. -/
def declEqs (hS : S.Γ.NoFree) (hD : D.Valid) : CTheory (S.extend D) :=
  match h : D.side with
  | .left => Set.range (DeclEq.leq S D hS hD h) ∪
      {DeclEq.lceq S D hS hD h, DeclEq.feq S D hS true (by simpa using h)}
  | .right => Set.range (DeclEq.req S D hS hD h) ∪
      {DeclEq.rceq S D hS hD h, DeclEq.feq S D hS false (by simpa using h)}

/-- Hagino, Def 3.4.1: the theory `σΘ ∪ {LEQ₁, …, LEQₘ, LCEQ, LFEQ}` (resp. with `REQ`, `RCEQ`,
`RFEQ`) of the extended signature. -/
def declTheory (hS : S.Γ.NoFree) (hD : D.Valid) (Θ : CTheory S) : CTheory (S.extend D) :=
  Θ.rename (S.extendHom D) ∪ S.declEqs D hS hD

/-- Hagino, Def 3.4.1: the inclusion is a theory morphism `⟨S, Θ⟩ → ⟨S.extend D, …⟩`: it maps
the equations of `Θ` into the extended theory. -/
theorem rename_subset_declTheory (hS : S.Γ.NoFree) (hD : D.Valid) (Θ : CTheory S) :
    Θ.rename (S.extendHom D) ⊆ S.declTheory D hS hD Θ :=
  Set.subset_union_left

theorem declEqs_subset_declTheory (hS : S.Γ.NoFree) (hD : D.Valid) (Θ : CTheory S) :
    S.declEqs D hS hD ⊆ S.declTheory D hS hD Θ :=
  Set.subset_union_right

/-- The empty signature has no free-variant functor symbols. -/
theorem empty_noFree : CSig.empty.Γ.NoFree := fun _ _ F => nomatch F

end CSig

namespace DeclSeq

/-- A sequence of declarations preserves the absence of free-variant functor symbols. -/
theorem noFree : {S S' : CSig} → DeclSeq S S' → S.Γ.NoFree → S'.Γ.NoFree
  | _, _, .nil _, h => h
  | _, _, .cons D _ ds, h => ds.noFree (D.extΓ_noFree h)

/-- The theory obtained from `Θ` by the declarations of a sequence, one theory extension
(Def 3.4.1) after the other. -/
def theoryFrom : {S S' : CSig} → DeclSeq S S' → S.Γ.NoFree → CTheory S → CTheory S'
  | _, _, .nil _, _, Θ => Θ
  | S, _, .cons D hD ds, hS, Θ => ds.theoryFrom (D.extΓ_noFree hS) (S.declTheory D hS hD Θ)

variable {S' : CSig} (ds : DeclSeq CSig.empty S')

/-- Hagino, Def 3.4.3: the theory `⟨Γₗ, Δₗ, Ψₗ, Θₗ⟩` defined by a sequence of declarations,
starting from the empty theory. -/
def theory : CTheory S' := ds.theoryFrom CSig.empty_noFree ∅

/-- Hagino, Def 3.4.3: a CSL structure of the declaration sequence is a model of its theory. -/
def IsModel (X : CStruct.{v, u} S') : Prop := X.Models ds.theory

/-- Hagino, Def 3.4.3: the free structure of the declaration sequence, the free category of its
theory (Section 2.6). -/
noncomputable abbrev freeStruct : CStruct.{0, 0} S' :=
  FreeCat.struct ds.theory (ds.noFree CSig.empty_noFree)

/-- The free structure is a structure of the sequence (Prop 2.6.8). -/
theorem freeStruct_isModel : ds.IsModel ds.freeStruct :=
  FreeCat.struct_models _ _

/-- The free structure is initial among the structures of the sequence (Thm 2.6.9). -/
noncomputable abbrev freeStructInitial (X : CStruct.{v, u} S') (hX : ds.IsModel X) :
    Unique (CStruct.Hom ds.freeStruct X) :=
  FreeCat.initial (ds.noFree CSig.empty_noFree) X hX

end DeclSeq

end CPL
