module

public import CPL.CDT.TheoryEq

/-!
# The functor equations `LFEQ`, `RFEQ` of a CDT declaration (Hagino, Def 3.4.1)

`LFEQ` (and `RFEQ`) say how the declared functor acts on morphisms. They have `2n` object
variables `A₁, …, Aₙ, B₁, …, Bₙ` and the morphism variables `hⱼ : Aⱼ →^{vⱼ} Bⱼ`, where `vⱼ` is
the variance of `L` in `Xⱼ`. For `vⱼ = ⊤`, `Bⱼ` is `Aⱼ` and `hⱼ` is the identity, as the typing
rule of `L(h₁, …, hₙ)` demands. The equation is `DeclEq.feq`.
-/

@[expose] public section

namespace CPL

open CategoryTheory FExp AExp

namespace DeclEq

variable (S : CSig) (D : Decl S.Γ)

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

end CPL
