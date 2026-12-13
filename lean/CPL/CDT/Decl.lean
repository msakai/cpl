module

public import CPL.CSL.Signature

/-!
# CDT declarations and the signature extensions they give (Hagino, Section 3.2)

A CDT declaration (Def 3.2.2)

```
{left | right} object F(X₁, …, Xₙ) with ψ is
  α₁ : E₁ → E₁'
  …
  αₘ : Eₘ → Eₘ'
end object
```

is `CPL.Decl`. The expressions `Eᵢ`, `Eᵢ'` have `n + 1` variables: variable `0` is the formal
parameter `F` (`Decl.self`) and variable `j + 1` is `Xⱼ₊₁` (`Decl.param j`).

* `Decl.Valid` is the restriction on the variance of `F` in `Eᵢ`, `Eᵢ'`.
* `Decl.var` is the variance of the declared functor, (∗) for left and (∗∗) for right objects.
* `CSig.extend S D` is the extended signature `⟨Γ ∪ {F}, Δ ∪ {α₁, …, αₘ}, Ψ ∪ {ψ}⟩`, and
  `CSig.extendHom S D : S ⟶ S.extend D` is the inclusion.
* `DeclSeq S S'` is a sequence of declarations extending `S` to `S'`.
-/

@[expose] public section

namespace CPL

open CategoryTheory

/-- The two kinds of CDT declarations. -/
inductive Side : Type
  /-- `left object`: the declared functor is `Left[F⃗, G⃗]`. -/
  | left
  /-- `right object`: the declared functor is `Right[F⃗, G⃗]`. -/
  | right
  deriving DecidableEq, Repr

/-- Hagino, Def 3.2.2: a CDT declaration over the functor symbols `Γ`, with `n` parameters
`X₁, …, Xₙ` and `m` natural transformations `α₁, …, αₘ`. The new symbols `F`, `ψ`, `αᵢ` are
not named here: they are added by `CSig.extend`. -/
structure Decl (Γ : FSig) where
  /-- `left object` or `right object`. -/
  side : Side
  /-- The number `n` of parameters `X₁, …, Xₙ`. -/
  n : ℕ
  /-- The number `m` of natural transformations. -/
  m : ℕ
  /-- `Eᵢ`, in the variables `F, X₁, …, Xₙ`. -/
  dom : Fin m → FExp Γ (n + 1)
  /-- `Eᵢ'`, in the variables `F, X₁, …, Xₙ`. -/
  cod : Fin m → FExp Γ (n + 1)

namespace Decl

variable {Γ : FSig}

/-- The formal parameter `F` as a variable of `Eᵢ`, `Eᵢ'`. -/
abbrev self {n : ℕ} : FExp Γ (n + 1) := .var 0

/-- The parameter `Xⱼ₊₁` as a variable of `Eᵢ`, `Eᵢ'`. -/
abbrev param {n : ℕ} (j : Fin n) : FExp Γ (n + 1) := .var j.succ

variable (D : Decl Γ)

/-- `vᵢ`: the variance of `F` in `Eᵢ`. -/
def selfVarDom (i : Fin D.m) : Var := (D.dom i).varity 0

/-- `vᵢ'`: the variance of `F` in `Eᵢ'`. -/
def selfVarCod (i : Fin D.m) : Var := (D.cod i).varity 0

/-- `sᵢ`: the variances of `X₁, …, Xₙ` in `Eᵢ`. -/
def paramVarDom (i : Fin D.m) : Fin D.n → Var := fun j => (D.dom i).varity j.succ

/-- `sᵢ'`: the variances of `X₁, …, Xₙ` in `Eᵢ'`. -/
def paramVarCod (i : Fin D.m) : Fin D.n → Var := fun j => (D.cod i).varity j.succ

/-- Hagino, Def 3.2.2, the restriction on the variance of `F`: for each `i`, the variances of
`F` in `Eᵢ` and in `Eᵢ'` are covariant or free, and at least one of them is covariant. As the
paper notes, this is `vᵢ ⊔ vᵢ' = +`. -/
def Valid : Prop := ∀ i, D.selfVarDom i ⊔ D.selfVarCod i = .pos

instance : Decidable D.Valid :=
  inferInstanceAs (Decidable (∀ i, D.selfVarDom i ⊔ D.selfVarCod i = .pos))

/-- `Valid` is the three conditions of the paper. -/
theorem valid_iff : D.Valid ↔ ∀ i, (D.selfVarDom i = .pos ∨ D.selfVarDom i = .free) ∧
    (D.selfVarCod i = .pos ∨ D.selfVarCod i = .free) ∧
    (D.selfVarDom i = .pos ∨ D.selfVarCod i = .pos) := by
  refine forall_congr' fun i => ?_
  generalize D.selfVarDom i = a; generalize D.selfVarCod i = b
  revert a b; decide

/-- `−•s`: the pointwise product of `−` and a sequence of variances. -/
def negSeq {n : ℕ} (s : Fin n → Var) : Fin n → Var := fun j => .neg * s j

/-- Hagino, Def 3.2.2, (∗) and (∗∗): the variance of the declared functor `F`.
For a left object it is `⨆ᵢ (sᵢ ⊔ −•sᵢ')`, for a right object `⨆ᵢ (−•sᵢ ⊔ sᵢ')`. -/
def var : Fin D.n → Var :=
  match D.side with
  | .left => Finset.univ.sup fun i => D.paramVarDom i ⊔ negSeq (D.paramVarCod i)
  | .right => Finset.univ.sup fun i => negSeq (D.paramVarDom i) ⊔ D.paramVarCod i

/-- The variance given to the declared functor in the extended signature: `Decl.var` with `⊥`
replaced by `+` (`docs/deviations.md` D11). A parameter of variance `⊥` does not occur in any
`Eᵢ`, `Eᵢ'`; declaring it covariant instead keeps the signature free of free-variant arguments,
which the equations of Section 3.4 need to be typable. -/
def extVar : Fin D.n → Var := fun j => if D.var j = .free then .pos else D.var j

theorem var_le_extVar (j : Fin D.n) : D.var j ≤ D.extVar j := by
  unfold extVar
  split_ifs with h
  · rw [h]; exact bot_le
  · exact le_rfl

theorem extVar_ne_free (j : Fin D.n) : D.extVar j ≠ .free := by
  unfold extVar
  split_ifs with h
  · decide
  · exact h

end Decl

/-! ## The extended signature -/

/-- The functor symbols `Γ ∪ {F}`, where `F` has `n` arguments of variances `w`. -/
inductive ExtSym (Γ : FSig) (n : ℕ) (w : Fin n → Var) : (k : ℕ) → (Fin k → Var) → Type
  /-- A symbol of `Γ`. -/
  | old {k : ℕ} {v : Fin k → Var} : Γ.Sym k v → ExtSym Γ n w k v
  /-- The new symbol `F`. -/
  | new : ExtSym Γ n w n w

/-- The natural transformation symbols `Δ ∪ {α₁, …, αₘ}` (the `αᵢ` have `n` variables). -/
inductive ExtNT (NT : ℕ → Type) (n m : ℕ) : ℕ → Type
  /-- A symbol of `Δ`. -/
  | old {k : ℕ} : NT k → ExtNT NT n m k
  /-- The new symbol `αᵢ`. -/
  | new : Fin m → ExtNT NT n m n

/-- The factorizer symbols `Ψ ∪ {ψ}` (`ψ` has `n + 1` variables and `m` premises). -/
inductive ExtFac (Fac : ℕ → ℕ → Type) (n m : ℕ) : ℕ → ℕ → Type
  /-- A symbol of `Ψ`. -/
  | old {k l : ℕ} : Fac k l → ExtFac Fac n m k l
  /-- The new symbol `ψ`. -/
  | new : ExtFac Fac n m (n + 1) m

namespace Decl

variable {Γ : FSig} (D : Decl Γ)

/-- The functor symbols `Γ ∪ {F}` of the extension by `D`. -/
def extΓ : FSig := ⟨ExtSym Γ D.n D.extVar⟩

/-- The inclusion `Γ ↪ Γ ∪ {F}`. -/
def inclΓ : Γ.Hom D.extΓ := ⟨fun _ _ F => ExtSym.old F⟩

/-- `F(Y₁, …, Yₙ)` in the extended signature. -/
def newApp {l : ℕ} (Y : Fin D.n → FExp D.extΓ l) : FExp D.extΓ l :=
  .app (Γ := D.extΓ) ExtSym.new Y

/-- `Eᵢ[F(X₁, …, Xₙ)/F]`, for `E` in the variables `F, X₁, …, Xₙ`. -/
def substSelf (E : FExp Γ (D.n + 1)) : FExp D.extΓ D.n :=
  (E.rename D.inclΓ).subst (Fin.cons (D.newApp .var) .var)

/-- The domain of `αᵢ`: `λ(X₁, …, Xₙ). Eᵢ[F(X₁, …, Xₙ)/F]`. -/
def ntDom (i : Fin D.m) : FExp D.extΓ D.n := D.substSelf (D.dom i)

/-- The codomain of `αᵢ`: `λ(X₁, …, Xₙ). Eᵢ'[F(X₁, …, Xₙ)/F]`. -/
def ntCod (i : Fin D.m) : FExp D.extΓ D.n := D.substSelf (D.cod i)

/-- The `i`-th premise domain of `ψ`: `λ(X, X₁, …, Xₙ). Eᵢ[X/F]`. -/
def facPremDom (i : Fin D.m) : FExp D.extΓ (D.n + 1) := (D.dom i).rename D.inclΓ

/-- The `i`-th premise codomain of `ψ`: `λ(X, X₁, …, Xₙ). Eᵢ'[X/F]`. -/
def facPremCod (i : Fin D.m) : FExp D.extΓ (D.n + 1) := (D.cod i).rename D.inclΓ

/-- `λ(X, X₁, …, Xₙ). F(X₁, …, Xₙ)`. -/
def newAppParams : FExp D.extΓ (D.n + 1) := D.newApp fun j => .var j.succ

/-- The domain of the conclusion of `ψ`: `F(X₁, …, Xₙ)` for a left object, `X` for a right
one. -/
def facDom : FExp D.extΓ (D.n + 1) :=
  match D.side with
  | .left => D.newAppParams
  | .right => .var 0

/-- The codomain of the conclusion of `ψ`: `X` for a left object, `F(X₁, …, Xₙ)` for a right
one. -/
def facCod : FExp D.extΓ (D.n + 1) :=
  match D.side with
  | .left => .var 0
  | .right => D.newAppParams

end Decl

namespace CSig

variable (S : CSig) (D : Decl S.Γ)

/-- `ntDom` of the extended signature. -/
def extNtDom : {k : ℕ} → ExtNT S.NT D.n D.m k → FExp D.extΓ k
  | _, .old α => (S.ntDom α).rename D.inclΓ
  | _, .new i => D.ntDom i

/-- `ntCod` of the extended signature. -/
def extNtCod : {k : ℕ} → ExtNT S.NT D.n D.m k → FExp D.extΓ k
  | _, .old α => (S.ntCod α).rename D.inclΓ
  | _, .new i => D.ntCod i

/-- `facPremDom` of the extended signature. -/
def extFacPremDom : {k l : ℕ} → ExtFac S.Fac D.n D.m k l → Fin l → FExp D.extΓ k
  | _, _, .old ψ, i => (S.facPremDom ψ i).rename D.inclΓ
  | _, _, .new, i => D.facPremDom i

/-- `facPremCod` of the extended signature. -/
def extFacPremCod : {k l : ℕ} → ExtFac S.Fac D.n D.m k l → Fin l → FExp D.extΓ k
  | _, _, .old ψ, i => (S.facPremCod ψ i).rename D.inclΓ
  | _, _, .new, i => D.facPremCod i

/-- `facDom` of the extended signature. -/
def extFacDom : {k l : ℕ} → ExtFac S.Fac D.n D.m k l → FExp D.extΓ k
  | _, _, .old ψ => (S.facDom ψ).rename D.inclΓ
  | _, _, .new => D.facDom

/-- `facCod` of the extended signature. -/
def extFacCod : {k l : ℕ} → ExtFac S.Fac D.n D.m k l → FExp D.extΓ k
  | _, _, .old ψ => (S.facCod ψ).rename D.inclΓ
  | _, _, .new => D.facCod

/-- Hagino, Def 3.2.2 (continued): the signature `⟨Γ ∪ {F}, Δ ∪ {α₁, …, αₘ}, Ψ ∪ {ψ}⟩`
given by the declaration `D`. -/
abbrev extend : CSig where
  Γ := D.extΓ
  NT := ExtNT S.NT D.n D.m
  ntDom := S.extNtDom D
  ntCod := S.extNtCod D
  Fac := ExtFac S.Fac D.n D.m
  facPremDom := S.extFacPremDom D
  facPremCod := S.extFacPremCod D
  facDom := S.extFacDom D
  facCod := S.extFacCod D

/-- Hagino, Def 3.2.2 (continued): the inclusion `⟨Γ, Δ, Ψ⟩ ↪ ⟨Γ ∪ {F}, …⟩` is a signature
morphism. -/
def extendHom : S ⟶ S.extend D where
  fsig := D.inclΓ
  nt _ α := ExtNT.old α
  fac _ _ ψ := ExtFac.old ψ
  ntDom_nt _ := rfl
  ntCod_nt _ := rfl
  facPremDom_fac _ _ := rfl
  facPremCod_fac _ _ := rfl
  facDom_fac _ := rfl
  facCod_fac _ := rfl

/-- The new functor symbol `F`. -/
def newSym : (S.extend D).Γ.Sym D.n D.extVar := ExtSym.new

/-- The new natural transformation symbol `αᵢ`. -/
def newNT (i : Fin D.m) : (S.extend D).NT D.n := ExtNT.new i

/-- The new factorizer symbol `ψ`. -/
def newFac : (S.extend D).Fac (D.n + 1) D.m := ExtFac.new

end CSig

/-- The empty CSL signature `⟨∅, ∅, ∅⟩` (Hagino, Section 3.3.1), the usual starting point of a
sequence of declarations. -/
def CSig.empty : CSig where
  Γ := ⟨fun _ _ => Empty⟩
  NT _ := Empty
  ntDom α := nomatch α
  ntCod α := nomatch α
  Fac _ _ := Empty
  facPremDom ψ := nomatch ψ
  facPremCod ψ := nomatch ψ
  facDom ψ := nomatch ψ
  facCod ψ := nomatch ψ

/-- A sequence of valid CDT declarations extending `S` to `S'`. Each declaration is over the
signature extended by the previous ones. -/
inductive DeclSeq : CSig → CSig → Type 1
  /-- The empty sequence. -/
  | nil (S : CSig) : DeclSeq S S
  /-- A declaration `D` over `S` followed by a sequence over `S.extend D`. -/
  | cons {S S' : CSig} (D : Decl S.Γ) (hD : D.Valid) : DeclSeq (S.extend D) S' → DeclSeq S S'

/-- The signature morphism `S ⟶ S'` given by a sequence of declarations. -/
def DeclSeq.hom : {S S' : CSig} → DeclSeq S S' → (S ⟶ S')
  | _, _, .nil S => 𝟙 S
  | S, _, .cons D _ ds => S.extendHom D ≫ ds.hom

end CPL
