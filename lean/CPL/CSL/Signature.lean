module

public import CPL.CSL.FExp
public import Mathlib.CategoryTheory.Category.Basic
public import Mathlib.Data.Fin.VecNotation

/-!
# CSL signatures (Hagino, Section 2.2)

A CSL signature `⟨Γ, Δ, Ψ⟩` has functor symbols `Γ`, natural transformation symbols `Δ` and
factorizer symbols `Ψ`. A natural transformation symbol `α : K →· L` has a domain and a codomain,
closed functorial expressions of the same number of variables; a factorizer symbol
`ψ : (K₁ → L₁, …, Kₘ → Lₘ) ⟹ (K → L)` has `m` premises and a conclusion, all of the same number
of variables.

Main definitions:

* `FSig.Hom`, `FExp.rename`: maps of functor symbols, and their action on expressions.
* `CSig`: CSL signatures (Def 2.2.1).
* `CSig.Hom`: CSL signature morphisms (Def 2.2.4), and the category `CSig` (Def 2.2.5).
* `CSig.ofEquational`: the CSL signature of a many-sorted equational signature (Prop 2.2.3).

Main results:

* `FExp.rename_subst`: renaming functor symbols commutes with substitution.
* `EqSig.opsEquiv`: the natural transformations of `ofEquational` from
  `prod(s₁, …, sₙ)` to `s` are exactly the operations of type `s₁ … sₙ → s` (Prop 2.2.3).
-/

@[expose] public section

namespace CPL

open CategoryTheory

/-- A map of functor symbols preserving varities (the first component of a CSL signature morphism,
Hagino, Def 2.2.4). -/
@[ext] structure FSig.Hom (Γ Γ' : FSig) where
  /-- The image of each functor symbol. -/
  map : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, Γ.Sym k v → Γ'.Sym k v

namespace FSig.Hom

/-- The identity map of functor symbols. -/
def id (Γ : FSig) : Γ.Hom Γ := ⟨fun _ _ F => F⟩

/-- Composition of maps of functor symbols (in diagrammatic order). -/
def comp {Γ Γ' Γ'' : FSig} (σ : Γ.Hom Γ') (τ : Γ'.Hom Γ'') : Γ.Hom Γ'' :=
  ⟨fun _ _ F => τ.map (σ.map F)⟩

end FSig.Hom

namespace FExp

variable {Γ Γ' Γ'' : FSig} {n m : ℕ}

/-- `σ'K`: rename the functor symbols of `K` along `σ`. -/
def rename (σ : Γ.Hom Γ') : FExp Γ n → FExp Γ' n
  | var i => var i
  | app F E => app (σ.map F) (fun k => rename σ (E k))

@[simp] theorem rename_var (σ : Γ.Hom Γ') (i : Fin n) : (var i : FExp Γ n).rename σ = var i :=
  rfl

@[simp] theorem rename_app (σ : Γ.Hom Γ') {k : ℕ} {v : Fin k → Var} (F : Γ.Sym k v)
    (E : Fin k → FExp Γ n) : (app F E).rename σ = app (σ.map F) (fun k => (E k).rename σ) :=
  rfl

@[simp] theorem rename_id (K : FExp Γ n) : K.rename (FSig.Hom.id Γ) = K := by
  induction K with
  | var i => rfl
  | app F E ih => simp only [rename_app, ih]; rfl

theorem rename_rename (σ : Γ.Hom Γ') (τ : Γ'.Hom Γ'') (K : FExp Γ n) :
    (K.rename σ).rename τ = K.rename (σ.comp τ) := by
  induction K with
  | var i => rfl
  | app F E ih => simp only [rename_app, ih]; rfl

/-- Renaming functor symbols commutes with substitution. -/
theorem rename_subst (σ : Γ.Hom Γ') (K : FExp Γ n) (L : Fin n → FExp Γ m) :
    (K.subst L).rename σ = (K.rename σ).subst (fun i => (L i).rename σ) := by
  induction K with
  | var i => rfl
  | app F E ih => simp only [subst_app, rename_app, ih]

/-- Renaming functor symbols does not change the varity. -/
@[simp] theorem varity_rename (σ : Γ.Hom Γ') (K : FExp Γ n) : (K.rename σ).varity = K.varity := by
  induction K with
  | var i => rfl
  | app F E ih => simp only [rename_app, varity_app, ih]

end FExp

/-- Hagino, Def 2.2.1: a CSL signature `⟨Γ, Δ, Ψ⟩`.

The paper presents `Δ` as a set indexed by pairs `⟨K, L⟩` of closed functorial expressions of
the same number of variables, and `Ψ` as a set indexed by `⟨⟨K₁, L₁⟩ … ⟨Kₘ, Lₘ⟩, ⟨K, L⟩⟩`. Here
the symbols are indexed by the number `n` of variables (and the number `m` of premises), and the
expressions are functions of the symbol (see `docs/deviations.md`, D3). -/
structure CSig where
  /-- The functor symbols `Γ`. -/
  Γ : FSig
  /-- The natural transformation symbols of `n` variables. -/
  NT : ℕ → Type
  /-- The domain `K` of a natural transformation symbol `α : K →· L`. -/
  ntDom : ∀ {n : ℕ}, NT n → FExp Γ n
  /-- The codomain `L` of a natural transformation symbol `α : K →· L`. -/
  ntCod : ∀ {n : ℕ}, NT n → FExp Γ n
  /-- The factorizer symbols of `n` variables with `m` premises. -/
  Fac : ℕ → ℕ → Type
  /-- The domain `Kᵢ` of the `i`-th premise `Kᵢ → Lᵢ` of a factorizer symbol. -/
  facPremDom : ∀ {n m : ℕ}, Fac n m → Fin m → FExp Γ n
  /-- The codomain `Lᵢ` of the `i`-th premise `Kᵢ → Lᵢ` of a factorizer symbol. -/
  facPremCod : ∀ {n m : ℕ}, Fac n m → Fin m → FExp Γ n
  /-- The domain `K` of the conclusion `K → L` of a factorizer symbol. -/
  facDom : ∀ {n m : ℕ}, Fac n m → FExp Γ n
  /-- The codomain `L` of the conclusion `K → L` of a factorizer symbol. -/
  facCod : ∀ {n m : ℕ}, Fac n m → FExp Γ n

namespace CSig

/-- Hagino, Def 2.2.4: a CSL signature morphism `σ = ⟨σ', σ'', σ'''⟩`. It maps symbols to symbols
of the same kind, and the domains and codomains of the image of a symbol are the renamings of
those of the symbol. -/
@[ext] structure Hom (S S' : CSig) where
  /-- `σ'`: the map of functor symbols. -/
  fsig : S.Γ.Hom S'.Γ
  /-- `σ''`: the map of natural transformation symbols. -/
  nt : ∀ ⦃n : ℕ⦄, S.NT n → S'.NT n
  /-- `σ'''`: the map of factorizer symbols. -/
  fac : ∀ ⦃n m : ℕ⦄, S.Fac n m → S'.Fac n m
  ntDom_nt : ∀ {n : ℕ} (α : S.NT n), S'.ntDom (nt α) = (S.ntDom α).rename fsig
  ntCod_nt : ∀ {n : ℕ} (α : S.NT n), S'.ntCod (nt α) = (S.ntCod α).rename fsig
  facPremDom_fac : ∀ {n m : ℕ} (ψ : S.Fac n m) (i : Fin m),
    S'.facPremDom (fac ψ) i = (S.facPremDom ψ i).rename fsig
  facPremCod_fac : ∀ {n m : ℕ} (ψ : S.Fac n m) (i : Fin m),
    S'.facPremCod (fac ψ) i = (S.facPremCod ψ i).rename fsig
  facDom_fac : ∀ {n m : ℕ} (ψ : S.Fac n m), S'.facDom (fac ψ) = (S.facDom ψ).rename fsig
  facCod_fac : ∀ {n m : ℕ} (ψ : S.Fac n m), S'.facCod (fac ψ) = (S.facCod ψ).rename fsig

namespace Hom

/-- The identity signature morphism. -/
def id (S : CSig) : S.Hom S where
  fsig := FSig.Hom.id S.Γ
  nt _ α := α
  fac _ _ ψ := ψ
  ntDom_nt _ := (FExp.rename_id _).symm
  ntCod_nt _ := (FExp.rename_id _).symm
  facPremDom_fac _ _ := (FExp.rename_id _).symm
  facPremCod_fac _ _ := (FExp.rename_id _).symm
  facDom_fac _ := (FExp.rename_id _).symm
  facCod_fac _ := (FExp.rename_id _).symm

/-- Composition of signature morphisms (in diagrammatic order). -/
def comp {S S' S'' : CSig} (σ : S.Hom S') (τ : S'.Hom S'') : S.Hom S'' where
  fsig := σ.fsig.comp τ.fsig
  nt _ α := τ.nt (σ.nt α)
  fac _ _ ψ := τ.fac (σ.fac ψ)
  ntDom_nt α := by rw [τ.ntDom_nt, σ.ntDom_nt, FExp.rename_rename]
  ntCod_nt α := by rw [τ.ntCod_nt, σ.ntCod_nt, FExp.rename_rename]
  facPremDom_fac ψ i := by rw [τ.facPremDom_fac, σ.facPremDom_fac, FExp.rename_rename]
  facPremCod_fac ψ i := by rw [τ.facPremCod_fac, σ.facPremCod_fac, FExp.rename_rename]
  facDom_fac ψ := by rw [τ.facDom_fac, σ.facDom_fac, FExp.rename_rename]
  facCod_fac ψ := by rw [τ.facCod_fac, σ.facCod_fac, FExp.rename_rename]

end Hom

/-- Hagino, Def 2.2.5: the category `CSig` of CSL signatures and signature morphisms. -/
instance : LargeCategory CSig where
  Hom := Hom
  id := Hom.id
  comp := Hom.comp

end CSig

/-! ### Many-sorted equational signatures (Prop 2.2.3) -/

-- The symbols of the CSL signature of a many-sorted equational signature (`CSig.ofEquational`).
namespace EqSig

variable (Srt : Type) (Op : List Srt → Srt → Type)

/-- The functor symbols: a constant functor for each sort, the terminal object `1` and the binary
product `prod(+, +)`. -/
inductive FSym : (k : ℕ) → (Fin k → Var) → Type
  | sort : Srt → FSym 0 ![]
  | one : FSym 0 ![]
  | prod : FSym 2 ![.pos, .pos]

/-- The functor symbols of `CSig.ofEquational`. -/
def Γ : FSig := ⟨FSym Srt⟩

variable {Srt}

/-- The constant functor of a sort. -/
def sortE {n : ℕ} (s : Srt) : FExp (Γ Srt) n := .app (Γ := Γ Srt) (FSym.sort s) ![]

/-- `prod(E₁, E₂)`. -/
def prodE {n : ℕ} (E₁ E₂ : FExp (Γ Srt) n) : FExp (Γ Srt) n :=
  .app (Γ := Γ Srt) FSym.prod ![E₁, E₂]

/-- `prod(s₁, prod(…, prod(sₙ₋₁, sₙ)))`, and `1` for the empty sequence. -/
def prodList : List Srt → FExp (Γ Srt) 0
  | [] => .app (Γ := Γ Srt) FSym.one ![]
  | [s] => sortE s
  | s :: t :: ss => prodE (sortE s) (prodList (t :: ss))

variable (Srt)

/-- The natural transformation symbols: an operation `o : prod(s₁, …, sₙ) →· s` of no variables
for each operation `o` of type `s₁ … sₙ → s`, and the projections `π₁, π₂` of `prod`. -/
inductive NT : ℕ → Type
  | op {ss : List Srt} {s : Srt} : Op ss s → NT 0
  | fst : NT 2
  | snd : NT 2

/-- The factorizer symbol `pair`. -/
inductive Fac : ℕ → ℕ → Type
  | pair : Fac 3 2

variable {Srt Op}

/-- `o : prod(s₁, …, sₙ) →· s`, `π₁ : prod(X, Y) →· X`, `π₂ : prod(X, Y) →· Y`: domains. -/
def ntDom : {n : ℕ} → NT Srt Op n → FExp (Γ Srt) n
  | _, .op (ss := ss) _ => prodList ss
  | _, .fst => prodE (.var 0) (.var 1)
  | _, .snd => prodE (.var 0) (.var 1)

/-- Codomains of the natural transformation symbols. -/
def ntCod : {n : ℕ} → NT Srt Op n → FExp (Γ Srt) n
  | _, .op (s := s) _ => sortE s
  | _, .fst => .var 0
  | _, .snd => .var 1

/-- `f : Z → X`, `g : Z → Y` give `pair(f, g) : Z → prod(X, Y)` (variables `X, Y, Z`). -/
def facPremCod : {n m : ℕ} → Fac n m → Fin m → FExp (Γ Srt) n
  | _, _, .pair, i => .var i.castSucc

/-- The conclusion `Z → prod(X, Y)` of `pair`. -/
def facCod : {n m : ℕ} → Fac n m → FExp (Γ Srt) n
  | _, _, .pair => prodE (.var 0) (.var 1)

/-- The variable `Z` of `pair`. -/
def facZ : {n m : ℕ} → Fac n m → FExp (Γ Srt) n
  | _, _, .pair => .var 2

end EqSig

open EqSig in
/-- Hagino, Prop 2.2.3: the CSL signature of a many-sorted equational signature `⟨S, Σ⟩` (sorts
`Srt`, operations `Op ss s` of type `ss → s`). Sorts are constant functors, an operation of type
`s₁ … sₙ → s` is a natural transformation `prod(s₁, …, sₙ) →· s`, and `prod` comes with its
projections and the factorizer `pair`. -/
def CSig.ofEquational (Srt : Type) (Op : List Srt → Srt → Type) : CSig where
  Γ := EqSig.Γ Srt
  NT := EqSig.NT Srt Op
  ntDom := EqSig.ntDom
  ntCod := EqSig.ntCod
  Fac := EqSig.Fac
  facPremDom ψ _ := facZ ψ
  facPremCod := EqSig.facPremCod
  facDom := facZ
  facCod := EqSig.facCod

namespace EqSig

variable {Srt : Type} {Op : List Srt → Srt → Type}

theorem sortE_injective {n : ℕ} {s t : Srt} (h : (sortE s : FExp (Γ Srt) n) = sortE t) : s = t := by
  injection h with _ _ h
  injection h

theorem prodList_injective {ss tt : List Srt} (h : prodList ss = prodList tt) : ss = tt := by
  induction ss generalizing tt with
  | nil =>
    match tt, h with
    | [], _ => rfl
    | [_], h => injection h with _ _ h; cases h
    | _ :: _ :: _, h => injection h with h; cases h
  | cons s ss ih =>
    match ss, tt, h with
    | [], [], h => injection h with _ _ h; cases h
    | [], [t], h => rw [sortE_injective h]
    | [], _ :: _ :: _, h => injection h with h; cases h
    | _ :: _, [], h => injection h with h; cases h
    | _ :: _, [_], h => injection h with h; cases h
    | _ :: _, t :: _ :: _, h =>
      injection h with _ _ _ h
      have h := congrFun h
      rw [sortE_injective (h 0), ih (h 1)]

/-- Hagino, Prop 2.2.3: in `CSig.ofEquational Srt Op`, the natural transformation symbols from
`prod(s₁, …, sₙ)` to `s` are exactly the operations of type `s₁ … sₙ → s`. -/
def opsEquiv (ss : List Srt) (s : Srt) :
    {α : (CSig.ofEquational Srt Op).NT 0 //
      (CSig.ofEquational Srt Op).ntDom α = prodList ss ∧
        (CSig.ofEquational Srt Op).ntCod α = sortE s} ≃
      Op ss s where
  toFun
    | ⟨NT.op o, h⟩ => prodList_injective h.1 ▸ sortE_injective h.2 ▸ o
  invFun o := ⟨NT.op o, rfl, rfl⟩
  left_inv := by
    rintro ⟨α, h⟩
    cases α with
    | op o =>
      obtain ⟨h₁, h₂⟩ := h
      cases prodList_injective h₁
      cases sortE_injective h₂
      rfl
  right_inv _ := rfl

end EqSig

end CPL
