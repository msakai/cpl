module

public import CPL.CSL.Exp
public import CPL.CSL.Structure

/-!
# Denotation of annotated expressions (Hagino, Def 2.4.10)

Given a CSL structure `⟨C, ξ⟩`, an annotated expression `e` with `ρ ⊢ e : K → L` (of `l`
variables) denotes a family of morphisms `(ξe)_{A₁, …, Aₗ} : ξK(A) → ξL(A)`, once a morphism
`ω(f, A) : ξK'(A) → ξL'(A)` is chosen for each morphism variable `f` with `ρ(f) = K' → L'`.

The denotation is defined by recursion on `e`, taking the typing as an argument. The types of the
subexpressions come from `AExp.type`, and are identified with the ones of a typing derivation by
`AExp.HasType.eq_type`. The well-definedness argument of the paper (Prop 2.1.18) appears as the
`eqToHom` along `FExp.obj_subst` and `FExp.obj_app`.

Main definitions:

* `AExp.MorAssignment ξ ρ`: morphism variable assignments `ω`.
* `AExp.den ξ A ω e K L h`: the denotation `(ξe)_{A₁, …, Aₗ}` (Def 2.4.10).

Main results:

* `AExp.den_id`, `den_comp`, `den_nt`, `den_fac`, `den_fn`, `den_var`: the six clauses of
  Def 2.4.10, for any typing derivation.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-- A morphism `v.src X Y → v.tgt X Y` of `C` as a morphism `X → Y` of `C^v`: the morphism itself
for `v = +`, its opposite for `v = −`, the unique morphism for `v = ⊥`, and the identity for
`v = ⊤` (where `X = Y` is required). This is how the denotations of the arguments of
`F(e₁, …, eₖ)` are passed to `ξF` (Hagino, Def 2.4.10 (5)). -/
def VarCat.ofHom : (v : Var) → {X Y : C} → (v.src X Y ⟶ v.tgt X Y) → (v = .fixed → X = Y) →
    (VarCat.ofC v X ⟶ VarCat.ofC v Y)
  | .pos, _, _, f, _ => f
  | .neg, _, _, f, _ => f
  | .free, _, _, _, _ => PUnit.unit
  | .fixed, _, _, _, h => ⟨⟨h rfl⟩⟩

namespace CSig.Assignment

variable {S : CSig} (ξ : S.Assignment C)

/-- Changing the objects at which `ξα` is taken along an equality. -/
theorem nt_congr {n : ℕ} (α : S.NT n) {A A' : Fin n → C} (hA : A = A') :
    ξ.nt α A = eqToHom (by rw [hA]) ≫ ξ.nt α A' ≫ eqToHom (by rw [hA]) := by
  subst hA; simp

/-- Changing the objects at which `ξψ` is taken along an equality. -/
theorem fac_congr {n m : ℕ} (ψ : S.Fac n m) {A A' : Fin n → C} (hA : A = A')
    (f : ∀ i, (S.facPremDom ψ i).obj ξ.fn A ⟶ (S.facPremCod ψ i).obj ξ.fn A) :
    ξ.fac ψ A f = eqToHom (by rw [hA]) ≫
      ξ.fac ψ A' (fun i => eqToHom (by rw [hA]) ≫ f i ≫ eqToHom (by rw [hA])) ≫
        eqToHom (by rw [hA]) := by
  subst hA; simp

end CSig.Assignment

namespace AExp

variable {S : CSig} {V : Type} {l : ℕ}

namespace HasType

variable {ρ : Ctx S V l}

/-- Inversion for identities. -/
theorem id_inv {K K' L : FExp S.Γ l} (h : HasType ρ (.id K') K L) : K = L := by
  cases h; rfl

/-- Inversion for natural transformations. -/
theorem nt_inv {n : ℕ} {α : S.NT n} {Ks : Fin n → FExp S.Γ l} {K L : FExp S.Γ l}
    (h : HasType ρ (.nt α Ks) K L) : K = (S.ntDom α).subst Ks ∧ L = (S.ntCod α).subst Ks := by
  cases h; exact ⟨rfl, rfl⟩

/-- Inversion for factorizers. -/
theorem fac_inv {n m : ℕ} {ψ : S.Fac n m} {Ks : Fin n → FExp S.Γ l} {es : Fin m → AExp S V l}
    {K L : FExp S.Γ l} (h : HasType ρ (.fac ψ Ks es) K L) :
    K = (S.facDom ψ).subst Ks ∧ L = (S.facCod ψ).subst Ks ∧
      ∀ i, HasType ρ (es i) ((S.facPremDom ψ i).subst Ks) ((S.facPremCod ψ i).subst Ks) := by
  cases h with
  | fac _ _ _ hs => exact ⟨rfl, rfl, hs⟩

/-- The arguments `Kᵢ` of the domain `F[K₁, …, Kₖ]` of `F(e₁, …, eₖ)`, computed from the types of
the `eᵢ`. -/
abbrev fnDom (ρ : Ctx S V l) {k : ℕ} (v : Fin k → Var) (es : Fin k → AExp S V l) :
    Fin k → FExp S.Γ l :=
  fun i => (v i).src (type ρ (es i)).1 (type ρ (es i)).2

/-- The arguments `Lᵢ` of the codomain `F[L₁, …, Lₖ]` of `F(e₁, …, eₖ)`, computed from the types
of the `eᵢ`. -/
abbrev fnCod (ρ : Ctx S V l) {k : ℕ} (v : Fin k → Var) (es : Fin k → AExp S V l) :
    Fin k → FExp S.Γ l :=
  fun i => (v i).tgt (type ρ (es i)).1 (type ρ (es i)).2

/-- Inversion for functors: the type is the computed one, `F[fnDom] → F[fnCod]`, and the premises
hold for it. -/
theorem fn_inv {k : ℕ} {v : Fin k → Var} {F : S.Γ.Sym k v} {es : Fin k → AExp S V l}
    {K L : FExp S.Γ l} (h : HasType ρ (.fn F es) K L) :
    K = .app F (fnDom ρ v es) ∧ L = .app F (fnCod ρ v es) ∧
      (∀ i, HasType ρ (es i) ((v i).src (fnDom ρ v es i) (fnCod ρ v es i))
        ((v i).tgt (fnDom ρ v es i) (fnCod ρ v es i))) ∧
      ∀ i, v i = .fixed → fnDom ρ v es i = fnCod ρ v es i := by
  have ht := h.eq_type
  cases h with
  | fn _ _ Ks Ls hs hfix =>
    have hK : fnDom ρ v es = Ks := funext fun i => by
      simp only [fnDom, ← (hs i).eq_type, Var.src_src_tgt]
    have hL : fnCod ρ v es = Ls := funext fun i => by
      simp only [fnCod, ← (hs i).eq_type, Var.tgt_src_tgt]
    rw [hK, hL]
    refine ⟨rfl, rfl, hs, fun i hv => ?_⟩
    have := (hs i).eq_type
    rw [hfix i hv, hv] at this
    exact congrArg Prod.fst this |>.trans (congrArg Prod.snd this).symm

end HasType

/-- A morphism variable assignment `ω` for `ρ` in `⟨C, ξ⟩` at objects `A₁, …, Aₗ`: a morphism
`ω(f, A₁, …, Aₗ) : ξK'(A) → ξL'(A)` for each `f` with `ρ(f) = K' → L'` (Hagino, Def 2.4.10).
The denotation at `A` only uses `ω` at `A`, so the assignment is taken at fixed objects. -/
abbrev MorAssignment (ξ : S.Assignment C) (ρ : Ctx S V l) (A : Fin l → C) : Type _ :=
  ∀ f : V, (ρ f).1.obj ξ.fn A ⟶ (ρ f).2.obj ξ.fn A

/-- `ξF(f₁, …, fₖ)` for `F(e₁, …, eₖ) : F[K₁, …, Kₖ] → F[L₁, …, Lₖ]`, given the morphisms
`fᵢ : ξKᵢ(A) →^{vᵢ} ξLᵢ(A)` (Hagino, Def 2.4.10 (5)). -/
def denFn (ξ : S.Assignment C) (A : Fin l → C) {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v)
    (Ks Ls : Fin k → FExp S.Γ l)
    (f : ∀ i, ((v i).src (Ks i) (Ls i)).obj ξ.fn A ⟶ ((v i).tgt (Ks i) (Ls i)).obj ξ.fn A)
    (hfix : ∀ i, v i = .fixed → Ks i = Ls i) :
    (FExp.app F Ks).obj ξ.fn A ⟶ (FExp.app F Ls).obj ξ.fn A :=
  eqToHom (FExp.obj_app _ _ _ _) ≫
    (ξ.fn F).map (fun i => VarCat.ofHom (v i) (X := (Ks i).obj ξ.fn A) (Y := (Ls i).obj ξ.fn A)
      (eqToHom (Var.src_map (FExp.obj ξ.fn · A) _ _ _).symm ≫ f i ≫
        eqToHom (Var.tgt_map (FExp.obj ξ.fn · A) _ _ _))
      (fun hv => congrArg (FExp.obj ξ.fn · A) (hfix i hv))) ≫
    eqToHom (FExp.obj_app _ _ _ _).symm

/-- Hagino, Def 2.4.10: the denotation `(ξe)_{A₁, …, Aₗ} : ξK(A) → ξL(A)` of an annotated
expression `e` with `ρ ⊢ e : K → L`, under the morphism variable assignment `ω`. -/
def den (ξ : S.Assignment C) {ρ : Ctx S V l} (A : Fin l → C) (ω : MorAssignment ξ ρ A) :
    (e : AExp S V l) → (K L : FExp S.Γ l) → HasType ρ e K L →
      (K.obj ξ.fn A ⟶ L.obj ξ.fn A)
  | .id _, _, _, h => eqToHom (congrArg (FExp.obj ξ.fn · A) h.id_inv)
  | .comp e₁ e₂, K, L, h =>
    den ξ A ω e₂ K (e₁.type ρ).1 h.comp_inv.2 ≫ den ξ A ω e₁ (e₁.type ρ).1 L h.comp_inv.1
  | .nt α Ks, _, _, h =>
    eqToHom ((congrArg (FExp.obj ξ.fn · A) h.nt_inv.1).trans (FExp.obj_subst _ _ _ _)) ≫
      ξ.nt α (fun j => (Ks j).obj ξ.fn A) ≫
      eqToHom ((congrArg (FExp.obj ξ.fn · A) h.nt_inv.2).trans (FExp.obj_subst _ _ _ _)).symm
  | .fac ψ Ks es, _, _, h =>
    eqToHom ((congrArg (FExp.obj ξ.fn · A) h.fac_inv.1).trans (FExp.obj_subst _ _ _ _)) ≫
      ξ.fac ψ (fun j => (Ks j).obj ξ.fn A) (fun i =>
        eqToHom (FExp.obj_subst _ _ _ _).symm ≫ den ξ A ω (es i) _ _ (h.fac_inv.2.2 i) ≫
          eqToHom (FExp.obj_subst _ _ _ _)) ≫
      eqToHom ((congrArg (FExp.obj ξ.fn · A) h.fac_inv.2.1).trans (FExp.obj_subst _ _ _ _)).symm
  | @AExp.fn _ _ _ _ v F es, _, _, h =>
    eqToHom (congrArg (FExp.obj ξ.fn · A) h.fn_inv.1) ≫
      denFn ξ A F (HasType.fnDom ρ v es) (HasType.fnCod ρ v es)
        (fun i => den ξ A ω (es i) _ _ (h.fn_inv.2.2.1 i)) h.fn_inv.2.2.2 ≫
      eqToHom (congrArg (FExp.obj ξ.fn · A) h.fn_inv.2.1).symm
  | .var f, _, _, h => eqToHom (by cases h; rfl) ≫ ω f ≫ eqToHom (by cases h; rfl)

variable (ξ : S.Assignment C) {ρ : Ctx S V l} (A : Fin l → C) (ω : MorAssignment ξ ρ A)

/-- The denotation depends on the typing only through its domain and codomain. -/
theorem den_congr {e : AExp S V l} {K L K' L' : FExp S.Γ l} (h : HasType ρ e K L)
    (hK : K = K') (hL : L = L') :
    den ξ A ω e K L h =
      eqToHom (congrArg (FExp.obj ξ.fn · A) hK) ≫ den ξ A ω e K' L' (hK ▸ hL ▸ h) ≫
        eqToHom (congrArg (FExp.obj ξ.fn · A) hL).symm := by
  subst hK hL; simp

/-- Equal expressions have equal denotations. -/
theorem den_eq_of_eq {e e' : AExp S V l} (he : e = e') {K L : FExp S.Γ l} (h : HasType ρ e K L)
    (h' : HasType ρ e' K L) : den ξ A ω e K L h = den ξ A ω e' K L h' := by
  subst he; rfl

/-- Hagino, Def 2.4.10 (1): `(ξI[K])_A = I_{ξK(A)}`. -/
@[simp] theorem den_id (K : FExp S.Γ l) : den ξ A ω (.id K) K K (.id K) = 𝟙 _ := rfl

/-- Hagino, Def 2.4.10 (2): `(ξ(e₁ ∘ e₂))_A = (ξe₁)_A ∘ (ξe₂)_A`. -/
theorem den_comp {e₁ e₂ : AExp S V l} {K M L : FExp S.Γ l} (h₁ : HasType ρ e₁ M L)
    (h₂ : HasType ρ e₂ K M) :
    den ξ A ω (.comp e₁ e₂) K L (.comp h₁ h₂) = den ξ A ω e₂ K M h₂ ≫ den ξ A ω e₁ M L h₁ := by
  have hM : (e₁.type ρ).1 = M := (congrArg Prod.fst h₁.eq_type).symm
  subst hM
  rfl

/-- Hagino, Def 2.4.10 (3): `(ξα[K₁, …, Kₙ])_A = ξα_{ξK₁(A), …, ξKₙ(A)}`. -/
theorem den_nt {n : ℕ} (α : S.NT n) (Ks : Fin n → FExp S.Γ l) :
    den ξ A ω (.nt α Ks) _ _ (.nt α Ks) =
      eqToHom (FExp.obj_subst _ _ _ _) ≫ ξ.nt α (fun j => (Ks j).obj ξ.fn A) ≫
        eqToHom (FExp.obj_subst _ _ _ _).symm :=
  rfl

/-- Hagino, Def 2.4.10 (4):
`(ξψ[K₁, …, Kₙ](e₁, …, eₘ))_A = ξψ_{ξK₁(A), …, ξKₙ(A)}((ξe₁)_A, …, (ξeₘ)_A)`. -/
theorem den_fac {n m : ℕ} (ψ : S.Fac n m) (Ks : Fin n → FExp S.Γ l) (es : Fin m → AExp S V l)
    (hs : ∀ i, HasType ρ (es i) ((S.facPremDom ψ i).subst Ks) ((S.facPremCod ψ i).subst Ks)) :
    den ξ A ω (.fac ψ Ks es) _ _ (.fac ψ Ks es hs) =
      eqToHom (FExp.obj_subst _ _ _ _) ≫
        ξ.fac ψ (fun j => (Ks j).obj ξ.fn A) (fun i =>
          eqToHom (FExp.obj_subst _ _ _ _).symm ≫ den ξ A ω (es i) _ _ (hs i) ≫
            eqToHom (FExp.obj_subst _ _ _ _)) ≫
        eqToHom (FExp.obj_subst _ _ _ _).symm :=
  rfl

/-- Changing the arguments of `denFn` along equalities. -/
theorem denFn_congr {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) {Ks Ls Ks' Ls' : Fin k → FExp S.Γ l}
    (f : ∀ i, ((v i).src (Ks i) (Ls i)).obj ξ.fn A ⟶ ((v i).tgt (Ks i) (Ls i)).obj ξ.fn A)
    (hfix : ∀ i, v i = .fixed → Ks i = Ls i)
    (f' : ∀ i, ((v i).src (Ks' i) (Ls' i)).obj ξ.fn A ⟶ ((v i).tgt (Ks' i) (Ls' i)).obj ξ.fn A)
    (hfix' : ∀ i, v i = .fixed → Ks' i = Ls' i) (hK : Ks = Ks') (hL : Ls = Ls')
    (hf : ∀ i, f i = eqToHom (by rw [hK, hL]) ≫ f' i ≫ eqToHom (by rw [hK, hL])) :
    denFn ξ A F Ks Ls f hfix =
      eqToHom (by rw [hK]) ≫ denFn ξ A F Ks' Ls' f' hfix' ≫ eqToHom (by rw [hL]) := by
  subst hK hL
  have : f = f' := funext fun i => by simpa using hf i
  subst this
  simp

/-- Hagino, Def 2.4.10 (5): `(ξF(e₁, …, eₖ))_A = ξF((ξe₁)_A, …, (ξeₖ)_A)`. -/
theorem den_fn {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) (es : Fin k → AExp S V l)
    (Ks Ls : Fin k → FExp S.Γ l)
    (hs : ∀ i, HasType ρ (es i) ((v i).src (Ks i) (Ls i)) ((v i).tgt (Ks i) (Ls i)))
    (hfix : ∀ i, v i = .fixed → es i = .id (Ks i)) :
    den ξ A ω (.fn F es) _ _ (.fn F es Ks Ls hs hfix) =
      denFn ξ A F Ks Ls (fun i => den ξ A ω (es i) _ _ (hs i)) (fun i hv => by
        have := (hs i).eq_type
        rw [hfix i hv, hv] at this
        exact (congrArg Prod.fst this).trans (congrArg Prod.snd this).symm) := by
  have h := HasType.fn F es Ks Ls hs hfix
  have hK : HasType.fnDom ρ v es = Ks := funext fun i => by
    simp only [HasType.fnDom, ← (hs i).eq_type, Var.src_src_tgt]
  have hL : HasType.fnCod ρ v es = Ls := funext fun i => by
    simp only [HasType.fnCod, ← (hs i).eq_type, Var.tgt_src_tgt]
  subst hK hL
  simp [den]

/-- Hagino, Def 2.4.10 (6): `(ξf)_A = ω(f, A)`. -/
@[simp] theorem den_var (f : V) : den ξ A ω (.var f) _ _ (.var f) = ω f := by
  simp [den]

end AExp

end CPL
