module

public import CPL.Prog.DomainEq
public import CPL.Prog.EntryTheory
public import CPL.CDT.SemanticsSeq
public import Mathlib.CategoryTheory.Limits.Shapes.FiniteProducts

/-!
# Productive functors are products (Hagino, Theorem 4.4.3)

A functor `P(Y₁, …, Yₙ)` productive in `Yᵢ` satisfies `P(Y⃗) ≅ Yᵢ × F(Y₁, …, Yᵢ₋₁, Yᵢ₊₁, …, Yₙ)`
in every model with finite products (`DeclSeq.productive_splits`). We prove it for productive
functorial expressions, by induction on the expression (`FExp.splits_of_productive`), and for the
declared functors, by induction on the sequence of declarations (`DeclSeq.splits_from`).

With the form (P) of `docs/deviations.md` D16 every `Eₚ,ⱼ` is `P` itself, so Thm 4.4.2 gives
`P(B⃗) ≅ ∏ⱼ Eₚ,ⱼ'(B⃗)` directly (the `Eₚ,ⱼ'` do not mention `P`), and no exponentials are
needed: `P(B⃗) ≅ Eₚ,ⱼ'(B⃗) × ∏_{k ≠ j} Eₚ,ₖ'(B⃗) ≅ Bᵢ × F'(B⃗) × ∏_{k ≠ j} Eₚ,ₖ'(B⃗)`.

The statement is about objects (`Splits`): for every tuple `B⃗` there is an isomorphism
`P(B⃗) ≅ Bᵢ × F(B⃗)`, where the object `F(B⃗)` does not depend on `Bᵢ`. The paper states it for
functors; naturality is not formalized (`docs/deviations.md` D17).
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits Opposite DeclSem DomainEq

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-! ## Splitting a finite product -/

section ProdSplit

variable [HasFiniteProducts C] {m : ℕ} (f : Fin m → C) (j : Fin m)

/-- `∏ₖ fₖ ≅ fⱼ × ∏_{k ≠ j} fₖ`. -/
noncomputable def piSplit : ∏ᶜ f ≅ f j ⨯ ∏ᶜ (fun k : {k // k ≠ j} => f k.1) where
  hom := prod.lift (Pi.π f j) (Pi.lift fun k => Pi.π f k.1)
  inv := Pi.lift fun k =>
    if h : k = j then prod.fst ≫ eqToHom (congrArg f h.symm) else prod.snd ≫ Pi.π (fun k : {k // k ≠ j} => f k.1) ⟨k, h⟩
  hom_inv_id := by
    refine Pi.hom_ext _ _ fun k => ?_
    rw [Category.assoc, Pi.lift_comp_π, Category.id_comp]
    split_ifs with h
    · subst h
      simp
    · simp
  inv_hom_id := by
    refine prod.hom_ext ?_ ?_
    · simp
    · refine Pi.hom_ext _ _ fun k => ?_
      simp [k.2]

end ProdSplit

/-! ## Objects of the form `Bₗ × G(B⃗)` -/

variable [HasFiniteProducts C]

/-- `Ob(B⃗) ≅ Bₗ × G(B⃗)` for some object `G(B⃗)` that does not depend on `Bₗ`. -/
def Splits {k : ℕ} (Ob : (Fin k → C) → C) (l : Fin k) : Prop :=
  ∃ G : (Fin k → C) → C, (∀ b b' : Fin k → C, (∀ j, j ≠ l → b j = b' j) → G b = G b') ∧
    ∀ b, Nonempty (Ob b ≅ b l ⨯ G b)

/-- The object `ξF(B₁, …, Bₖ)` of a functor symbol. -/
abbrev symObj {Γ : FSig} (ξ : Γ.Assignment C) {k : ℕ} {v : Fin k → Var} (F : Γ.Sym k v)
    (b : Fin k → C) : C :=
  (ξ F).obj fun j => VarCat.ofC (v j) (b j)

namespace FExp

variable {Γ : FSig} {n : ℕ}

omit [HasFiniteProducts C] in
/-- `ξE(A⃗)` only depends on the variables occurring in `E`. -/
theorem obj_congr (ξ : Γ.Assignment C) :
    (E : FExp Γ n) → (a b : Fin n → C) → (∀ k, E.Occurs k → a k = b k) → E.obj ξ a = E.obj ξ b
  | var i, a, b, h => by rw [obj_var, obj_var]; exact h i rfl
  | app F Es, a, b, h => by
    rw [obj_app, obj_app]
    exact congrArg (ξ F).obj (funext fun k =>
      congrArg (VarCat.ofC _) (obj_congr ξ (Es k) a b fun x hx => h x ⟨k, hx⟩))

/-- Hagino, Thm 4.4.3 for functorial expressions: if every functor symbol productive in an
argument splits off that argument, so does every expression productive in a variable. -/
theorem splits_of_productive (ξ : Γ.Assignment C) (p : SymPred Γ)
    (hp : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : Γ.Sym k v) (l : Fin k), p F l = true →
      Splits (symObj ξ F) l) :
    (E : FExp Γ n) → (x : Fin n) → E.Productive p x → Splits (E.obj ξ) x
  | var i, x, h => by
    cases h
    refine ⟨fun _ => ⊤_ C, fun _ _ _ => rfl, fun b => ⟨?_⟩⟩
    rw [obj_var]
    exact (prod.rightUnitor (b i)).symm
  | app F Es, x, ⟨l, hpl, hl, hnot⟩ => by
    obtain ⟨H, hH, hHi⟩ := splits_of_productive ξ p hp (Es l) x hl
    obtain ⟨G, hG, hGi⟩ := hp F l hpl
    refine ⟨fun a => H a ⨯ G fun k => (Es k).obj ξ a, fun a b hab => ?_, fun a => ⟨?_⟩⟩
    · show (H a ⨯ _) = (H b ⨯ _)
      rw [hH a b hab]
      refine congrArg (H b ⨯ ·) (hG _ _ fun k hk => ?_)
      exact obj_congr ξ (Es k) a b fun y hy => hab y fun hyx => hnot k hk (hyx ▸ hy)
    · rw [obj_app]
      exact (hGi _).some ≪≫ prod.mapIso (hHi a).some (Iso.refl _) ≪≫ prod.associator _ _ _

end FExp

/-! ## The declared functors -/

namespace DeclSem

variable {S : CSig} {D : Decl S.Γ} (hS : S.Γ.NoFree) (hD : D.Valid)
  (ξ : (S.extend D).Assignment C) (hξ : ξ.Models (S.declEqs D hS hD))

/-- The objects `Eⱼ'(B⃗)` of an unconditioned right object, with the assignment of the old
symbols. -/
noncomputable abbrev codObj (b : Fin D.n → C) (k : Fin D.m) : C :=
  (D.cod k).obj (fun _ _ F => ξ.fn (D.inclΓ.map F)) (Fin.cons (⊤_ C) b)

omit [Category.{v₁} C] [HasFiniteProducts C] in
/-- Replacing a coordinate other than `l.succ` keeps `Fin.cons X b` the same off `l.succ`. -/
theorem cons_agree {n : ℕ} {b b' : Fin n → C} {l : Fin n} (hb : ∀ j, j ≠ l → b j = b' j)
    (X : C) (y : Fin (n + 1)) (hy : y ≠ l.succ) :
    Fin.cons (α := fun _ => C) X b y = Fin.cons (α := fun _ => C) X b' y := by
  cases y using Fin.cases with
  | zero => rfl
  | succ y => exact hb y fun h => hy (h ▸ rfl)

theorem rightE'_obj (hr : D.side = .right) (hu : ∀ k, ¬ (D.cod k).Occurs 0) (X : C)
    (b : Fin D.n → C) (k : Fin D.m) :
    (rightE' hD ξ hr b).obj X k = (D.cod k).obj (fun _ _ F => ξ.fn (D.inclΓ.map F))
      (Fin.cons (⊤_ C) b) := by
  refine (rightG_obj hD ξ hr X b k).trans ((FExp.obj_rename _ _ _ _).trans ?_)
  exact FExp.obj_congr _ _ _ _ fun y hy => by
    cases y using Fin.cases with
    | zero => exact absurd hy (hu k)
    | succ y => rfl

include hξ in
/-- Hagino, Thm 4.4.3 for one declaration: if `D` has the form (P) for its `l`-th argument and
every old symbol productive in an argument splits it off, then `ξP(B⃗) ≅ Bₗ × G(B⃗)`. -/
theorem splits_newSym {p : SymPred S.Γ} (hp : ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : S.Γ.Sym k v)
      (l : Fin k), p F l = true → Splits (symObj (fun _ _ F => ξ.fn (D.inclΓ.map F)) F) l)
    {l : Fin D.n} (hP : D.ProductiveIn p l) : Splits (symObj ξ.fn (S.newSym D)) l := by
  obtain ⟨hr, hu, hdom, j, hj, hj'⟩ := hP
  have hu : ∀ k, ¬ (D.cod k).Occurs 0 := by
    unfold Decl.Unconditioned at hu
    rw [hr] at hu
    exact hu
  have hdom' : ∀ k, D.dom k = Decl.self := fun k => FExp.isVar_iff.1 (hdom k)
  obtain ⟨H, hH, hHi⟩ := FExp.splits_of_productive _ p hp (D.cod j) l.succ hj
  refine ⟨fun b => H (Fin.cons (⊤_ C) b) ⨯
      ∏ᶜ (fun k : {k // k ≠ j} => codObj ξ b k.1), fun b b' hb => ?_, fun b => ⟨?_⟩⟩
  · have hc := cons_agree hb (⊤_ C)
    show (H _ ⨯ _) = (H _ ⨯ _)
    rw [hH _ _ hc]
    refine congrArg (H _ ⨯ ·) (congrArg (fun f => ∏ᶜ f) (funext fun k => ?_))
    exact FExp.obj_congr _ _ _ _ fun y hy => hc y fun h => hj' k.1 k.2 (h ▸ hy)
  · have hiso := (rightIso hS hD ξ hr hdom' hξ b)
    have he : (prodF (rightE' hD ξ hr b)).obj (Lobj ξ b) = ∏ᶜ (codObj ξ b) :=
      congrArg (fun f => ∏ᶜ f) (funext (rightE'_obj hD ξ hr hu _ b))
    exact hiso ≪≫ eqToIso he ≪≫ piSplit _ j ≪≫ prod.mapIso (hHi _).some (Iso.refl _) ≪≫
      prod.associator _ _ _

end DeclSem

namespace DeclSeq

/-- Hagino, Thm 4.4.3 along a sequence of declarations: in a model of the theory of the
sequence, if the symbols of the starting signature split off their productive arguments, so do
all the declared symbols. -/
theorem splits_from : {S S' : CSig} → (ds : DeclSeq S S') → (hS : S.Γ.NoFree) →
    (Θ : CTheory S) → (p : SymPred S.Γ) → (ξ : S'.Assignment C) →
    ξ.Models (ds.theoryFrom hS Θ) →
    (∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (F : S.Γ.Sym k v) (l : Fin k), p F l = true →
      Splits (symObj ξ.fn (ds.hom.fsig.map F)) l) →
    ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (G : S'.Γ.Sym k v) (l : Fin k), ds.productiveFrom p G l = true →
      Splits (symObj ξ.fn G) l
  | _, _, .nil _, _, _, _, _, _, hp => hp
  | S, _, .cons D hD ds, hS, Θ, p, ξ, hξ, hp => by
    have hξ' : (ξ.reduct ds.hom).Models (S.declEqs D hS hD) := fun φ hφ =>
      models_reduct ds _ _ ξ hξ φ (S.declEqs_subset_declTheory D hS hD Θ hφ)
    refine splits_from ds (D.extΓ_noFree hS) _ (D.extProductive p) ξ hξ ?_
    intro k v F l hF
    cases F with
    | old F => exact hp F l hF
    | new =>
      exact DeclSem.splits_newSym hS hD (ξ.reduct ds.hom) hξ' (fun _ _ F l hF => hp F l hF)
        (of_decide_eq_true hF)

variable {S' : CSig} (ds : DeclSeq CSig.empty S')

/-- Hagino, Thm 4.4.3: in a model with finite products of a sequence of declarations, a functor
symbol `P` productive in its `l`-th argument satisfies `ξP(B⃗) ≅ Bₗ × F(B⃗)` with `F(B⃗)` not
depending on `Bₗ`. -/
theorem sym_splits (ξ : S'.Assignment C) (hξ : ξ.Models ds.theory) ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄
    (P : S'.Γ.Sym k v) (l : Fin k) (h : ds.productive P l = true) : Splits (symObj ξ.fn P) l :=
  splits_from ds CSig.empty_noFree _ _ ξ hξ (fun _ _ F => nomatch F) P l h

/-- Hagino, Thm 4.4.3 for functorial expressions: in a model with finite products, an
expression `E(Y₁, …, Yₙ)` productive in `Yₓ` satisfies `ξE(B⃗) ≅ Bₓ × F(B⃗)` with `F(B⃗)` not
depending on `Bₓ`. -/
theorem productive_splits (ξ : S'.Assignment C) (hξ : ξ.Models ds.theory) {n : ℕ}
    (E : FExp S'.Γ n) (x : Fin n) (h : E.Productive ds.productive x) : Splits (E.obj ξ.fn) x :=
  FExp.splits_of_productive ξ.fn _ (sym_splits ds ξ hξ) E x h

end DeclSeq

end CPL
