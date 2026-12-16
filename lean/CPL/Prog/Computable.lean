module

public import CPL.CDT.Decl

/-!
# Productive functorial expressions and computable declarations (Hagino, Section 4.1)

The reduction rules of CPL (Def 4.1.7) work for sequences of *computable* declarations:

* a left object is computable (LC) when every natural transformation ends at the declared object:
  `αᵢ : Eᵢ(L, X⃗) → L`;
* a right object is computable (RC) when the domain `Eᵢ(R, X⃗)` of every natural transformation is
  *productive* in `R` (Def 4.1.5): `R` itself, or `P(E₁, …, Eₙ)` with `Eᵢ` productive in `R`, no
  other `Eⱼ` containing `R`, and `P` a functor *productive in its `i`-th argument*.

A functor `P(Y₁, …, Yₙ)` is productive in `Yᵢ` (the form (P) of Def 4.1.5) when it is declared by an
unconditioned right object (`Eₚ,ⱼ'` never mentions `P`) whose every `Eₚ,ⱼ` is `P` itself, and in
which `Yᵢ` occurs in exactly one `Eₚ,ⱼ'`, which is productive in `Yᵢ`. The paper only asks the
`Eₚ,ⱼ` of that `Eₚ,ⱼ'` to be `P` (`docs/deviations.md` D16).

Whether a functor symbol is productive in an argument depends on its declaration, which is only
known along a sequence of declarations. We therefore carry a Boolean predicate on functor symbols
(`SymPred`), extend it with each declaration (`Decl.extProductive`), and define the computability of a
sequence of declarations (`DeclSeq.Computable`) step by step. Everything is decidable.

Main definitions:

* `FExp.Occurs`: a variable occurs in a functorial expression.
* `FExp.Productive`: Def 4.1.5, productive functorial expressions.
* `Decl.Unconditioned`, `Decl.ProductiveIn`: unconditioned objects (after Prop 4.1.4) and the
  form (P) of Def 4.1.5.
* `Decl.Computable`: Def 4.1.6, the forms (RC) and (LC).
* `DeclSeq.productiveFrom`, `DeclSeq.Computable`: productivity of the declared functors, and
  computability of a whole sequence.
-/

@[expose] public section

namespace CPL

/-- A Boolean predicate on the arguments of functor symbols: `p F i` says that `F` is productive
in its `i`-th argument. -/
abbrev SymPred (Γ : FSig) : Type := ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄, Γ.Sym k v → Fin k → Bool

namespace FExp

variable {Γ : FSig} {n : ℕ}

/-- The variable `x` occurs in a functorial expression. -/
def Occurs : FExp Γ n → Fin n → Prop
  | var i, x => i = x
  | app _ E, x => ∃ k, Occurs (E k) x

/-- `Occurs` is decidable. -/
def decOccurs : (E : FExp Γ n) → (x : Fin n) → Decidable (E.Occurs x)
  | var i, x => inferInstanceAs (Decidable (i = x))
  | app _ E, x =>
    @Fintype.decidableExistsFintype _ (fun k => (E k).Occurs x) (fun k => decOccurs (E k) x) _

instance (E : FExp Γ n) (x : Fin n) : Decidable (E.Occurs x) := decOccurs E x

/-- `E` is the variable `x` (a decidable form of `E = var x`). -/
def IsVar : FExp Γ n → Fin n → Prop
  | var i, x => i = x
  | app _ _, _ => False

instance (E : FExp Γ n) (x : Fin n) : Decidable (E.IsVar x) := by
  cases E <;> unfold IsVar <;> infer_instance

theorem isVar_iff {E : FExp Γ n} {x : Fin n} : E.IsVar x ↔ E = var x := by
  cases E <;> simp [IsVar]

/-- Hagino, Def 4.1.5: `E` is productive in the variable `x`, given which functor symbols are
productive in which arguments. -/
def Productive (p : SymPred Γ) : FExp Γ n → Fin n → Prop
  | var i, x => i = x
  | app F E, x => ∃ i, p F i = true ∧ Productive p (E i) x ∧ ∀ j, j ≠ i → ¬ (E j).Occurs x

/-- `Productive` is decidable. -/
def decProductive (p : SymPred Γ) : (E : FExp Γ n) → (x : Fin n) → Decidable (E.Productive p x)
  | var i, x => inferInstanceAs (Decidable (i = x))
  | app _ E, x =>
    @Fintype.decidableExistsFintype _ _
      (fun i => @instDecidableAnd _ _ _
        (@instDecidableAnd _ _ (decProductive p (E i) x) inferInstance)) _

instance (p : SymPred Γ) (E : FExp Γ n) (x : Fin n) : Decidable (E.Productive p x) :=
  decProductive p E x

/-- A productive expression contains its variable. -/
theorem Productive.occurs {p : SymPred Γ} : {E : FExp Γ n} → {x : Fin n} → E.Productive p x →
    E.Occurs x
  | var _, _, h => h
  | app _ _, _, ⟨i, _, h, _⟩ => ⟨i, h.occurs⟩

end FExp

namespace Decl

variable {Γ : FSig} (p : SymPred Γ) (D : Decl Γ)

/-- Hagino, Section 4.1 (after Prop 4.1.4): an unconditioned object. For a right object, the
codomains `Eᵢ'` do not mention the declared object; for a left object (the dual, footnote 1 of
page 93), the domains `Eᵢ` do not. -/
def Unconditioned : Prop :=
  match D.side with
  | .right => ∀ i, ¬ (D.cod i).Occurs 0
  | .left => ∀ i, ¬ (D.dom i).Occurs 0

instance : Decidable D.Unconditioned := by
  unfold Unconditioned; split <;> infer_instance

/-- Hagino, Def 4.1.5, the form (P), strengthened (`docs/deviations.md` D16): the declared
functor is productive in its `j`-th argument `Yⱼ`. It is a right object such that
1. it is unconditioned,
2. every `Eᵢ` is the declared object itself (the paper only asks this of the `Eᵢ` of item 3, and
   that `Yⱼ` occur in no `Eᵢ`),
3. `Yⱼ` occurs in exactly one `Eᵢ'`, and
4. that `Eᵢ'` is productive in `Yⱼ`.

The product `prod(X, Y)` has this form for both arguments. -/
def ProductiveIn (j : Fin D.n) : Prop :=
  D.side = .right ∧ D.Unconditioned ∧ (∀ i, (D.dom i).IsVar 0) ∧
    ∃ i, (D.cod i).Productive p j.succ ∧ ∀ i', i' ≠ i → ¬ (D.cod i').Occurs j.succ

instance (j : Fin D.n) : Decidable (D.ProductiveIn p j) := by
  unfold ProductiveIn; infer_instance

/-- Hagino, Def 4.1.6: a computable declaration. A right object (RC) has every `Eᵢ` productive in
the declared object; a left object (LC) has every `Eᵢ'` equal to the declared object. -/
def Computable : Prop :=
  match D.side with
  | .right => ∀ i, (D.dom i).Productive p 0
  | .left => ∀ i, (D.cod i).IsVar 0

instance : Decidable (D.Computable p) := by
  unfold Computable; split <;> infer_instance

/-- The productivity of the functor symbols of `Γ ∪ {F}`: the old symbols keep theirs, and the
declared functor `F` is productive in its `j`-th argument when `D` has the form (P) for `j`. -/
def extProductive : SymPred D.extΓ := fun _ _ F' =>
  match F' with
  | ExtSym.old F => p F
  | ExtSym.new => fun j => decide (D.ProductiveIn p j)

end Decl

/-- No functor symbol of the empty signature is productive (there are none). -/
def CSig.emptyProductive : SymPred CSig.empty.Γ := fun _ _ F => nomatch F

namespace DeclSeq

/-- The productivity of the functor symbols declared along a sequence, starting from `p`. -/
def productiveFrom : {S S' : CSig} → DeclSeq S S' → SymPred S.Γ → SymPred S'.Γ
  | _, _, .nil _, p => p
  | _, _, .cons D _ ds, p => ds.productiveFrom (D.extProductive p)

/-- Every declaration of the sequence is computable (Def 4.1.6), each with the productivity
given by the declarations before it. -/
def ComputableFrom : {S S' : CSig} → DeclSeq S S' → SymPred S.Γ → Prop
  | _, _, .nil _, _ => True
  | _, _, .cons D _ ds, p => D.Computable p ∧ ds.ComputableFrom (D.extProductive p)

/-- `ComputableFrom` is decidable. -/
def decComputableFrom : {S S' : CSig} → (ds : DeclSeq S S') → (p : SymPred S.Γ) →
    Decidable (ds.ComputableFrom p)
  | _, _, .nil _, _ => isTrue trivial
  | _, _, .cons D _ ds, p =>
    @instDecidableAnd _ _ inferInstance (decComputableFrom ds (D.extProductive p))

instance {S S' : CSig} (ds : DeclSeq S S') (p : SymPred S.Γ) : Decidable (ds.ComputableFrom p) :=
  decComputableFrom ds p

variable {S' : CSig} (ds : DeclSeq CSig.empty S')

/-- The productivity of the functor symbols of a signature given by declarations. -/
def productive : SymPred S'.Γ := ds.productiveFrom CSig.emptyProductive

/-- Hagino, Def 4.1.7: a sequence of declarations defining only computable objects. -/
def Computable : Prop := ds.ComputableFrom CSig.emptyProductive

instance : Decidable ds.Computable := inferInstanceAs (Decidable (ds.ComputableFrom _))

end DeclSeq

end CPL
