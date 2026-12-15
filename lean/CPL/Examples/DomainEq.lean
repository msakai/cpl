module

public import CPL.Prog.DomainEq
public import CPL.CDT.LibrarySem
public import CPL.Prog.ProductiveIso
public import CPL.Examples.Computable

/-!
# Domain equations for Figure 3.1 (Hagino, Theorems 4.4.1 and 4.4.2)

In every model of the standard declarations (in a category with the needed coproducts or
products):

* `nat ≅ E₀(nat) + E₁(nat)`, where `E₀ = 1` and `E₁ = nat`, and `nat` is the initial algebra of
  `X ↦ 1 + X` (Thm 4.4.1);
* `conat ≅ coprod(1, conat)` (a unary product) and `conat` is the terminal coalgebra of
  `X ↦ coprod(1, X)` (Thm 4.4.2);
* `inflist(A) ≅ A × inflist(A)` (Thm 4.4.2);
* `prod(prod(X, exp(Y, Z)), prod(X, U)) ≅ U × F(X, Y, Z)` (Thm 4.4.3).
-/

@[expose] public section

namespace CPL.Examples.DomainEq

open CategoryTheory Limits CPL DeclSem DomainEq CDT.Library

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C] (ξ : S₁₀.Assignment C) (hξ : ξ.Models theory)

/-- The declarations after `nat` in `seq`. -/
abbrev afterNat : DeclSeq S₆ S₁₀ :=
  .cons list list_valid <| .cons inflist inflist_valid <| .cons conat conat_valid <|
  .cons dyn0 dyn0_valid <| .nil _

/-- The declarations before `nat` in `seq`. -/
abbrev beforeNat : DeclSeq CSig.empty S₅ :=
  .cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <|
  .cons coprod coprod_valid <| .cons exp exp_valid <| .nil _

/-- The declarations after `inflist` in `seq`. -/
abbrev afterInflist : DeclSeq S₈ S₁₀ :=
  .cons conat conat_valid <| .cons dyn0 dyn0_valid <| .nil _

/-- The declarations before `inflist` in `seq`. -/
abbrev beforeInflist : DeclSeq CSig.empty S₇ :=
  .cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <|
  .cons coprod coprod_valid <| .cons exp exp_valid <| .cons nat nat_valid <|
  .cons list list_valid <| .nil _

/-- The declarations after `conat` in `seq`. -/
abbrev afterConat : DeclSeq S₉ S₁₀ := .cons dyn0 dyn0_valid <| .nil _

/-- The declarations before `conat` in `seq`. -/
abbrev beforeConat : DeclSeq CSig.empty S₈ :=
  .cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <|
  .cons coprod coprod_valid <| .cons exp exp_valid <| .cons nat nat_valid <|
  .cons list list_valid <| .cons inflist inflist_valid <| .nil _

theorem nat_cod (i : Fin 2) : nat.cod i = Decl.self := by fin_cases i <;> rfl
theorem inflist_dom (i : Fin 2) : inflist.dom i = Decl.self := by fin_cases i <;> rfl
theorem conat_dom (i : Fin 1) : conat.dom i = Decl.self := by fin_cases i; rfl

include hξ in
/-- `nat` satisfies the equations of its declaration. -/
theorem nat_models : (ξ.reduct afterNat.hom).Models
    (S₅.declEqs nat (beforeNat.noFree CSig.empty_noFree) nat_valid) :=
  DeclSeq.models_declEqs beforeNat nat nat_valid afterNat ξ hξ

include hξ in
/-- Hagino, Thm 4.4.1, for `nat`: `ξnat` with `[zero, succ]` is an initial algebra of
`X ↦ E₀(X) + E₁(X)`, where `E₀(X) = 1` and `E₁(X) = X`. -/
noncomputable def nat_isInitial [HasCoproductsOfShape (Fin 2) C] :
    IsInitial (sumAlg (leftAlpha nat_valid (ξ.reduct afterNat.hom) rfl nat_cod Fin.elim0)) :=
  left_isInitial _ nat_valid _ rfl nat_cod (nat_models ξ hξ) Fin.elim0

/-- The second summand of the domain equation of `nat` is `X` itself. -/
theorem nat_E₁ (X : C) :
    (leftE nat_valid (ξ.reduct afterNat.hom) rfl Fin.elim0).obj X 1 = X :=
  (leftF_obj nat_valid _ rfl X Fin.elim0 1).trans (obj_E_self_left X)
where
  obj_E_self_left (X : C) :
      (DeclEq.E S₅ nat 1).obj (ξ.reduct afterNat.hom).fn (Fin.cons X Fin.elim0) = X := rfl

include hξ in
/-- Hagino, Thm 4.4.1, for `nat`: `ξnat ≅ E₀(ξnat) + E₁(ξnat)` by `[zero, succ]`. -/
theorem nat_isIso [HasCoproductsOfShape (Fin 2) C] :
    IsIso (Sigma.desc (leftAlpha nat_valid (ξ.reduct afterNat.hom) rfl nat_cod Fin.elim0)) :=
  left_isIso _ nat_valid _ rfl nat_cod (nat_models ξ hξ) Fin.elim0

include hξ in
/-- Hagino, Section 4.4, for `inflist`: `ξinflist(A) ≅ A × ξinflist(A)` by `⟨head, tail⟩`, and
`ξinflist(A)` is the terminal coalgebra of `X ↦ A × X`. -/
theorem inflist_isIso [HasProductsOfShape (Fin 2) C] (A : C) :
    IsIso (Pi.lift (rightAlpha inflist_valid (ξ.reduct afterInflist.hom) rfl inflist_dom ![A])) :=
  right_isIso _ inflist_valid _ rfl inflist_dom
    (DeclSeq.models_declEqs beforeInflist inflist inflist_valid afterInflist ξ hξ) ![A]

include hξ in
/-- Hagino, Thm 4.4.2, for `conat`: `ξconat` with `pred` is a terminal coalgebra of
`X ↦ coprod(1, X)` (a unary product). -/
noncomputable def conat_isTerminal [HasProductsOfShape (Fin 1) C] :
    IsTerminal (prodCoalg (rightAlpha conat_valid (ξ.reduct afterConat.hom) rfl conat_dom
      Fin.elim0)) :=
  right_isTerminal _ conat_valid _ rfl conat_dom
    (DeclSeq.models_declEqs beforeConat conat conat_valid afterConat ξ hξ) Fin.elim0

include hξ in
/-- Hagino, Thm 4.4.3, for `prod(prod(X, exp(Y, Z)), prod(X, U))`, which is productive in `U`:
its object at `A, B, C', D` is `D × F(A, B, C')` for an object `F(A, B, C')` not depending on
`D`. -/
theorem example₁_splits [HasFiniteProducts C] :
    Splits (Computable.example₁.obj ξ.fn) 3 :=
  seq.productive_splits ξ hξ _ 3 Computable.example₁_productive.1

end CPL.Examples.DomainEq
