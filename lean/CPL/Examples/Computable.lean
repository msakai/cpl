module

public import CPL.Prog.Computable
public import CPL.CDT.Library

/-!
# Examples of productive expressions and computable declarations (Hagino, Section 4.1)

* All the declarations of Figure 3.1 are computable (Def 4.1.6), as the paper says after
  Def 4.1.6.
* `prod` is productive in both arguments, `exp` in neither (Def 4.1.5).
* `prod(prod(X, exp(Y, Z)), prod(X, U))` is productive in `U` but not in `X`, `Y` or `Z`.
* The obscure declarations of Section 3.3.8, `ladjlist` and `radjlist`, are not computable.
-/

@[expose] public section

namespace CPL.Examples.Computable

open CPL Decl CDT.Library

/-- Hagino, after Def 4.1.6: the declarations of Section 3.3 (Figure 3.1) are computable. -/
theorem library_computable : seq.Computable := by decide

/-- `prod` as a symbol of `S₁₀`. -/
abbrev prodSym : S₁₀.Γ.Sym 2 prod.extVar :=
  up (D := dyn0) (up (D := conat) (up (D := inflist) (up (D := list) (up (D := nat)
    (up (D := exp) (up (D := coprod) (S₂.newSym prod)))))))

/-- `exp` as a symbol of `S₁₀`. -/
abbrev expSym : S₁₀.Γ.Sym 2 exp.extVar :=
  up (D := dyn0) (up (D := conat) (up (D := inflist) (up (D := list) (up (D := nat)
    (S₄.newSym exp)))))

/-- `prod` is productive in both of its arguments. -/
theorem prod_productive : seq.productive prodSym 0 = true ∧ seq.productive prodSym 1 = true := by
  decide

/-- `exp` is productive in neither of its arguments. -/
theorem exp_not_productive :
    seq.productive expSym 0 = false ∧ seq.productive expSym 1 = false := by
  decide

/-- `prod(prod(X, exp(Y, Z)), prod(X, U))` in the variables `X, Y, Z, U`. -/
abbrev example₁ : FExp S₁₀.Γ 4 :=
  .app prodSym ![.app prodSym ![.var 0, .app expSym ![.var 1, .var 2]],
    .app prodSym ![.var 0, .var 3]]

/-- Hagino, after Def 4.1.5: `prod(prod(X, exp(Y, Z)), prod(X, U))` is productive in `U` but not
in `X`, `Y` or `Z`. -/
theorem example₁_productive :
    example₁.Productive seq.productive 3 ∧ ¬ example₁.Productive seq.productive 0 ∧
      ¬ example₁.Productive seq.productive 1 ∧ ¬ example₁.Productive seq.productive 2 := by
  decide

/-- `list(E)` over `S₁₀`. -/
abbrev listE {n : ℕ} (E : FExp S₁₀.Γ n) : FExp S₁₀.Γ n :=
  .app (up (D := dyn0) (up (D := conat) (up (D := inflist) (S₆.newSym list)))) ![E]

/-- Hagino §3.3.8: `left object ladjlist(X) with ψ is α: X → list(ladjlist) end object`. -/
abbrev ladjlist : Decl S₁₀.Γ := ⟨.left, 1, 1, ![param 0], ![listE self]⟩

/-- Hagino §3.3.8: `right object radjlist(X) with ψ' is α': list(radjlist) → X end object`. -/
abbrev radjlist : Decl S₁₀.Γ := ⟨.right, 1, 1, ![listE self], ![param 0]⟩

/-- Hagino, after Def 4.1.6: the obscure declarations are not computable. -/
theorem ladjlist_not_computable : ¬ ladjlist.Computable seq.productive := by decide

theorem radjlist_not_computable : ¬ radjlist.Computable seq.productive := by decide

end CPL.Examples.Computable
