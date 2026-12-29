module

public import CPL.Prog.Entry
public import CPL.CSL.FreeCat

/-!
# Printing ground expressions

To read the results of the evaluator (`CPL/Prog/Eval.lean`), expressions of the final signature of
a sequence of declarations are printed with the names given to the declared symbols
(`DeclSeq.Names`). Symbols are traced back to their declarations with `DeclSeq.classify`,
`classifyNT` and `classifyFac`; symbols of the initial signature are printed as `?`.

Annotations are left out, as in the paper: `I[K]` is printed `I`, `α[K⃗]` is printed `α`. A
composition is printed `e₁ ∘ e₂`, a factorizer `ψ(e₁, …, eₘ)` and a functor applied to morphisms
`F(e₁, …, eₖ)`.
-/

@[expose] public section

namespace CPL

namespace DeclSeq

variable {S S' : CSig} (ds : DeclSeq S S')

/-- Names for the symbols declared by a sequence. -/
structure Names where
  /-- The declared functor of each entry. -/
  sym : Fin ds.length → String
  /-- The natural transformations of each entry. -/
  nt : (i : Fin ds.length) → Fin (ds.entry i).D.m → String
  /-- The factorizer of each entry. -/
  fac : Fin ds.length → String

variable {ds} (N : ds.Names)

/-- `s₁, …, sₖ`. -/
def joinArgs {k : ℕ} (s : Fin k → String) : String :=
  ", ".intercalate (List.ofFn s)

/-- `name` or `name(s₁, …, sₖ)`. -/
def withArgs (name : String) {k : ℕ} (s : Fin k → String) : String :=
  if k = 0 then name else s!"{name}({joinArgs s})"

namespace Names

/-- The name of a functor symbol. -/
def symName {k : ℕ} {v : Fin k → Var} (F : S'.Γ.Sym k v) : String :=
  match ds.classify F with
  | .inr i => N.sym i
  | .inl _ => "?"

/-- The name of a natural transformation symbol. -/
def ntName {k : ℕ} (α : S'.NT k) : String :=
  match ds.classifyNT α with
  | .inr ⟨i, j⟩ => N.nt i j
  | .inl _ => "?"

/-- The name of a factorizer symbol. -/
def facName {k m : ℕ} (ψ : S'.Fac k m) : String :=
  match ds.classifyFac ψ with
  | .inr i => N.fac i
  | .inl _ => "?"

/-- A functorial expression; the variables are printed `X0`, `X1`, …. -/
def showFExp {n : ℕ} : FExp S'.Γ n → String
  | .var i => s!"X{i.val}"
  | .app F Es => withArgs (N.symName F) fun p => showFExp (Es p)

/-- An annotated ground expression, without its annotations. -/
def showGExp : GExp S' → String
  | .id _ => "I"
  | .comp e₁ e₂ => s!"{showGExp e₁} ∘ {showGExp e₂}"
  | .nt α _ => N.ntName α
  | .fac ψ _ es => withArgs (N.facName ψ) fun j => showGExp (es j)
  | .fn F es => withArgs (N.symName F) fun p => showGExp (es p)
  | .var v => v.elim

end Names

end DeclSeq

end CPL
