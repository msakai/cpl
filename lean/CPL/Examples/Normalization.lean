module

public import CPL.Prog.Normalization
public import CPL.Examples.Reduction

/-!
# The normalization theorem for Figure 3.1 (Hagino, Thm 4.3.2 and Cor 4.3.3)

The declarations of Figure 3.1 form a computable sequence, and `1` is a terminal object (a right
object with no natural transformations). So every expression applied to a canonical element
reduces to a canonical element, and every element of the theory of Figure 3.1 equals a canonical
element: CPL programs over these declarations always terminate.
-/

@[expose] public section

namespace CPL.Examples.Normalization

open CPL AExp DeclSeq CDT.Library CPL.Examples.Element

/-- `1` is a terminal object of Figure 3.1. -/
theorem one_terminal : seq.IsTerminal oneE := ⟨oneIdx, ![], by decide, by decide, rfl⟩

/-- Hagino, Thm 4.3.2, for Figure 3.1. -/
theorem library_normalization {e c : GExp S₁₀} {K : GFExp S₁₀} (hc : seq.Canonical c)
    (ht : (AExp.comp e c).IsElement oneE K) :
    ∃ c', seq.Red oneE e c c' ∧ seq.IsCanonicalElement oneE c' K :=
  normalization CPL.Examples.Computable.library_computable one_terminal hc ht

/-- Hagino, Cor 4.3.3, for Figure 3.1. -/
theorem library_exists_canonical {e : GExp S₁₀} {K : GFExp S₁₀} (he : e.IsElement oneE K) :
    ∃ c, seq.IsCanonicalElement oneE c K ∧ FreeCat.Rel seq.theory oneE K e c :=
  exists_canonical CPL.Examples.Computable.library_computable one_terminal he

end CPL.Examples.Normalization
