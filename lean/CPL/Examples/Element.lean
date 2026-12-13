module

public import CPL.Prog.Element
public import CPL.CDT.Library
public import Mathlib.Tactic.FinCases

/-!
# Examples of canonical elements (Hagino, Example 4.1.2 and Def 4.1.3)

With the declarations of Figure 3.1, `succ ∘ zero` (that is, `succ ∘ zero ∘ I`) is a canonical
element of `nat`, while `pi1 ∘ pair(zero, zero)` is an element of `nat` that is not canonical.
-/

@[expose] public section

namespace CPL.Examples.Element

open CPL AExp CDT.Library

/-- The positions of `1`, `prod` and `nat` in Figure 3.1. -/
abbrev oneIdx : Fin seq.length := ⟨0, by decide⟩
abbrev prodIdx : Fin seq.length := ⟨2, by decide⟩
abbrev natIdx : Fin seq.length := ⟨5, by decide⟩

/-- `zero`, `succ`, `pi1` and `pair` as symbols of `S₁₀`, and `1`, `nat` as objects. -/
abbrev zeroNT : S₁₀.NT 0 := (seq.entry natIdx).nt ⟨0, by decide⟩
abbrev succNT : S₁₀.NT 0 := (seq.entry natIdx).nt ⟨1, by decide⟩
abbrev pi1NT : S₁₀.NT 2 := (seq.entry prodIdx).nt ⟨0, by decide⟩
abbrev pairFac : S₁₀.Fac 3 2 := (seq.entry prodIdx).fac
abbrev oneE : FExp S₁₀.Γ 0 := .app (seq.entry oneIdx).sym ![]
abbrev natE : FExp S₁₀.Γ 0 := .app (seq.entry natIdx).sym ![]

theorem cast_ty {e : GExp S₁₀} {K L K' L' : FExp S₁₀.Γ 0} (h : HasType (Ctx.empty S₁₀ 0) e K L)
    (hK : K = K') (hL : L = L') : HasType (Ctx.empty S₁₀ 0) e K' L' := by
  subst hK hL; exact h

/-- Constants `F()` are equal whatever the (empty) argument function. -/
theorem app0 {v : Fin 0 → Var} {F : S₁₀.Γ.Sym 0 v} {E E' : Fin 0 → FExp S₁₀.Γ 0} :
    FExp.app F E = FExp.app F E' :=
  congrArg _ (funext fun i => i.elim0)

theorem zero_ty : HasType (Ctx.empty S₁₀ 0) (.nt zeroNT ![]) oneE natE :=
  cast_ty (.nt _ _) app0 app0

theorem succ_ty : HasType (Ctx.empty S₁₀ 0) (.nt succNT ![]) natE natE :=
  cast_ty (.nt _ _) app0 app0

/-- `succ ∘ zero ∘ I`. -/
abbrev succZero : GExp S₁₀ := .comp (.nt succNT ![]) (.comp (.nt zeroNT ![]) (.id oneE))

/-- Hagino, Example 4.1.2 and Def 4.1.3: `succ ∘ zero` is a canonical element of `nat`. -/
theorem succZero_canonical : seq.IsCanonicalElement oneE succZero natE := by
  refine ⟨.nt ⟨natIdx, _, rfl, rfl⟩ (.nt ⟨natIdx, _, rfl, rfl⟩ (.id _)), ?_⟩
  exact .comp succ_ty (.comp zero_ty (.id _))

/-- `pi1 ∘ pair(zero, zero) ∘ I`. -/
abbrev fstPair : GExp S₁₀ :=
  .comp (.nt pi1NT ![natE, natE])
    (.comp (.fac pairFac ![oneE, natE, natE] ![.nt zeroNT ![], .nt zeroNT ![]]) (.id oneE))

/-- `pi1 ∘ pair(zero, zero)` is an element of `nat`. -/
theorem fstPair_element : fstPair.IsElement oneE natE := by
  refine .comp (cast_ty (.nt _ _) rfl rfl)
    (.comp (cast_ty (.fac _ _ _ fun i => ?_) rfl rfl) (.id _))
  fin_cases i <;> exact cast_ty zero_ty rfl rfl

/-- … but not a canonical one: `pi1` is a natural transformation of a right object. -/
theorem fstPair_not_canonical : ¬ seq.Canonical fstPair := by
  intro h
  cases h with
  | nt hα _ =>
    obtain ⟨i, j, hl, hσ⟩ := hα
    have := DeclSeq.entry_nt_injective (i := prodIdx) (j := ⟨0, by decide⟩) hσ
    cases this
    exact absurd hl (by decide)

end CPL.Examples.Element
