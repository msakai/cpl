module

public import CPL.Prog.ReductionDet
public import CPL.Prog.Soundness
public import CPL.Examples.Element
public import CPL.Examples.Computable

/-!
# Examples of reductions (Hagino, Def 4.1.7 and Section 4.2)

With the declarations of Figure 3.1 and `T = 1`:

* `⟨pi1, pair(zero, zero) ∘ I⟩ ⇒ zero ∘ I` (R-NAT, R-NAT-V, L-NAT, IDENT; Hagino's R-NAT'pi1);
* `⟨pr(zero, succ), succ ∘ zero ∘ I⟩ ⇒ succ ∘ zero ∘ ! ∘ I` (L-FACT twice; the functor
  application `1()` that L-FACT produces for `zero : 1 → nat` is expanded to `!` by FN);
* `⟨eval, pair(curry(pi2), zero) ∘ I⟩ ⇒ zero ∘ I` (R-NAT with R-NAT-F, since the domain of
  `eval` is `prod(exp, X₁)`; Hagino's R-NAT'eval).

Each derivation is built from the rules, and the result is checked by Lean.

By the Well-Definedness Theorem (Thm 4.3.1), the first reduction gives
`pi1 ∘ pair(zero, zero) ≡ zero` in the free category of the theory of Figure 3.1
(`fstPair_sound`).
-/

@[expose] public section

namespace CPL.Examples.Reduction

open CPL AExp DeclSeq CDT.Library CPL.Examples.Element

/-- The position of `exp` in Figure 3.1. -/
abbrev expIdx : Fin seq.length := ⟨4, by decide⟩

/-- `pi2`, `eval`, `!`, `curry` and `pr` as symbols of `S₁₀`, and `exp(nat, nat)`. -/
abbrev pi2NT : S₁₀.NT 2 := (seq.entry prodIdx).nt ⟨1, by decide⟩
abbrev evalNT : S₁₀.NT 2 := (seq.entry expIdx).nt ⟨0, by decide⟩
abbrev bangFac : S₁₀.Fac 1 0 := (seq.entry oneIdx).fac
abbrev curryFac : S₁₀.Fac 3 1 := (seq.entry expIdx).fac
abbrev prFac : S₁₀.Fac 1 2 := (seq.entry natIdx).fac
abbrev expE : FExp S₁₀.Γ 0 := .app (seq.entry expIdx).sym ![natE, natE]

/-- `⟨pi1, pair(zero, zero) ∘ I⟩ ⇒ zero ∘ I`. -/
theorem fstPair_red :
    seq.Red oneE (.nt pi1NT ![natE, natE])
      (.comp (.fac pairFac ![oneE, natE, natE] ![.nt zeroNT ![], .nt zeroNT ![]]) (.id oneE))
      (.comp (.nt zeroNT ![]) (.id oneE)) :=
  .rnat (i := prodIdx) (j := ⟨0, by decide⟩) (by decide) (.var _ _ _ _)
    (.comp (.lnat (i := natIdx) (by decide) _ _ _) (.ident _ _))

/-- `⟨pr(zero, succ), succ ∘ zero ∘ I⟩ ⇒ succ ∘ zero ∘ ! ∘ I`. -/
theorem prSuccZero_red :
    seq.Red oneE (.fac prFac ![natE] ![.nt zeroNT ![], .nt succNT ![]]) succZero
      (.comp (.nt succNT ![]) (.comp (.nt zeroNT ![]) (.comp (.fac bangFac ![oneE] ![])
        (.id oneE)))) := by
  have h := Red.lfact (ds := seq) (T := oneE) (i := natIdx) (Ks := ![natE])
    (es := ![.nt zeroNT ![], .nt succNT ![]]) (j := ⟨1, by decide⟩) (Ks' := ![])
    (c := .comp (.nt zeroNT ![]) (.id oneE)) (by decide)
    (.comp
      (.lfact (i := natIdx) (Ks := ![natE]) (es := ![.nt zeroNT ![], .nt succNT ![]])
        (j := ⟨0, by decide⟩) (Ks' := ![]) (by decide)
        (.comp (.fn (i := oneIdx) (.rfact (by decide) _ _ _))
          (.lnat (i := natIdx) (by decide) _ _ _)))
      (.lnat (i := natIdx) (by decide) _ _ _))
  -- `!` comes out of FN as `ψ₁` at objects and arguments indexed by `Fin 0`.
  refine Eq.mp (congrArg (seq.Red oneE _ _) ?_) h
  refine congrArg (AExp.comp _) (congrArg (AExp.comp _) (congrArg (AExp.comp · _) ?_))
  refine congrArg₂ (AExp.fac _) ?_ ?_
  · funext k; fin_cases k; exact app0
  · funext k; exact k.elim0

/-- `⟨eval, pair(curry(pi2), zero) ∘ I⟩ ⇒ zero ∘ I`. -/
theorem evalPair_red :
    seq.Red oneE (.nt evalNT ![natE, natE])
      (.comp (.fac pairFac ![oneE, expE, natE]
        ![.fac curryFac ![oneE, natE, natE] ![.nt pi2NT ![oneE, natE]], .nt zeroNT ![]])
        (.id oneE))
      (.comp (.nt zeroNT ![]) (.id oneE)) := by
  refine .rnat (i := expIdx) (j := ⟨0, by decide⟩) (by decide)
    -- `⟨pair(curry(pi2), zero) ∘ I, prod(exp, nat), exp⟩ ⇝ ⟨curry(pi2), pair(I, zero ∘ I) ∘ I⟩`
    (Dest.app (i' := prodIdx) (q := ⟨0, by decide⟩) (j := ⟨0, by decide⟩)
      ?_ ?_ ?_ ?_ ?_ ?_ (.comp (.rfact (i := expIdx) (by decide) _ _ _) (.ident _ _)) (.var _ _ _ _))
    -- `⟨I ∘ pi2, pair(I, zero ∘ I) ∘ I⟩ ⇒ zero ∘ I`
    (.comp (.rnat (i := prodIdx) (j := ⟨1, by decide⟩) (by decide) (.var _ _ _ _)
        (.comp (.comp (.ident _ _) (.lnat (i := natIdx) (by decide) _ _ _)) (.ident _ _)))
      (.ident _ _))
  all_goals decide

/-- Hagino, Thm 4.3.1 applied to `⟨pi1, pair(zero, zero) ∘ I⟩ ⇒ zero ∘ I`: `zero ∘ I` is a
canonical element of `nat` and `pi1 ∘ pair(zero, zero) ∘ I ≡ zero ∘ I`. -/
theorem fstPair_sound :
    seq.IsCanonicalElement oneE (.comp (.nt zeroNT ![]) (.id oneE)) natE ∧
      FreeCat.Rel seq.theory oneE natE fstPair (.comp (.nt zeroNT ![]) (.id oneE)) :=
  Red.sound CPL.Examples.Computable.library_computable fstPair_red
    (.fac ⟨prodIdx, by decide, rfl⟩ (.id _)) fstPair_element

end CPL.Examples.Reduction
