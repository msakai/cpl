module

public import CPL.Prog.FNormalization
public import CPL.Examples.Normalization

/-!
# Examples of FULL reductions (Hagino, Section 4.5)

With the declarations of Figure 3.1 and `T = 1`:

* `pair(succ, I) ∘ zero ∘ I` is canonical but not unconditioned (`pairSuccZero_not_ucan`), and
  `⟨pair(succ, I), zero ∘ I⟩ ⇒⇒ pair(succ ∘ zero ∘ I, zero ∘ I) ∘ I` (FULL-C-FACT), the
  unconditioned element the paper gives;
* `⟨pi1, pair(zero ∘ I, zero ∘ I) ∘ I⟩ ⇒⇒ zero ∘ I` (FULL-R-NAT; the paper's rule for `pi1`);
* `⟨eval, pair(curry(pi2) ∘ I, zero ∘ I) ∘ I⟩ ⇒⇒ zero ∘ I` (FULL-R-NAT through `prod`, whose
  domain is `prod(exp, X₁)`; the paper's rule for `eval`);
* Thm 4.5.4 for Figure 3.1: FULL always terminates with an unconditioned canonical element
  (`library_full_normalization`).
-/

@[expose] public section

namespace CPL.Examples.Full

open CPL AExp DeclSeq CDT.Library CPL.Examples.Element CPL.Examples.Reduction

/-- `zero ∘ I`. -/
abbrev zeroI : GExp S₁₀ := .comp (.nt zeroNT ![]) (.id oneE)

/-- `pair(succ, I)`, at the objects `nat, nat, nat`. -/
abbrev pairSucc : GExp S₁₀ := .fac pairFac ![natE, natE, natE] ![.nt succNT ![], .id natE]

/-- `pair(succ, I) ∘ zero ∘ I` is canonical but not unconditioned: `prod` is unconditioned, so
its factorizer must be applied to `I`. -/
theorem pairSuccZero_not_ucan : seq.Canonical (.comp pairSucc zeroI) ∧
    ¬ seq.UCan (.comp pairSucc zeroI) := by
  refine ⟨.fac ⟨prodIdx, by decide, rfl⟩ (.nt ⟨natIdx, ⟨0, by decide⟩, by decide, rfl⟩ (.id _)),
    fun h => ?_⟩
  rcases UCan.fac_inv (i := prodIdx) h with ⟨hnu, _⟩ | ⟨_, ⟨K, hK⟩, _⟩
  · exact hnu (by decide)
  · cases hK

/-- `⟨pair(succ, I), zero ∘ I⟩ ⇒⇒ pair(succ ∘ zero ∘ I, zero ∘ I) ∘ I`. -/
theorem pairSucc_full :
    seq.FRed oneE pairSucc zeroI
      (.comp (.fac pairFac ![oneE, natE, natE] ![.comp (.nt succNT ![]) zeroI, zeroI])
        (.id oneE)) := by
  have h := FRed.cfact (ds := seq) (T := oneE) (i := prodIdx) (Ks := ![natE, natE, natE])
    (es := ![.nt succNT ![], .id natE]) (es' := ![.comp (.nt succNT ![]) zeroI, zeroI])
    (p := zeroI) (by decide)
    (fun j _ => by
      fin_cases j
      · exact .lnat (i := natIdx) (by decide) _ _ _
      · exact .ident _ _)
    (fun j hj => absurd (by fin_cases j <;> decide) hj)
  refine Eq.mp (congrArg (seq.FRed oneE _ _) ?_) h
  refine congrArg (AExp.comp · _) (congrArg (AExp.fac _ · _) ?_)
  funext k; fin_cases k <;> rfl

/-- `⟨pi1, pair(zero ∘ I, zero ∘ I) ∘ I⟩ ⇒⇒ zero ∘ I`. -/
theorem fstPair_full :
    seq.FRed oneE (.nt pi1NT ![natE, natE])
      (.comp (.fac pairFac ![oneE, natE, natE] ![zeroI, zeroI]) (.id oneE)) zeroI :=
  .rnat (i := prodIdx) (j := ⟨0, by decide⟩) (by decide) (.var _ _ _ _)
    (.comp (.comp (.ident _ _) (.lnat (i := natIdx) (by decide) _ _ _)) (.ident _ _))

/-- `⟨eval, pair(curry(pi2) ∘ I, zero ∘ I) ∘ I⟩ ⇒⇒ zero ∘ I`. -/
theorem evalPair_full :
    seq.FRed oneE (.nt evalNT ![natE, natE])
      (.comp (.fac pairFac ![oneE, expE, natE]
        ![.comp (.fac curryFac ![oneE, natE, natE] ![.nt pi2NT ![oneE, natE]]) (.id oneE), zeroI])
        (.id oneE))
      zeroI := by
  refine .rnat (i := expIdx) (j := ⟨0, by decide⟩) (by decide)
    -- `⟨pair(curry(pi2) ∘ I, zero ∘ I) ∘ I, prod(exp, nat), exp⟩ ⇝⇝
    --   ⟨curry(pi2), pair(I, zero ∘ I) ∘ I⟩`
    (FDest.app (i' := prodIdx) (q := ⟨0, by decide⟩) (j := ⟨0, by decide⟩)
      ?_ ?_ ?_ ?_ ?_ ?_
      -- `⟨X₁[pair/prod] ∘ curry(pi2) ∘ I, I⟩ ⇒⇒ curry(pi2) ∘ I` (FULL-C-FACT with `p = I`)
      (.comp (.comp (.ident _ _) (.cfact (i := expIdx) (Ks := ![oneE, natE, natE])
          (es := ![.nt pi2NT ![oneE, natE]]) (es' := ![.nt pi2NT ![oneE, natE]]) (p := .id oneE)
          (by decide) (fun j h => absurd h (by fin_cases j; decide)) (fun j _ => by
            fin_cases j; rfl)))
        (.ident _ _))
      (.var _ _ _ _))
    -- `⟨I ∘ pi2, pair(I, zero ∘ I) ∘ I⟩ ⇒⇒ zero ∘ I`
    (.comp (.rnat (i := prodIdx) (j := ⟨1, by decide⟩) (by decide) (.var _ _ _ _)
        (.comp (.comp (.ident _ _) (.lnat (i := natIdx) (by decide) _ _ _)) (.ident _ _)))
      (.ident _ _))
  all_goals decide

/-- The result of the first example is unconditioned canonical (`FRed.ucan`). -/
theorem pairSucc_sound :
    seq.UCan (.comp (.fac pairFac ![oneE, natE, natE] ![.comp (.nt succNT ![]) zeroI, zeroI])
      (.id oneE)) :=
  pairSucc_full.ucan (.nt (i := natIdx) (by decide) _ _ (.id _))

/-- Hagino, Thm 4.5.4, for Figure 3.1. -/
theorem library_full_normalization {e p : GExp S₁₀} {K : GFExp S₁₀} (hp : seq.UCan p)
    (ht : (AExp.comp e p).IsElement oneE K) :
    ∃ p', seq.FRed oneE e p p' ∧ seq.UCan p' ∧ p'.IsElement oneE K :=
  full_normalization CPL.Examples.Computable.library_computable
    CPL.Examples.Normalization.one_terminal hp ht

end CPL.Examples.Full
