module

public import CPL.Prog.Eval
public import CPL.Prog.Show
public import CPL.Examples.Reduction
meta import CPL.Prog.Eval
meta import CPL.Prog.Show
meta import CPL.Examples.Reduction

/-!
# Running the evaluator on the declarations of Figure 3.1

The evaluator `DeclSeq.eval` (`CPL/Prog/Eval.lean`) applied to the examples of
`CPL/Examples/Reduction.lean`, with `T = 1`. The results are printed with the names of Figure 3.1
(`CDT.Library.names`) and checked with `#guard`, which runs the compiled evaluator when this file
is built:

* `⟨pi1, pair(zero, zero) ∘ I⟩ ⇒ zero ∘ I`;
* `⟨pr(zero, succ), succ ∘ zero ∘ I⟩ ⇒ succ ∘ zero ∘ ! ∘ I`;
* `⟨eval, pair(curry(pi2), zero) ∘ I⟩ ⇒ zero ∘ I`.

The first result is also checked by the kernel (`fstPair_eval`), and soundness
(`DeclSeq.eval_sound`) turns it into the derivation `⟨pi1, pair(zero, zero) ∘ I⟩ ⇒ zero ∘ I`.
-/

@[expose] public section

namespace CPL.CDT.Library

/-- The names of the symbols of Figure 3.1. -/
def names : seq.Names where
  sym i := ["1", "0", "prod", "coprod", "exp", "nat", "list", "inflist", "conat", "dyn0"][i.val]!
  nt i j := ([[], [], ["pi1", "pi2"], ["in1", "in2"], ["eval"], ["zero", "succ"],
    ["nil", "cons"], ["head", "tail"], ["pred"], ["next0", "output0"]][i.val]!)[j.val]!
  fac i := ["!", "!!", "pair", "case", "curry", "pr", "prl", "fold", "copr", "univ0"][i.val]!

end CPL.CDT.Library

namespace CPL.Examples.Eval

open CPL AExp DeclSeq CDT.Library CPL.Examples.Element CPL.Examples.Reduction

/-- Evaluate `⟨e, c⟩` with fuel `n` and print the result. -/
def run (n : ℕ) (e c : GExp S₁₀) : Option String :=
  (seq.eval oneE n e c).map names.showGExp

#guard run 20 (.nt pi1NT ![natE, natE])
    (.comp (.fac pairFac ![oneE, natE, natE] ![.nt zeroNT ![], .nt zeroNT ![]]) (.id oneE)) ==
  some "zero ∘ I"

#guard run 20 (.fac prFac ![natE] ![.nt zeroNT ![], .nt succNT ![]]) succZero ==
  some "succ ∘ zero ∘ ! ∘ I"

#guard run 20 (.nt evalNT ![natE, natE])
    (.comp (.fac pairFac ![oneE, expE, natE]
      ![.fac curryFac ![oneE, natE, natE] ![.nt pi2NT ![oneE, natE]], .nt zeroNT ![]])
      (.id oneE)) ==
  some "zero ∘ I"

-- Too little fuel gives `none`.
#guard run 1 (.nt pi1NT ![natE, natE])
    (.comp (.fac pairFac ![oneE, natE, natE] ![.nt zeroNT ![], .nt zeroNT ![]]) (.id oneE)) ==
  none

/-- `⟨pi1, pair(zero, zero) ∘ I⟩ ⇒ zero ∘ I`, computed by the kernel. -/
theorem fstPair_eval :
    seq.eval oneE 20 (.nt pi1NT ![natE, natE])
      (.comp (.fac pairFac ![oneE, natE, natE] ![.nt zeroNT ![], .nt zeroNT ![]]) (.id oneE)) =
      some (.comp (.nt zeroNT ![]) (.id oneE)) := by
  rfl

/-- The derivation of `fstPair_red`, found by the evaluator. -/
theorem fstPair_red' :
    seq.Red oneE (.nt pi1NT ![natE, natE])
      (.comp (.fac pairFac ![oneE, natE, natE] ![.nt zeroNT ![], .nt zeroNT ![]]) (.id oneE))
      (.comp (.nt zeroNT ![]) (.id oneE)) :=
  eval_sound fstPair_eval

end CPL.Examples.Eval
