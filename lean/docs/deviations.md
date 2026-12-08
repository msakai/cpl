# Deviations from the paper

Every place where the formalization departs from Hagino (1987): errors or gaps in the paper, definitions changed to make a proof go through, extra hypotheses, and representation choices that change how a statement reads.

Format for each entry:

```
## D<n>: <short title>
- Paper: <item number, pdf page> — what the paper says
- Problem: why it cannot be taken as is
- Change: what the Lean development does instead
- Impact: which later results depend on the change
- Lean: <declaration names / files>
```

## Candidates (to be confirmed when the relevant phase is reached)

- **Def 2.6.5 / Prop 2.6.8** (pdf pages 47–48): the congruence ≡ that defines the free category has no functor laws (F(I) = I, F(e∘e′) = F(e)∘F(e′)). For a general CSL theory, ξF may then fail to be a functor. Options: add the functor laws to ≡, or assume Θ contains them. For theories coming from CDT declarations, the laws should follow from LFEQ/RFEQ and uniqueness (LCEQ/RCEQ).
- **Section 2.6** assumes Γ has no free-variant (⊥) functors "without loss of generality". This needs to be stated as an explicit hypothesis, or the reduction justified.
- **Section 4.3** (pdf pages 102–114) proves normalization only for simple left/right objects (footnotes 2 and 3) and leaves the general case as "obvious". The general case (Def 4.1.7 with productive objects (P)) has to be worked out.
- **Def 4.3.5** iterates over ordinals. The formalization will use Knaster–Tarski least/greatest fixed points instead (no change to the statement).
