# Pre-submission checklist for `main.tex`

The draft was written with an LLM (Claude). arXiv bans authors for a year when a submission
shows unchecked LLM output: invented references, LLM meta-comments, placeholders. Tick every
item below by checking it against the original source, not against `nat-conat-mono.md` or this
list, which were written with the same tool.

Build: `latexmk -pdf main.tex` (in this directory). The PDF and auxiliary files are ignored by git.

## 1. Placeholders and meta-text

- [ ] `grep -n TODO main.tex` prints nothing. The current `\TODO`s are:
  - [ ] `\address` (affiliation or postal address, or remove the line)
  - [ ] `\email`
  - [ ] `\date`
  - [X] the "Use of AI tools" section (rewrite in your own words; name the model versions
    if you want, e.g. the one used for the proof and the one for the formalization)
  - [ ] reference `cpl-lean`: a commit hash or an archived version (Zenodo DOI)
- [ ] Remove the `\TODO` macro definition and the comment above it.
- [ ] Read the whole text once for sentences that address the reader as an assistant would
  ("Here is…", "Let me…", "you may want to…") or that describe the writing process.
- [ ] `grep -n Overfull main.log` prints nothing (on 2026-12-30: five boxes, 5–26pt, in
  the abstract, the proof of Lemma 3.1, the proof of Lemma 3.5 and Section 6).

## 2. References

For each entry: open the source itself, check authors, title, venue, volume, year, pages,
URL/DOI, and check that the claim made in the text is really in the source.

| Key | Entry to verify | Claims in the text to verify |
|---|---|---|
| `Hagino87` | Thesis, Edinburgh 1987; arXiv:2010.05167 | Quote "which we expect to be injective, but so far the author has been able neither to prove it nor to give a counter example" (§3.3.6, pdf page 72 of the local `docs/paper/cpl.pdf`); the `conat` declaration; `copr(pr(in1, in2 ∘ case(zero, succ)))`; Prop 3.3.2 (parametrized recursion in a CCC); Figure 3.1 |
| `AMM25` | Cambridge Tracts in TCS **vol. 62** (from a search result, not yet checked), 2025, DOI 10.1017/9781108884112 | Remark 2.5.16 (canonical morphism); Def 6.2.2 and Remark 6.2.3(4) (smooth class, M-well-powered); Thm 6.3.4; Cor 6.3.6; Cor 6.3.10; Thm 8.5.11 (hypotheses: complete, well-powered, smooth monos, `F` preserving monos); §9.1 (Assumption 9.1.1, Observation 9.1.5, Remark 9.1.7: numbers taken from the 2019 draft, **not checked in the published book**) |
| `TAKR75` | Comment. Math. Univ. Carolin. 16(2) (1975) 339–351 | that it is the source of the Initial-Algebra Theorem (AMM attributes Thm 6.3.4 to it as [290]) |
| `Barr93` | Theoret. Comput. Sci. 114(2) (1993) 299–315 | that it shows the canonical morphism is injective for set functors (the text says only "see also"; check what it actually proves and its hypotheses, e.g. accessible functors) |
| `AMMS13` | Logical Methods in Computer Science 9(3), 2013 (**volume/issue not checked**), lmcs.episciences.org/704 | that it concerns well-founded parts / initial algebras as in the text |
| `AMM-wf` | arXiv:1910.09401 (check whether a published version, e.g. FoSSaCS 2020, should be cited instead) | as above |
| `Taylor-wf` | Preprint, version of 13 December 2026, paultaylor.eu/ordinals/welfcr.pdf | Cor 6.12; Provisional assumption 4.1, Def 4.17, Assumption 4.21; Def 4.7 and Remark 4.11 (base category may be an elementary topos); the quotation "this property is self-dual, so the fact that A → F is mono must depend on the assumptions in Section 4" (check it word for word) |
| `CLW93` | J. Pure Appl. Algebra 84 (1993) 145–158 | that coproduct injections are monic in a distributive category. **So far checked only through nLab**; find the proposition number in the paper. Also check that a CCC with binary coproducts is distributive in their sense |
| `agda-unimath` | URL | that the page proves the inclusion is an embedding |
| `charity` | github.com/mietek/charity-lang | `nat_2_conat` in `doc/ch/conat.ch` (fold and unfold versions); consider citing a primary Charity reference (Cockett and Fukushima, "About Charity", 1992) instead of or besides the repository, after checking its bibliographic data |
| `cpl-lean` | repository URL | theorem names (next section); fix a commit |
| `Lean4` | CADE-28, LNCS 12699 (2021) 625–635 | bibliographic data |
| `Mathlib` | CPP 2020, 367–381 | bibliographic data |

Checked so far (2026-12-30, by Claude, against the files themselves; re-check by hand):

- [ ] `Taylor-wf`: the quotation is word for word (PDF page 37, after the proof of
  Corollary 6.12, in `lean/docs/references/welfcr.pdf`, dated 13 December 2026). "This
  property" there refers to Lambek's result that A and F are initial and final in the
  category of fixed points; the text was reworded to say so.

## 3. Mathematical claims outside the proof

- [ ] Heyting algebra example: a Heyting algebra is a CCC with binary coproducts; the pullback
  of `a → a ∨ b ← b` is `a ∧ b`. (If the text is changed to say it is a model of all of
  Figure 3.1, check `nat` and `conat` as well: both should be the top element.)
- [ ] "the free model of CPL is small": true of `FreeCat` in the Lean formalization; check
  that the text's wording matches.
- [ ] "In sets, `t(n, c) = min(n, c)`".
- [ ] The description of Taylor's hypotheses as "close to smooth classes", and of AMM §9.1
  (simple coalgebras) in Section 5.
- [ ] "Known results … assume subobject structure" in the abstract: still accurate after the
  checks above.

## 4. The proof

- [ ] Read Section 3 line by line against `CPL/CDT/Conat.lean`:
  Lemma 3.1 ↔ `zero_pred`, `succ_pred`, `pred_desc`, `desc_pred`;
  Corollary 3.2 ↔ `hom_ext_cases`, `hom_ext_left`;
  `s`, `T`, `t` ↔ `truncStep`, `truncExp` (with `precomp`);
  equations (3) ↔ `min_zero`, `zero_min_succ`, `succ_min_succ` (and `truncExp_precomp`);
  Lemma 3.3 ↔ the uniqueness step inside `min_comm`; Lemma 3.4 ↔ `min_diag`; Lemma 3.5 ↔
  `min_comm`; Theorem 1.1 ↔ `mono_of_pred`, `toConat_mono`.
- [ ] The order of arguments in `curry`/`ev` and `δ` is consistent throughout.

## 5. Formalization section

- [x] Theorem names exist: `CPL.NNO.toConat_mono`, `CPL.NNO.mono_of_pred`,
  `CPL.Examples.LibraryConat.toConatC_mono`, `CPL.Examples.LibraryConat.free_toConatC_mono`
  (`#check` after `lake build`, 2026-12-30). Their hypotheses match the text: cartesian
  monoidal, monoidal closed, binary coproducts, `NNO`, `Conat`; `mono_of_pred` takes
  `v ≫ q = pred ≫ coprod.map (𝟙 _) v`; `toConatC_mono` takes a model of `CDT.Library.theory`.
- [x] `#print axioms` for each gives only `propext`, `Classical.choice`, `Quot.sound`
  (2026-12-30). Re-run on the commit that the paper cites.
- [x] The sentence on the unformalized step matches `PLAN.md` §8.1 ("5c の構文版": the
  equivalence class of the expression `u` is `toConatC`).

## 6. arXiv

- [ ] Primary category math.CT, cross-list cs.LO.
- [ ] Endorsement for math.CT, if requested at submission.
- [ ] Licence.
- [ ] Abstract in the form under 1920 characters, without LaTeX macros that arXiv does not render.
- [ ] Upload the `.tex` (no `.bbl` needed: the bibliography is inline).
