# CLAUDE.md (lean/)

Lean 4 formalization of Tatsuya Hagino, *A Categorical Programming Language* (PhD thesis, Edinburgh, 1987).
The overall plan, phases and decisions are in `PLAN.md`. Read it before starting a new phase.
The planned scope was completed in December 2026; notes for the out-of-scope items (Chapter 5) and other future work are in `PLAN.md` §8. Section 3.5 (3g) was taken up again in December 2026 and done as steps 3g-1 to 3g-5 (`PLAN.md` §3; 3g-4 is the transfinite chain of footnote 10, 3g-5 the isomorphism `dyn'(I, O) ≅ exp(list(I), O)` of Ex 3.5.6). The evaluator of Section 5.1 (4h) was taken up in December 2026 as steps 4h-1 to 4h-3.

## Build

```bash
cd lean
lake exe cache get   # after a fresh clone or a Mathlib bump: download Mathlib's prebuilt .olean files
lake build           # build everything (default target: CPL)
lake env lean CPL/Foo.lean   # check a single file
```

- Toolchain: pinned in `lean-toolchain`. Mathlib is pinned in `lakefile.toml` to the release tag of the same version (do not write the version numbers in docs: the weekly bump does not update them).
- Never run `lake update` casually: it can move Mathlib. Bump the toolchain and Mathlib together, deliberately, in their own PR. `.github/workflows/lean-bump.yaml` does this weekly (`scripts/bump.sh`, see `docs/auto-bump.md`) and opens the PR; review its statement changes carefully.
- Build the whole project at the end of each piece of work, not just the file you edited.
- CI (`../.github/workflows/lean.yaml`) runs when `lean/` changes: it rejects `sorry`/`admit`, runs `lake build --wfail` (warnings are errors), and audits with `axiom-audit` that every declaration in the `CPL` namespace uses only the allowed axioms, and replays each `CPL` module with `leanchecker`. On pushes to `master`, weekly and on manual dispatch, a separate job exports `CPL` with `leanexport` and checks the export with the independent kernels bundled with Lean (`lean4lean`, `leanchecker-paranoid`). `lake check --paranoid` is not used: its con-leche and con-ron kernels decline the reflexive inductive `CPL.DeclSeq.FRed`, and nanoda runs out of memory on a hosted runner. Keep the build free of warnings.

## Dependencies and axioms

- Dependencies: Mathlib only (Batteries comes with it). Prefer Mathlib's `CategoryTheory`, order theory (`OrderHom.lfp`/`gfp`) and `Fin` tuples over home-made versions.
- Allowed axioms: `propext`, `Quot.sound`, `Classical.choice`. Check main theorems with `#print axioms`.
- `autoImplicit` is off: declare every variable.
- Mathlib lemma names: confirm a name exists (`#check`, `exact?`, `grep` in `.lake/packages/mathlib`) before relying on it. Do not guess.

## The paper

- The paper is in `docs/paper/` (local only, git-ignored): `cpl.pdf`, its text split by chapter (`*.md`), `INDEX.md`, and the LaTeX source (`tex/`). `scripts/paper/build.sh` generates all of it from the arXiv source (arXiv:2010.05167v1, pinned by SHA-256), typeset with TeX Live in the page layout of the 1992 DVI; run it if the directory is missing (needs TeX Live 2021 or later, poppler, python3; CI does not run it).
- `docs/paper/INDEX.md` lists every section and numbered definition and theorem with its text file and line, PDF page and TeX source line: use it to read just the part you need.
- The text is `pdftotext -layout` output: symbols are right (⟨⟩ ⊤ ⊑ ⊔ ⊣ ′), but sub- and superscripts sit on lines of their own and diagrams are lost. When a formula matters, read it in `tex/` (macros in `tex/mymacros.tex`; e.g. `\minfix`/`\maxfix` are μ with a bar below/above, both `µ` in the text); for a diagram, read the PDF page named in the `<!-- pdf page N -->` marker.
- PDF page = printed page + 6 from chapter 1 on. Page breaks match those of the original typesetting (`thesis.dvi`), except that pages 53–57 and 81 begin a few lines earlier or later; the arXiv source differs from it only in the author's address and one citation year (Burstall and Goguen 81, not 82).
- The Haskell implementation in `../src/` is a reference for the intended behaviour (variances: `Variance.hs`; functorial expressions: `FE.hs`; type inference: `Typing.hs`, `Subst.hs`; reduction: `Simp.hs`).

## Conventions

- Every file uses the Lean module system, like Mathlib does (otherwise Lake warns on each Mathlib import). Start files with:

  ```lean
  module

  public import Mathlib.Foo
  public import CPL.Bar

  /-! # Title ... -/

  @[expose] public section
  ```

  `@[expose]` keeps definition bodies visible to importing files, so they can be unfolded there. Add each new file to `CPL.lean` as `public import`.
- Module layout follows `PLAN.md` §2.1 (`CPL/Category`, `CPL/CSL`, `CPL/CDT`, `CPL/Prog`, `CPL/Examples`). Keep files to a few hundred lines.
- `README.md` (English, for readers of the repository) lists the main results. Update its table when a major result is added.
- Each definition or theorem taken from the paper gets a docstring naming it, e.g. `/-- Hagino, Def 2.4.5: typing of annotated expressions. -/`, and a row in `docs/paper-map.md`.
- Record every departure from the paper in `docs/deviations.md`: errors or gaps found, changed definitions, extra hypotheses. Say what changed, why, and what it affects.
- Statement first: write a theorem's statement with `sorry`, get it reviewed or at least type-checked, then prove it.
- `sorry` is allowed on work branches (CI fails on them, which is fine for a draft) but not when a milestone (a phase step in `PLAN.md`) is closed. Check with `grep -rn "sorry" CPL`.
- Tick off steps in `PLAN.md` as they are completed.

## Git workflow

- Work on branches named `lean-<phase>-<topic>` (e.g. `lean-phase2-inference`) and open PRs against `master` (`gh pr create --base master`).
- Until the merge into `master` (December 2026), the integration branch was `lean`; it is no longer used.
- Do not commit files outside `lean/` (e.g. `../cutsea.cpl`) as part of this work.

## Lean pitfalls met so far

### Variance categories `C^v`

- `VarCat C v` is a `def`, so `(X : C)` ascriptions do not unfold it. Use `@Quiver.Hom C _ X Y`, `CategoryStruct.id (obj := C)`, or the helpers `VarCat.homPos`/`homNeg`/`ofHomPos`/`ofHomNeg`.
- Instance search does not see through computed variances (e.g. `Subsingleton` for homs of `VarCat C (neg * fixed)`). Use explicit lemmas such as `VarCat.fixed_hom_ext`.
- Equalities whose two sides have types that agree only up to computation on variances (e.g. a functor into `VarCat C (.neg * .pos)` and one into `VarCat C .neg`) break `rw`, `change` and `calc` ("motive is not type correct", "failed to synthesize `Trans`"). Prove two equalities with uniform types and join them with `exact s₁.trans s₂.symm`, which unifies at default transparency. Unfolding lemmas proved by `rfl` (e.g. `argFunctor_pos`) are more robust than `change`.
- To prove an equality of functors built from per-variance pieces: state the per-variance equality for a variable `v : Var`, prove it by `cases v <;> rfl`, then lift it with `congrArg Functor.pi (funext …)`. `Functor.pi F ⋙ Functor.pi G` and `Functor.pi (fun i => F i ⋙ G i)` are definitionally equal, as are `(F ⋙ G).op` and `F.op ⋙ G.op`.

### Transparency and elaboration

- Define a concrete signature with `abbrev` (as `CPL.Examples.CCC.sig`), not `def`. Otherwise `sig.Γ` and `Γ` do not unify at instance transparency, and `rw` fails with "motive is not type correct" on goals that mix `FExp sig.Γ n` and `FExp Γ n`.
- `FreeCat Θ` is a `def` synonym of `FExp S.Γ 0`. A term of type `FExp` used where an object of `FreeCat Θ` is expected elaborates, but `simp`/`rw` then fail ("not type-correct under the `implicit` transparency level"). Wrap such terms with `FreeCat.of Θ`, and make helpers that build objects or assignments `abbrev` (`fnObj`, `assignment`, `struct`) so that `(assignment hS).fn` reduces to `fnAssign hS`. In these situations, strip `eqToHom`s with `refine (eqToHom_comp_heq_iff _ _ _).2 ((comp_eqToHom_heq_iff _ _ _).2 ?_)` instead of `simp only`.
- Functors defined with `def` (Mathlib's `Prod.sectL`, our `leftFunctor` before it became an `abbrev`) do not unfold at instance transparency, so `rw` on terms typed through them fails. Use `abbrev` for such functors (`CPL.param`) and for objects built from data (`LeftAt.pull`).
- Structure fields with implicit index binders (e.g. `CSig.ntDom : ∀ {n}, NT n → FExp Γ n`) cannot be filled in with `| pat => …` alternatives. Define the function separately by pattern matching (`def ntDom : {n : ℕ} → NT n → … | _, .fst => …`) and pass it in. For fields with strict-implicit binders (`∀ ⦃k v⦄ (F : …)`), name the binders when proving them in `where`: `map_fn _ _ F := …`.
- A structure field proved by a tactic block is elaborated after the other fields, so a later field whose type mentions it (e.g. `CStruct.Hom.map_nt` mentions `map_fn`) sees a metavariable ("declaration has metavariables"). Prove such a field as a separate theorem first (`FreeCat.liftFunctor_map_fn`).
- Inside a proof, a `let`-bound tuple (`let Ms := ![…]`) and a `![…]` built from `X`/`Y`/`Z` with implicit arity in a `have` statement can leave unification stuck. Use top-level `abbrev`s, and take contexts from the equation itself (`(CEq.ofTEq eq4).ρ f`) rather than restating them.
- `lake env lean` on a single file does not catch everything `lake build` does (e.g. an undeclared universe `u` in `CStruct.{v, u}`). Always finish with `lake build`.

- `Fin ds.length` for a concrete `ds` defined with `def` (e.g. `CDT.Library.seq`) has no numerals: write `⟨5, by decide⟩`. `DeclSeq.length` is `@[reducible]` so that `Fin (cons D hD ds).length` and `Fin (ds.length + 1)` agree when rewriting; name the validity proof (`hD`, not `_`) or the two do not unify.
- In proofs about `ds.entry i`, a hypothesis to `rw` with must mention the same implicit indices as the goal (e.g. `classifyNT (k := ((cons D hD ds).entry i.succ).D.n) …`). State it with the goal's form and prove it by the lemma; it is accepted up to defeq.
- `cases` on a derivation whose index has an entry symbol (e.g. `h : ds.Red T (.nt ((ds.entry i).nt j) Ks) c c'`) fails: unifying `(ds.entry i).D.n` with `(ds.entry i').D.n` is not a constructor problem. First `generalize he : AExp.nt … = e at h`, then `cases h` and recover `i = i'` from `he` with `nt_entry_index`/`fac_entry_index`/`fn_entry_index`/`app_entry_index` (CPL/Prog/ReductionDet.lean). Prove such inversion lemmas once and use them.
- Mutual inductive predicates (`DeclSeq.Red`/`Dest`) do not work with the `induction` tactic. Mutual structural recursion works: a `mutual` block of theorems with term-mode `match h₁ with` and recursive calls on the subderivations.
- When building a derivation with `refine`, a side condition such as `(Es q).Occurs 0` may mention arguments that are still metavariables, and `by decide` fails ("Expected type must not contain metavariables"). Leave it as `?_` and finish with `all_goals decide`. Pass the implicit arguments that only occur in premises (e.g. `Ks'` of `Red.lfact`) explicitly.
- A function on `Fin 0` built by `mapE` (`fun j => if … then … else …`) is not definitionally `![]`. To state a result in the `![]` form, rewrite with `congrArg`s and close the leftovers with `funext k; exact k.elim0` (see `CPL.Examples.Reduction.prSuccZero_red`).
- Structural recursion through a premise of the form `∀ j, … → FRed …` (FULL-C-FACT) works in a `mutual` block: call the theorem on `hs j hj`.
- To bind an implicit argument of a constructor in a `match` pattern, name it: `| .app (j := j) hu _ _ hj _ _ hd, hp => …`.
- After `variable (ds) (T)` for the definitions of an inductive, write `variable {ds T}` before the theorems, or `T` becomes an explicit argument of every theorem that mentions it (`FRed.ucan hp` then fails with "expected `FExp`").
- In a `mutual` block of theorems, pass hypotheses such as `hC : ds.Computable` as explicit arguments, not through `variable … include`: the recursive calls do not count as uses, and the linter warns that the included variable is unused.
- `injection` on `FExp.app (ds.entry i).sym Ks = FExp.app (ds.entry i).sym Ls` gives four equations (arity, varity, symbol, arguments): name the last one, `injection h with _ _ _ h'`.

### Computing in the free category

- Chains of `≡` are easiest with `FreeCat.Eqv` (`≡` at some type, CPL/CSL/FreeMapE.lean): `Eqv.trans`, `comp_left`, `comp_right`, `assoc`, `comp_of_id_left` only need a typing of the composite, since types are unique. Get the typing of the next term of a chain with `(e.rel ht).typed.2`, and go back to `Rel` with `Eqv.rel`/`Eqv.rel'`.
- `rw … at e` on an `Eqv` chain rewrites both sides. To change one term, rewrite the auxiliary relation or typing before joining it to the chain (see `CPL.DeclSeq.dest_app` in CPL/Prog/SoundnessNatF.lean).
- Instances of the equations of a declaration unfold with `simp only [CEq.rename, DeclEq.leq, CEq.ofTEq, TEq.inst, TEq.rename, DeclEq.leqT, AExp.rename, AExp.subst, AExp.bind, DeclEq.mapL, FExp.mapE_rename, FExp.mapE_subst, FExp.mapE_bind]` (adapt the names). Then `rw [Entry.fac, (ds.entry i).hom.facPremCod_fac]`, `congr 1` and `funext x; exact Fin.cases rfl (fun _ => rfl) x` (see `CPL.DeclSeq.leq_rel`).
- In `Rel.inst` the premises are indexed by `Fin φ.n`. Annotate the binder (`fun (k : Fin (ds.entry i).D.m) => …`), or `rw` in the body fails with a type mismatch.
- Lemmas stated with `fun p => Ks p.succ` and `Ks 0`, instantiated at `Ks := Fin.cons T A`, produce `Fin.cons T A p.succ`; normalize with `simp only [Fin.cons_zero, Fin.cons_succ] at h` before matching.

### Computability sets (Section 4.3)

- `F̃` is defined before its properties are known, so fixed points are `SetFix.lfp`/`gfp` of arbitrary maps; use `SetFix.lfp_le` (induction) and `SetFix.le_gfp` (coinduction), and `map_lfp_le`/`gfp_le_map` once the step is shown monotone (`leftStep_mono`, `rightStep_mono`).
- To use a property of `F̃` for a symbol `F` of `S'` inside an induction on `FExp`, go through `GoodSym.mono`/`funct`/`decomp`/`dest` (built with `DeclSeq.sym_cases`), which turn `F` into the declared functor of an entry.
- `rw` does not see through a `set` variable: a lemma whose left-hand side is a composite such as `((E.subst Fs).subst σ).subst _` does not match `(E''.subst σ).subst _` for `set E'' := E.subst Fs`. Use a version of the lemma for a plain `E` (`closeAt_subst'`) and rewrite with the `set` equation afterwards.
- `obtain rfl : c' = c := h` and `rintro _ rfl` eliminate whichever side is a local variable, which may be the one still needed later (`c₀`). Rewrite instead: `rw [show c' = c from h]`.
- In a `mutual` block of structural recursion, `subst` (or `obtain rfl`) on a variable that a premise mentions replaces that premise by a cast, and the recursive call on it is no longer structural ("failed to eliminate recursive application"). Make the recursive calls first (`have h := FDest.ucan hd …`), then rewrite with `rw [hkj]` instead of `subst`.
- When a lemma's hypothesis such as `Ks x = .app F (fun p => KsR p.succ)` is closed by `rfl`, pass `KsR` explicitly: with `_` it is solved from that equation (`KsR := Ks`), not from the later membership hypothesis.
- Tait's method (Section 4.3) is stated for a reduction system `R : ds.RedSys` (CPL/Prog/Interp.lean): LAZY is `ds.lazy`, FULL is `ds.full` (CPL/Prog/FNormBasic.lean). Only the parts that depend on the reductions of right objects (Prop 4.3.9 for right objects, `DestAt`, Lemma 4.3.15) are proved separately (`functAt_right`/`ffunctAt_right`, `destAt`/`fdestAt`, `calc_fac_right`/`fcalc_fac_right`) and passed to `RedSys.goodAt_of` and `RedSys.calc_of_hasType_of`. In generic proofs use the fields (`R.red_comp`, `R.red_lnat`, …) instead of constructors. `ds.lazy.red T` unfolds to `ds.Red T`, so constructors of `Red` can be given where `ds.lazy.red` is expected.
- Generic lemmas live in `DeclSeq.RedSys`; in the files for one system, `open RedSys` inside `namespace DeclSeq`. A private helper with the same name in both namespaces becomes ambiguous after `open RedSys` (rename one, e.g. `lazy_hprev`).
- `induction'` is not available.
- Typings as structures (`Exp.Typing`, `Exp.FamTyping`, CPL/CSL/Inference.lean): destructure them first (`intro ⟨l, ρ, a, K, L, h, hs⟩`). Otherwise substitutions get types such as `Fin t₀.l → FExp S.Γ t.head.l`, only definitionally equal to `… → FExp S.Γ t.l`, and `rw`/`simp` fail to find patterns; then use term-mode `congrArg`/`Eq.trans`.
- `Fin.cases h₁ (Fin.cases h₂ Fin.elim0)` fails for a dependent motive (`Fin.elim0` has a non-dependent type): write `fun i => i.elim0`.
- A section `variable [DecidableEq V]` makes the linter warn on every theorem that does not use it. Declare it after the lemmas that do not need it. For strong induction on an index, state `∀ n, ∀ i, i.val = n → P i` with `suffices` and use `induction n using Nat.strong_induction_on`.

### Name resolution

- Inside `namespace CPL.FExp`, the body of `theorem Unifiable.exists_mgu` resolves `exists_mgu` to itself (the current declaration's namespace comes first). Write `FExp.exists_mgu`.
- Inside `namespace CPL.MixedFunctor` (and similar), `Functor.ext` can resolve to the root `Functor.ext` (the Haskell-style class). Write `CategoryTheory.Functor.ext`.
- Inside `namespace CPL` with `open CategoryTheory`, `Functor.comp_map`, `Functor.map_id` and `Functor.map_comp` can resolve to the root (Haskell-style) lemmas, and `Prod.snd C D` to the root `Prod.snd`. Write `CategoryTheory.Functor.comp_map`, `CategoryTheory.Prod.snd C D`, or use the dot form `U.map_id`.
- Inside `namespace CPL.CSig`, names such as `Γ` and `NT` resolve to the structure's projections. Put helper definitions for a concrete signature in their own namespace (as `CPL.EqSig` and `CPL.Examples.CCC` do).
- `AExp.Ctx` is an `abbrev` of a function type, so dot notation `ρ.rename` fails ("`Function.rename`"). Call such functions as `Ctx.rename σ ρ`.
- Inside `namespace CPL` with `open CategoryTheory`, `Equivalence.mk` resolves to the root `Equivalence` (equivalence relations): write `CategoryTheory.Equivalence.mk`.
- Inside the namespace of a structure (e.g. `CPL.NNO`), `rec` is the structure's recursor: a `def rec` fails with "has already been declared". Use another name (`primRec`).

### Functorial expressions and tuples

- Matrix notation `![…]` needs `Mathlib.Data.Fin.VecNotation`. Write varity matrices as `Matrix.of (fun k => …)` so `Matrix.vecMul` lemmas apply.
- `(FExp.app F ![a, b]).subst Ms` and `FExp.app F ![a.subst Ms, b.subst Ms]` are not definitionally equal (the argument functions differ for a variable index). Prove such equalities with `congrArg (FExp.app F) (funext fun i => by fin_cases i <;> rfl)`. `fin_cases` needs `Mathlib.Tactic.FinCases`.
- `injection` on an equality of `FExp.app` with the same indices gives plain equalities, not `HEq`.
- After `fin_cases i`, an index appears as `⟨1, ⋯⟩` and `![a, b] ⟨1, ⋯⟩` does not reduce by itself. Use `simp only [Fin.zero_eta, Fin.mk_one, Matrix.cons_val_zero, Matrix.cons_val_one]`; simp handles the dependent typing proofs.

### Denotations and `HEq`

- To compare denotations up to `eqToHom`: unfold `den` with `simp only [den]`, change the objects of `ξ.nt`/`ξ.fac` with `CSig.Assignment.nt_congr`/`fac_congr`, merge the `eqToHom`s with `simp only [Category.assoc, eqToHom_trans, eqToHom_trans_assoc]`, then `congr` (see `CPL.Examples.CCC.e_den`).
- Statements relating denotations whose types are only propositionally equal (e.g. of `e[K₁, …, Kₗ]` at `A` and of `e` at `ξK(A)`) are easiest as `HEq`: strip `eqToHom`s with Mathlib's `eqToHom_comp_heq_iff`, `comp_eqToHom_heq_iff`, `heq_eqToHom_comp_iff`, `heq_comp_eqToHom_iff`, combine with `heq_comp`, and use the congruence lemmas in `CPL/CSL/DenotationSubst.lean` (see `AExp.den_subst`). Generalize the induction over the types (`induction h generalizing K' L'`).
- `rw [den_comp]` without its typing arguments leaves them as new goals. Pass them (`rw [den_comp ξ A ω h₁ h₂]`).
- `rw [den_comp …]` can fail with "not type-correct under the `implicit` transparency level" when a typing was built with `▸` casts or mixes `(S.extend D).Γ` and `D.extΓ`. State the equation with `have c := den_comp ξ A ω h₁ h₂` and use it through `heq_of_eq c`.
- In `HEq` chains, write `refine HEq.trans (lemma …) ?_` rather than `refine (lemma …).trans ?_` when the lemma's implicit arguments must come from the goal; the dot form elaborates the lemma first and leaves stuck metavariables ("typeclass instance problem is stuck").
- Mathlib's `eqToHom_comp_heq_iff` needs both sides in the same category. To strip `eqToHom`s from a morphism of `C` compared with one of `C^v`, use `CPL.eqToHom_comp_comp_eqToHom_heq`. Generic `HEq` lemmas are in `CPL/Category/HEq.lean`; those for morphisms of `C^v` (`VarCat.ofHom`, `toHom'`, per-variance `HEq`s) in `CPL/Category/VarianceHom.lean`. Look there before writing a new one.

### Mathlib categories

- In `Type u`, apply a morphism as a function (`f x`), build one with `TypeCat.ofHom`, and get pointwise equations from an equation of morphisms with `ConcreteCategory.congr_hom h x`. When its type does not match the goal directly ("Type mismatch" with a cone's `π.app`), go through `have h := …; exact h`. `ext b n` on a morphism into a function type may not consume `n`: use `ext b; funext n`.
- To name an argument that only appears inside a definitional unfolding (e.g. the parameter object `P` with `(conatG ξ).obj X 0 = (ξ coprod).obj P`), define a subtype with an `rfl` proof, `def conatArg X : {P // … = (ξ coprod).obj P} := ⟨_, rfl⟩`, and use `.1`; the same for morphisms (`conatMapArg`). Unification alone (`leftInjP _ _ _ _ _ 1` against the expected type) fails.
- Passing a named argument such as `(g := h)` to a lemma whose other explicit arguments fix an index (`k := id`) can elaborate `g` too early ("expected `toCs P (?k 1) ⟶ …`"). Leave it out and let `HEq.rfl` and the final `exact` determine it.
- `ℕ∞` lemmas (`zero_lt_one`, `tsub_add_cancel_of_le`, `Order.one_le_iff_ne_zero`) need imports beyond `Mathlib.Data.ENat.Basic`: `Mathlib.Algebra.Order.Group.Nat`, `Mathlib.Algebra.Order.Monoid.WithTop`, `Mathlib.Order.SuccPred.ENat`, `Mathlib.Algebra.Order.SuccPred`.
- A `CartesianMonoidalCategory` built from data (`CPL.Examples.LibraryCCC.cartesian`) is used with `letI := cartesian ξ hξ` in statements and `let _ := …` in proofs. `X ⊗ Y` and the underlying object (`prodC ξ X Y`) are only definitionally equal, so `eqToHom_trans` lemmas whose objects were elaborated in the other form do not fire with `rw`/`simp`: state such morphisms with the underlying objects (`evalC : prodC … ⟶ B`), or use `erw`.
- Structures built from a model with `def` (`LibraryCCC.nno`) do not unfold at reducible or implicit transparency: `(nno ξ hξ).N = natC ξ` holds by `rfl`, but not by `with_reducible rfl`. A goal that mixes the two forms breaks `rw` ("not type-correct under the `implicit` transparency level"). Use one form throughout, e.g. through `noncomputable abbrev natN := @NNO.N C _ (cartesian ξ hξ) (nno ξ hξ)` (CPL/Examples/LibraryConat.lean).
- With a non-instance structure such as `cartesian ξ hξ`, dot notation `(nno ξ hξ).N` in a statement fails with "failed to synthesize `CartesianMonoidalCategory C`" (the instance argument of `NNO.N` is synthesized, not unified). Write `@NNO.N C _ (cartesian ξ hξ) (nno ξ hξ)` or put `letI := cartesian ξ hξ` in front.
- A lemma whose conclusion is an instance (e.g. `PreservesColimitsOfShape ℕ (param F A ⋙ H)`), used as `haveI := lemma (adj A)`, leaves its implicit functors as metavariables when they occur only in the conclusion, and later instance problems get stuck. Pass them (`lemma (F := F) (adj A)`).
- Transfinite induction on a well-ordered `J` with `[SuccOrder J] [WellFoundedLT J]`: `induction j using SuccOrder.limitRecOn with | isMin j hj => … | succ j hj ih => … | isSuccLimit j hj ih => …`; in `OrderBot`, `obtain rfl := hj.eq_bot`. To construct data by such an induction, prove that the data are unique and exist (`Prop`s) instead of defining them by recursion (see `CPL.Transfinite.InitialChain.compat_exists`), and take colimits at limit elements with `(Set.principalSegIio j).cocone F` (`Functor.IsWellOrderContinuous`).
- For a coalgebra of a functor built as `param G A ⋙ K` (e.g. `T_{I,O}` of `dyn'`), `X.str ≫ snd _ _` mixes `(T A).obj X.V` with the written-out product and `rw` fails ("not type-correct under the `implicit` transparency level"). Restate the structure with its codomain written out (`abbrev str X : X.V ⟶ (ihom I).obj X.V ⊗ O := X.str`, `CPL/CDT/DynList.lean`) and state the coalgebra-morphism condition in that form; it is accepted where `Coalgebra.Hom.h` is expected. `rw [← curry_natural_left]` rewrites the first `f ≫ curry g` it finds: pass its arguments.
- `(h : ∃! x, P x).2 y hy` leaves a goal `(fun x => P x) y`: `beta_reduce` before `rw`.
- `ℕ : Type`, so in a model in `Type u` use `ULift.{u} ℕ` and compose with `Equiv.ulift` (see `CPL.Examples.SetModel.natEquiv`).
- The object `E.obj ξ (Fin.cons X a)` of a constant expression such as `1` still depends on `X` through a function on `Fin 0`; it equals `ξ1` only propositionally: `congrArg (ξ.fn _).obj (funext fun j => j.elim0)` (`SetModel.natF_obj_zero`).
- Morphisms of Mathlib's `Type` category are wrapped functions: build them with `TypeCat.ofHom f`, apply them with `f.hom'.toFun x` (plain coercion may fail to elaborate when the objects are not syntactically types).
- In the dialgebras of `CPL/CDT/Adjoint.lean`, morphisms such as `η_A` have types like `(Prod.snd C D).obj (X, A) ⟶ (Prod.fst C Dᵒᵖ ⋙ U).obj (X, op A)`, and `rw [U.map_id]` fails to find its pattern even after `change` (`rw [← adj.homEquiv_unit]` fails even in a clean context). Restate the condition with clean types in a helper lemma, prove it with term-mode `congrArg`/`Eq.trans`, and pass the helper where the dialgebra condition is expected (it is accepted up to defeq).
- Inside `namespace CPL`, `Pi.map_id` and `Pi.map_comp_map` resolve to the root lemmas about functions: write `Limits.Pi.map_id`. `Pi.lift_π` says `Pi.lift (Pi.π f) = 𝟙`; the projection of a `Pi.lift` is `Pi.lift_comp_π` (dually `Sigma.ι_comp_desc`; `Sigma.ι_desc` is deprecated).
- An endofunctor built from `∐`/`∏ᶜ` (`DomainEq.sumF`, `prodF`) should be an `abbrev`: with a `def`, `(prodF G).obj X` and `∏ᶜ G.obj X` do not match and `rw [Category.assoc]` fails with "not type-correct". Write `Limits.Sigma.map fun i => F.map h i` (not `Sigma.map (F.map h)`) for `F : C ⥤ (ι → C)`, or `Sigma.ι_map` does not fire.
- `show H a ⨯ X = H b ⨯ Y` parses wrongly (`⨯` binds looser than `=`): parenthesize both sides.
- In a cartesian closed category, unfold `curry`/`uncurry` with `CPL.CCC.beta` (`lift p (m ≫ curry F) ≫ ev A Y = lift p m ≫ F`) rather than `simp`: simp's right-associated normal form hides the `m ≫ curry F` pattern. Keep the composites short by first proving helper equations in `@[reassoc]` form.

### Executable code (the evaluator)

- `#eval` and `#guard` in a module file fail with "Invalid `meta` definition … is not accessible here": add `meta import` for every module whose definitions they run (see `CPL/Examples/Eval.lean`). Prefer `#guard e == expected` to `#eval`: it is silent when it passes and fails the build otherwise. A doc comment cannot precede `#guard`; use `--`.
- Symbols of a sequence are matched with `classify`/`classifyNT`/`classifyFac`, and arguments are cast to the arity of the declaration with `castArgs` (a decidable check). In proofs, take the spec (`ds.classifyNT_spec α`, rewritten with the `split` hypothesis), `obtain ⟨rfl, h⟩ := Sigma.mk.inj_iff.1 hs` and `obtain rfl := eq_of_heq h` to substitute the arity and the symbol; then `castArgs_self` removes the cast.
- `unfold f at h; split at h` splits the outermost `match` of `f`, which may be the match on a constructor already known: use `simp only [f] at h` for that, then `split at h` for the inner matches. For `do` blocks in `Option`, `simp only [Option.bind_eq_bind, Option.bind_some, Option.bind_eq_some_iff] at h`.
- `⟨fun h => by cases h, fun h => by cases h⟩` parses `cases h, fun …` as `cases` with two targets: parenthesize, `(by cases h)`.
