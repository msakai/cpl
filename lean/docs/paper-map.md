# Paper ↔ Lean map

One row per numbered item of Hagino (1987) that has been formalized, or is deliberately covered by an existing Mathlib notion.
Status: `stated` (statement only, `sorry`), `proved`, `mathlib` (covered by a Mathlib definition or lemma), `skipped` (out of scope, see `PLAN.md` §6).

| Paper | Lean name | File | Status | Notes |
|---|---|---|---|---|
| Def 2.1.1 | `CPL.Var` | CPL/CSL/Variance.lean | proved | constructors `pos`, `neg`, `free` (⊥), `fixed` (⊤) |
| Def 2.1.2 | `CPL.VarCat`, `CPL.VHom` | CPL/Category/VarianceCat.lean | proved | C^⊤ keeps the objects of C, C^⊥ has one object (`PUnit`); see D1 |
| Def 2.1.3 | `CPL.Var.mul`, `CommSemiring Var` | CPL/CSL/Variance.lean | proved | `u • v` is `u * v` |
| Prop 2.1.4 | — | | not yet | `(C^u)^v = C^{u•v}`; not needed so far |
| Prop 2.1.5 | — | | not yet | `(C × D)^u ≅ C^u × D^u`; not needed so far |
| Def 2.1.6 | `Lattice Var`, `BoundedOrder Var` | CPL/CSL/Variance.lean | proved | `⊑` is `≤`, `⊔` is `⊔` (and `+`) |
| Prop 2.1.7 | `CPL.VarCat.embed` | CPL/Category/VarianceCat.lean | proved | the embedding functor `e_{u,v}` |
| Def 2.1.8 | `CPL.MixedFunctor` | CPL/CSL/MixedFunctor.lean | proved | a functor from a `Pi` category |
| Def 2.1.9 | `CPL.VarCat.negF`, `CPL.MixedFunctor.negate`, `fix`, `toFree` | CPL/Category/VarianceCat.lean, CPL/CSL/MixedFunctor.lean | proved | only in the form needed by Def 2.1.14 |
| Def 2.1.13 | `CPL.MixedFunctor.coerce`, `coerceF` | CPL/CSL/MixedFunctor.lean | proved | |
| Def 2.1.14 | `CPL.MixedFunctor.comp`, `argFunctor`, `CPL.FExp.varity` | CPL/CSL/MixedFunctor.lean, CPL/CSL/FExp.lean | proved | at a target varity `w ⊒ u ᵥ* V`; see D2 |
| Lemma 2.1.15 (1) | `CPL.VarCat.embed_negF`, `CPL.MixedFunctor.coerceF_negPi` | CPL/Category/VarianceCat.lean, CPL/CSL/MixedFunctorLaws.lean | proved | the case `w = −`, the only one needed |
| Lemma 2.1.15 (3) | `CPL.MixedFunctor.argFunctor_embed` | CPL/CSL/MixedFunctorLaws.lean | proved | in the form `e_{u,v} ∘ Gᵛ\|_w = Gᵘ\|_w` |
| Lemma 2.1.15 (4) | `CPL.MixedFunctor.coerce_coerce` | CPL/CSL/MixedFunctorLaws.lean | proved | |
| Lemma 2.1.15 (5)–(7) | `CPL.MixedFunctor.argFunctor_negF`, `coerceF_argFunctor` | CPL/CSL/MixedFunctorLaws.lean | proved | (7) for `u = −`; (5), (6) are definitional for `Functor.pi'` |
| Prop 2.1.16 | `CPL.MixedFunctor.comp_comp` | CPL/CSL/MixedFunctorLaws.lean | proved | for any intermediate varities; see D2 |
| Ex 2.1.17 | `CPL.Examples.FunctorialCalculus.K` | CPL/Examples/FunctorialCalculus.lean | proved | varity `(⊤, −)` by `decide` |
| `CFE(Γ)`, `ξ` on `CFE(Γ)` (Section 2.1) | `CPL.FSig`, `CPL.FExp`, `CPL.FExp.interp` | CPL/CSL/FExp.lean, CPL/CSL/MixedFunctor.lean | proved | de Bruijn variables `Fin n` |
| Prop 2.1.16, 2.1.18 (varity part) | `CPL.FExp.varity_subst` | CPL/CSL/FExp.lean | proved | the varity of `K[L]` is `varity K ᵥ* (varity Lᵢ)ᵢ` |
| Prop 2.1.18 | `CPL.FExp.interp_subst` | CPL/CSL/MixedFunctorLaws.lean | proved | `ξ(K[L]) = ξK[ξL]` |
| Def 2.2.1 | `CPL.CSig`, `CPL.FSig` | CPL/CSL/Signature.lean, CPL/CSL/FExp.lean | proved | symbols with domain/codomain functions; see D3 |
| Ex 2.2.2 | `CPL.Examples.CCC.sig` | CPL/Examples/CCC.lean | proved | Figure 2.1 |
| Prop 2.2.3 | `CPL.CSig.ofEquational`, `CPL.EqSig.opsEquiv` | CPL/CSL/Signature.lean | proved | the natural transformations `prod(s₁, …, sₙ) →· s` are the operations `s₁ … sₙ → s` |
| Def 2.2.4 | `CPL.CSig.Hom`, `CPL.FSig.Hom`, `CPL.FExp.rename` | CPL/CSL/Signature.lean | proved | |
| Def 2.2.5 | `CPL.CSig.instLargeCategory` | CPL/CSL/Signature.lean | proved | |
| Def 2.3.1 | `CPL.CStruct`, `CPL.CSig.Assignment`, `CPL.FExp.obj` | CPL/CSL/Structure.lean | proved | `FExp.obj ξ K A` is `ξK(A₁, …, Aₙ)` |
| Def 2.3.3 | `CPL.CStruct.Hom`, `CPL.VarCat.map`, `CPL.FExp.obj_map` | CPL/CSL/Structure.lean, CPL/Category/VarianceCat.lean | proved | conditions (2), (3) up to `eqToHom`; see D4 |
| Def 2.3.4 | `CPL.CStruct.instCategory` | CPL/CSL/Structure.lean | proved | `CMod(S)` |
| Prop 2.1.18 (objects) | `CPL.FExp.obj_subst` | CPL/CSL/Structure.lean | proved | `ξ(K[L])(A) = ξK(ξL(A))` |
| Def 2.4.1 | `CPL.Exp`, `CPL.AExp`, `CPL.AExp.skeleton` | CPL/CSL/Exp.lean | proved | annotations of a fixed number of variables; see D5 |
| Def 2.4.2, 2.4.3 | `CPL.FExp.MoreGeneral`, `CPL.FExp.Unifiable` | CPL/CSL/Exp.lean | proved | definitions only |
| Def 2.4.5 | `CPL.AExp.HasType`, `CPL.AExp.type` | CPL/CSL/Exp.lean | proved | extrinsic typing; types are unique (`HasType.unique`); see D5 |
| Def 2.4.6 | `CPL.AExp.subst`, `CPL.AExp.MoreGeneral` | CPL/CSL/Exp.lean | proved | |
| Prop 2.4.7 | `CPL.AExp.HasType.subst` | CPL/CSL/Exp.lean | proved | |
| Prop 2.4.4 | `CPL.FExp.Unifiable.exists_mgu`; for systems of equations `CPL.FExp.exists_mgu`, `FExp.IsMGU` | CPL/CSL/Unify.lean | proved | every unifier factors through the most general one; Robinson's steps as an induction, not an executable algorithm |
| Prop 2.4.8 | `CPL.Exp.exists_principal`, `Exp.Typing`, `Exp.Typing.IsPrincipal`; the paper's form `CPL.AExp.HasType.exists_mostGeneral` | CPL/CSL/Inference.lean | proved | the context of the morphism variables is inferred too; see D20 |
| Def 2.4.9 | `CPL.Exp.exists_principal` | CPL/CSL/Inference.lean | proved | not a separate definition: the type of `e` is that of a principal typing, unique up to renaming |
| Def 2.4.10 | `CPL.AExp.den`, `CPL.AExp.MorAssignment`; clauses `CPL.AExp.den_id`, `den_comp`, `den_nt`, `den_fac`, `den_fn`, `den_var` | CPL/CSL/Denotation.lean | proved | defined for every typing derivation; well-definedness (Prop 2.1.18) appears as `eqToHom` along `FExp.obj_subst`/`FExp.obj_app` |
| Ex 2.4.11 (typing) | `CPL.Examples.CCC.e_hasType` | CPL/Examples/CCC.lean | proved | the type of the most general annotation of `ev ∘ pair(f, π₂)` |
| Prop 2.1.18 (denotations) | `CPL.AExp.den_subst`, `CPL.AExp.den_bind` | CPL/CSL/DenotationSubst.lean | proved | denotations of `e[K₁, …, Kₗ]` (as `HEq`) and of `e[e''/f]` |
| Ex 2.4.11 (denotation) | `CPL.Examples.CCC.e_den` | CPL/Examples/CCC.lean | proved | in any structure of the CCC signature, up to `eqToHom` |
| Def 2.5.1 | `CPL.TEq`, `CPL.CEq`, `CPL.CTheory` | CPL/CSL/Sentence.lean | proved | sides are annotated expressions; see D6 |
| Def 2.5.2 | `CPL.CSig.Assignment.Satisfies`, `CPL.CStruct.Satisfies`, `Models` | CPL/CSL/Sentence.lean | proved | closed under instances: `Satisfies.inst` (soundness of Def 2.6.5 (6)) |
| Ex 2.5.3 | `CPL.Examples.CCC.theory`, `eq1`–`eq11`, `fstNat_holds` | CPL/Examples/CCCTheory.lean | proved | equations 9 and 11 corrected (D7); naturality of `π₁` derived in every model |
| Def 2.6.1 | `CPL.FreeCat`, `CPL.FreeCat.category`, `CPL.GFExp` | CPL/CSL/FreeCat.lean | proved | objects: closed functorial expressions of no variables |
| Def 2.6.2, Prop 2.6.3 | `CPL.GExp` | CPL/CSL/FreeCat.lean | proved | `AExp S Empty 0`; Prop 2.6.3 holds by construction (types of `AExp S V 0` have no variables) |
| Def 2.6.4 | `CPL.FreeCat.homSetoid` | CPL/CSL/FreeCat.lean | proved | `{e // ∅ ⊢ e : K → L}` |
| Def 2.6.5 | `CPL.FreeCat.Rel`, `CPL.FreeCat.Rel.typed` | CPL/CSL/FreeCat.lean | proved | with associativity and functor laws added; see D8 |
| Prop 2.6.6 | `CPL.FreeCat.category` | CPL/CSL/FreeCat.lean | proved | |
| Def 2.6.7 | `CPL.FreeCat.assignment`, `fnFunctor`, `CPL.FreeCat.struct` | CPL/CSL/FreeStruct.lean | proved | assumes `FSig.NoFree`; see D9 |
| Prop 2.6.8 | `CPL.FreeCat.models`, `struct_models`, `den_free` | CPL/CSL/FreeModel.lean | proved | functoriality of `ξF` from D8 |
| Thm 2.6.9 | `CPL.FreeCat.initial`, `lift`, `lift_unique`; well-definedness `CPL.FreeCat.Rel.sound` | CPL/CSL/FreeInitial.lean, CPL/CSL/FreeSound.lean | proved | initial among models in any universe |
| Def 3.1.1 | `CPL.Dialgebra` with `G = 𝟭` | CPL/CDT/Dialgebra.lean | proved | no separate definition: `DAlg(T, I)` is the category of `T`-algebras |
| Def 3.1.2 | `CPL.Dialgebra`, `Dialgebra.Hom`, `Dialgebra.category` | CPL/CDT/Dialgebra.lean | proved | |
| Def 3.1.3 | `CPL.LeftAt`, `CPL.RightAt`, `CPL.LDAlg`, `CPL.RDAlg` | CPL/CDT/Dialgebra.lean | proved | variances of `Right` swapped; see D10 |
| Prop 3.1.4 | `CPL.leftFunctor`, `leftMap_comm`, `leftMap_unique`; `CPL.rightFunctor`, `rightMap_comm`, `rightMap_unique` | CPL/CDT/Dialgebra.lean | proved | characterizing equation of `Left(f)` corrected; see D10 |
| Prop 3.1.5 | `CPL.leftAdjunction`, `CPL.rightAdjunction`; converses `leftAtOfAdjunction`, `rightAtOfAdjunction` | CPL/CDT/Adjoint.lean | proved | Mathlib `Adjunction`; unit is `η`, counit is `ε` |
| Def 3.2.1 | `CPL.Decl` | CPL/CDT/Decl.lean | proved | the semantic reading (`L = Left[F⃗, G⃗]`) is 3c |
| Def 3.2.2 (syntax, restriction) | `CPL.Decl`, `Decl.Valid`, `Decl.valid_iff` | CPL/CDT/Decl.lean | proved | variable `0` of `Eᵢ`, `Eᵢ'` is `F`; `Valid` is `vᵢ ⊔ vᵢ' = +` |
| Def 3.2.2, (∗) and (∗∗) | `CPL.Decl.var` | CPL/CDT/Decl.lean | proved | |
| Def 3.2.2 (continued) | `CPL.CSig.extend`, `CPL.CSig.extendHom`, `newSym`, `newNT`, `newFac`; sequences `CPL.DeclSeq` | CPL/CDT/Decl.lean | proved | `CSig.empty` is `⟨∅, ∅, ∅⟩` of 3.3.1 |
| 3.3 (variances of examples) | `CPL.Examples.CDTDecl` | CPL/Examples/CDTDecl.lean | proved | `1`, `prod`, `exp` (`−+`), `coprod`, `nat`, `list` checked by `decide` |
| Def 2.2.4 (action on expressions and sentences) | `CPL.AExp.rename`, `AExp.HasType.rename`, `CPL.TEq.rename`, `CPL.CEq.rename`, `CPL.CTheory.rename` | CPL/CSL/Rename.lean | proved | translation of expressions, equations and theories along a signature morphism |
| Def 3.4.1 (`E[e⃗]`, footnotes 8, 9) | `CPL.FExp.mapE`, `FExp.mapE_hasType` | CPL/CSL/MapExp.lean | proved | identities at fixed-variance arguments; assumes `FSig.NoFree`; see D11 |
| Def 3.4.1 | `CPL.DeclEq.leq`, `lceq`, `req`, `rceq`, `feq`; `CPL.CSig.declEqs`, `CSig.declTheory`, `rename_subset_declTheory` | CPL/CDT/TheoryEq.lean, CPL/CDT/TheoryFEQ.lean, CPL/CDT/Theory.lean | proved | `feq` is `LFEQ`/`RFEQ`; see D11 |
| Ex 3.4.2 | examples in `CPL.Examples.CDTDecl` | CPL/Examples/CDTDecl.lean | proved | `LEQ_{nat,1}`, `LEQ_{nat,2}` checked by `rfl` |
| Def 3.4.3 | `CPL.DeclSeq.theory`, `DeclSeq.IsModel`, `DeclSeq.freeStruct`, `freeStructInitial` | CPL/CDT/Theory.lean | proved | free structure via Section 2.6 |
| Def 2.4.10 + Def 3.4.1 (`ξ(E[e⃗])`) | `CPL.FExp.den_mapE` | CPL/CSL/MapExpDen.lean | proved | the denotation of `E[e⃗]` is the mixed variant functor `ξE` applied to the `ξeᵢ` |
| Prop 3.4.4 (on objects) | `CPL.DeclSem.leftF`, `leftG`, `leftAtOfC`, `leftAtOfC_desc`; `rightF`, `rightG`, `rightAtOfC`, `rightAtOfC_lift` | CPL/CDT/SemanticsArgs.lean, CPL/CDT/SemanticsInitial.lean | proved | `⟨ξL(A⃗), ξα⃗⟩` is an initial dialgebra with mediating morphism `ξψ` (from `LEQᵢ`, `LCEQ`); dually for right objects |
| Prop 3.4.4 | `CPL.DeclSem.leftFunctor_eq`, `CPL.DeclSem.rightFunctor_eq` (families `leftAt`, `rightAt`) | CPL/CDT/Semantics.lean | proved | `ξL = Left[F⃗, G⃗]` as functors `P → C`, from `LFEQ`/`RFEQ`; stated for a structure of `S.extend D` satisfying the equations of `D`; for sequences see `CPL.DeclSeq.leftFunctor_eq`; `Right` with the variances of D10 |
| Def 2.3.3 / 2.5.2 (reducts; satisfaction condition) | `CPL.CSig.Assignment.reduct`, `AExp.den_rename`, `CSig.Assignment.satisfies_rename_iff`, `models_rename_iff`, `reduct_id`, `reduct_comp` | CPL/CSL/Reduct.lean | proved | not numbered in the paper; needed to restrict a structure of a declaration sequence |
| Prop 3.4.4 (for sequences) | `CPL.DeclSeq.leftFunctor_eq`, `CPL.DeclSeq.rightFunctor_eq`, `DeclSeq.models_declEqs`, `DeclSeq.append` | CPL/CDT/SemanticsSeq.lean | proved | in a model of `ds₁, D, ds₂`, the functor declared by `D` (seen through `ds₂`) is `Left[F⃗, G⃗]` / `Right[F⃗, G⃗]` |
| Fig 3.1 (declarations) | `CPL.CDT.Library.one`, `zero`, `prod`, `coprod`, `exp`, `nat`, `list`, `inflist`, `conat`, `dyn0`; `seq`, `theory`; `*_valid`, `*_var` | CPL/CDT/Library.lean | proved | one sequence from the empty signature; validity and variances by `decide` |
| 3.3.1–3.3.2 (projection/injection declarations) | `CPL.DeclSem.right_proj_universal`, `left_inj_universal`, `rightProj`, `leftInj` | CPL/CDT/Universal.lean | proved | from Prop 3.4.4 on objects |
| 3.3.1–3.3.2 (naturality in the parameters) | `CPL.DeclSem.rightProj_natural`, `leftInj_natural`; at arbitrary parameters `rightProjP_natural`, `leftInjP_natural`, `rightProjP_universal`, `leftInjP_universal` | CPL/CDT/UniversalNat.lean | proved | from Prop 3.4.4 on morphisms (`rightFunctor_eq`, `leftFunctor_eq`); a structure alone does not make `ξαᵢ` natural |
| 3.3.1 | `CPL.CDT.Library.one_isTerminal`, `zero_isInitial` | CPL/CDT/LibrarySem.lean | proved | Mathlib `IsTerminal`, `IsInitial` |
| 3.3.2 | `CPL.CDT.Library.prod_isLimit`, `coprod_isColimit`; in a model of the whole library `prod_isLimit_seq`, `coprod_isColimit_seq` | CPL/CDT/LibrarySem.lean | proved | Mathlib `BinaryFan`/`BinaryCofan` limits |
| 3.3.3 | `CPL.DeclSem.rightAtOfC` for `CDT.Library.exp` | CPL/CDT/SemanticsInitial.lean | proved | the exponential property is Prop 3.4.4 itself: `⟨ξexp(A, B), ξeval⟩` is final in `DAlg(ξprod(·, A), B)` |
| 3.3.4 (`nat`) | `CPL.NNO` | CPL/CDT/NNO.lean | proved | the universal property of the declaration, in a category with chosen finite products |
| Def 3.3.1 | `CPL.NNO.IsRec`, `CPL.NNO.IsPrimRec`, `IsPrimRec.of_isRec` | CPL/CDT/NNO.lean | proved | rule 8 uses the unique solution `primRec`; see D12 |
| Prop 3.3.2 | `CPL.NNO.primRec_existsUnique`, `primRec`, `primRec_isRec` | CPL/CDT/NNO.lean | proved | in a Mathlib CCC; also uniqueness; codomain generalized to any `Y` |
| 3.3.4 (`add`) | `CPL.NNO.add`, `add_zero`, `add_succ`, `isPrimRec_add` | CPL/CDT/NNO.lean | proved | defined by rule 8, not by the paper's `eval`-formula |
| 3.3.5 (`list`) | `CPL.ListObj`, `ListObj.map` | CPL/CDT/ListAdjoint.lean | proved | `list(f) = prl(nil, cons ∘ prod(f, I))` |
| Prop 3.3.8 | `CPL.LAdjList`, `LAdjList.isInitial`, `LAdjList.eq_toUnit_nil` | CPL/CDT/ListAdjoint.lean | proved | the paper's proof has a gap; see D12 |
| Prop 3.3.9 | `CPL.RAdjList`, `RAdjList.isoInitial`, `RAdjList.iso` | CPL/CDT/ListAdjoint.lean | proved | given an initial object and `radjlist(0)` |
| 3.3 (a model as a CCC) | `CPL.Examples.LibraryCCC.cartesian`, `nno`, `listObj`, `closed`, `exp_universalC`, `primRec_existsUnique` | CPL/Examples/LibraryCCC.lean | proved | every model of Fig 3.1 gives a cartesian monoidal closed structure with an NNO and list objects, so the results stated with `CPL.NNO`, `CPL.ListObj` apply to it |
| 3.3 in sets (`1`, `0`, `prod`, `coprod`, `nat`) | `CPL.Examples.SetModel.oneEquiv`, `zero_isEmpty`, `prodEquiv`, `coprodEquiv`, `natEquiv` (`natEquiv_zero`, `natEquiv_succ`) | CPL/Examples/SetModel.lean | proved | in every model of Fig 3.1 in `Type u`; `nat` by the universal property of an initial dialgebra (`DomainEq.leftIsoOfUniversal`) |
| Prop 3.3.3 | `CPL.Examples.SetModel.inflistEquiv`, `inflistEquiv_head`, `inflistEquiv_tail`, `stream_universal` | CPL/Examples/SetModel.lean | proved | in every model of Fig 3.1 in `Type u`; sequences `ℕ → A` are a terminal dialgebra (`DomainEq.rightIsoOfUniversal`) |
| 3.3.3 in sets (`exp`) | `CPL.Examples.SetModel.expEquiv`, `expEquiv_eval`, `expAlgSet_isTerminal` | CPL/Examples/SetModelExp.lean | proved | `⟨A → B, application⟩` is terminal in `DAlg(ξprod(·, A), B)` |
| Prop 3.3.5 | `CPL.Examples.SetModel.conatEquiv`, `conatEquiv_of_pred_inl`, `conatEquiv_of_pred_inr`, `enat_universal` | CPL/Examples/SetModelConat.lean | proved | in every model of Fig 3.1 in `Type u`, as `ℕ∞`; `copr(f)(x)` by `Nat.find` |
| 3.3.6 (remark after `conat`, pdf page 72) | `CPL.Conat`, `CPL.NNO.pred`, `NNO.toConat`, `NNO.toConat_mono`, `NNO.mono_of_pred` | CPL/CDT/Conat.lean | proved | open question in the thesis: `copr(pr(in1, in2 ∘ case(zero, succ))) : nat → conat` is a monomorphism in every cartesian closed category with binary coproducts, `nat` and `conat`; proof by truncation (`NNO.truncExp`, `NNO.min_comm`), see `docs/nat-conat-mono.md` |
| 3.3.6 (remark after `conat`, pdf page 72), in the models of Fig 3.1 | `CPL.Examples.LibraryConat.conatObj`, `sumIso`, `toConatC`, `toConatC_mono`, `mono_of_coprC`, `toConatC_eq`, `free_toConatC_mono` | CPL/Examples/LibraryConat.lean | proved | every model of the standard declarations has binary coproducts and a co-natural number object, and its `copr(pr(in1, in2 ∘ case(zero, succ)))`, built from the model's own `coprod`, is a monomorphism; in particular in the free model (Prop 2.6.8). The identification with the class of the CPL expression in the free model is not formalized (`PLAN.md` §8) |
| 3.3.5 in sets (`list`) | `CPL.Examples.SetModel.listEquiv`, `listEquiv_nil`, `listEquiv_cons`, `list_universal_set` | CPL/Examples/SetModelList.lean | proved | structural recursion |
| Thm 3.5.2 (proof: dialgebras as algebras) | `CPL.Dialgebra.algebraEquiv`, `toAlgebra`, `ofAlgebra`, `toAlgebra_comm_iff` | CPL/CDT/ExistenceAdj.lean | proved | for `H ⊣ G₀`, `DAlg(F₀, G₀) ≌ Alg(H ∘ F₀)`; `toAlgebra_comm_iff` is the step from diagram (∗) to (∗∗) |
| Thm 3.5.2 (without ω-chains) | `CPL.leftAtOfInitial`, `CPL.LeftAt.isInitial_toAlgebra` | CPL/CDT/ExistenceAdj.lean | proved | an initial `H_A ∘ F_A`-algebra gives `Left[F, G](A)`, and conversely; the ω-colimit part is Prop 3.5.1 below; their combination is step 3g-3 (`PLAN.md`) |
| Prop 3.5.1 | `CPL.Adamek.initialChain`, `Adamek.algebra`, `Adamek.algebra_isInitial`; `Adamek.initialAlgebra`, `initialAlgebra_isInitial` | CPL/Category/Adamek.lean | proved | Adámek's theorem; assumes an initial object (D21). `algebra_isInitial` takes a colimit cocone `c` of the chain and a proof that `T` maps it to a colimit; `initialAlgebra` uses `HasColimit`/`PreservesColimit` instances |
| Prop 3.5.1, footnote 10 | `CPL.Transfinite.InitialChain`, `InitialChain.isInitial_algebra`, `compat_exists`, `compat_unique`; `CPL.Transfinite.initialChain`, `succStruct`, `isInitial_of_converges`; `Transfinite.createsColimit` | CPL/Category/Transfinite.lean | proved | ordinals replaced by a well-ordered type `J`; the chain is a functor `J ⥤ Coalgebra T`; convergence at `j` means the coalgebra structure of the `j`th stage is an isomorphism. When the chain converges is not formalized (D21) |
| Thm 3.5.5 (dual of Prop 3.5.1) | `CPL.Adamek.terminalChain`, `Adamek.coalgebra`, `Adamek.coalgebra_isTerminal`; `Adamek.terminalCoalgebra`, `terminalCoalgebra_isTerminal` | CPL/Category/Adamek.lean | proved | the limit of `1 ← T(1) ← T²(1) ← ⋯` is a final coalgebra; assumes a terminal object (D21) |
| Thm 3.5.5 (without ω-chains) | `CPL.Dialgebra.coalgebraEquiv`, `CPL.rightAtOfTerminal`, `CPL.RightAt.isTerminal_toCoalgebra` | CPL/CDT/ExistenceAdj.lean | proved | `T_A = K_A ∘ G_A`, not the paper's `K_A ∘ F_A` (D21); variances of D10 |
| Ex 3.5.3 | `CPL.fstAdjunction`, `CPL.leftAtOfInitial_fst` | CPL/CDT/ExistenceAdj.lean | proved | `G` the projection: `Left[F, G](A)` from an initial `F_A`-algebra |
| Thm 3.5.2 | `CPL.leftAtOfColimit`, `leftAtOfColimit_obj`, `CPL.preservesColimitsOfShape_leftT`, `CPL.leftAt`, `leftFunctor_leftAt_obj` | CPL/CDT/Existence.lean | proved | assumes an initial object (D21); `Left[F, G](A) = colim_n (H_A ∘ F_A)ⁿ(0)` holds by `rfl` |
| Thm 3.5.5 | `CPL.rightAtOfLimit`, `rightAtOfLimit_obj`, `CPL.preservesLimitsOfShape_rightT`, `CPL.rightAt`, `rightFunctor_rightAt_obj` | CPL/CDT/Existence.lean | proved | assumes a terminal object; `Right[F, G](A) = lim_n (K_A ∘ G_A)ⁿ(1)`, not `K_A ∘ F_A` (D21) |
| Ex 3.5.4 | `CPL.coprodFunctor`, `CPL.diagG`, `CPL.coprodAdjunction`, `CPL.leftAtOfInitial_diag` | CPL/CDT/ExistenceAdj.lean | proved | the binary coproduct is left adjoint to the diagonal; `T_A(B) = F'_A(B) + F''_A(B)`. For `nat` (`T(B) = 1 + B`) compare Thm 4.4.1 (`CPL.DeclSem.left_isInitial`) |
| Ex 3.5.6 | `CPL.dynF`, `CPL.dynG`, `CPL.dynK`, `CPL.dynAdjunction`, `CPL.dynT_obj`, `CPL.RightAt.isTerminal_dyn`, `CPL.rightAtOfTerminal_dyn` | CPL/CDT/Existence.lean | proved (abstract part) | in a cartesian closed category, `dyn'(I, O)` is a final coalgebra of `exp(I, ·) × O`, and conversely; parameters in `Cᵒᵖ × C`, product `I ⊗ A` (D21). `dyn'(I, O) ≅ exp(list(I), O)`: next row |
| Ex 3.5.6 (`dyn'(I, O) ≅ exp(list(I), O)`) | `CPL.DynList.coalg`, `CPL.DynList.isTerminal`, `CPL.rightAtDynList`, `CPL.RightAt.isoDynList` | CPL/CDT/DynList.lean | proved | in a cartesian closed category with list objects (`CPL.ListObj`); `exp(list(I), O)` is shown final directly from the universal property of `list(I)`, not by the paper's limit `exp(1 + I + I² + ⋯, O)` (D21) |
| Def 4.1.5 | `CPL.FExp.Productive`, `CPL.Decl.ProductiveIn`, `CPL.Decl.extProductive`, `CPL.DeclSeq.productive` | CPL/Prog/Computable.lean | proved | productivity of functor symbols is a Boolean predicate extended along the declaration sequence; decidable; the form (P) requires every `Eᵢ` to be `P` (D16) |
| 4.1 (after Prop 4.1.4) | `CPL.Decl.Unconditioned` | CPL/Prog/Computable.lean | proved | also the dual for left objects (footnote 1) |
| Def 4.1.6 | `CPL.Decl.Computable`, `CPL.DeclSeq.Computable` | CPL/Prog/Computable.lean | proved | (RC) and (LC) |
| 4.1 (examples after Def 4.1.5, 4.1.6) | `CPL.Examples.Computable.library_computable`, `prod_productive`, `exp_not_productive`, `example₁_productive`, `ladjlist_not_computable`, `radjlist_not_computable` | CPL/Examples/Computable.lean | proved | by `decide` |
| 4.1 (symbols of a declaration sequence) | `CPL.DeclSeq.Entry`, `DeclSeq.entry`, `classify`, `classifyNT`, `classifyFac`, `entry_sym_injective`, `entry_nt_injective`, `entry_fac_injective` | CPL/Prog/Entry.lean | proved | not numbered; which declaration introduced a symbol |
| Def 4.1.1 | `CPL.AExp.IsElement` | CPL/Prog/Element.lean | proved | the terminal object `T` is a parameter; see D13 |
| Def 4.1.3 | `CPL.DeclSeq.Canonical`, `DeclSeq.IsCanonicalElement`, `IsLeftNT`, `IsRightFac` | CPL/Prog/Element.lean | proved | right-nested compositions ending in `I` |
| Ex 4.1.2 | `CPL.Examples.Element.succZero_canonical`, `fstPair_element`, `fstPair_not_canonical` | CPL/Examples/Element.lean | proved | `succ ∘ zero` is canonical, `pi1 ∘ pair(zero, zero)` is an element but not canonical |
| Prop 4.3.4 | `CPL.DeclSeq.canonical_right`, `canonical_left` | CPL/Prog/Element.lean | proved | with the case `c = I`; needs (LC) for the left objects only; see D13 |
| Def 4.1.7 | `CPL.DeclSeq.Red`, `CPL.DeclSeq.Dest` | CPL/Prog/Reduction.lean | proved | mutually inductive; with the extra rule FN for functor applications (`Entry.fnExpand`) and unique choices in R-NAT-F; see D14; the first premise of R-NAT-F is the reduction of `α_{P,j}` (D16) |
| Def 4.1.7 (determinism) | `CPL.DeclSeq.Red.det`, `CPL.DeclSeq.Dest.det` | CPL/Prog/ReductionDet.lean | proved | not stated in the paper |
| 4.2 (rules R-NAT'pi1, R-NAT'eval, L-FACT) | `CPL.Examples.Reduction.fstPair_red`, `prSuccZero_red`, `evalPair_red` | CPL/Examples/Reduction.lean | proved | derivations in the library of Fig 3.1 |
| Def 3.4.1 (equations of an entry, in the free category) | `CPL.DeclSeq.entry_declEqs_mem_theory`, `leq_rel`, `req_rel`, `rceq_rel`, `feq_eqv` | CPL/Prog/EntryTheory.lean, CPL/Prog/EntryEq.lean | proved | the instances used by the reduction rules, in the form of their right-hand sides |
| Prop 4.1.4 (REQC) | `CPL.DeclSeq.reqc_eqv` | CPL/Prog/REQC.lean | proved | in the free category of the sequence, for a right object whose `E'ᵢ` do not mention it |
| Thm 4.3.1 | `CPL.DeclSeq.Red.sound`, `CPL.DeclSeq.Dest.sound`, `CPL.DeclSeq.Red.den_eq` | CPL/Prog/Soundness.lean | proved | `e ∘ c ≡ c'` in the free category, hence `=` in every model; for computable sequences; see D15 |
| 4.2 + Thm 4.3.1 | `CPL.Examples.Reduction.fstPair_sound` | CPL/Examples/Reduction.lean | proved | `pi1 ∘ pair(zero, zero) ≡ zero` |
| Def 4.3.5 | `CPL.SetFix.lfp`, `SetFix.gfp`, `CPL.Decl.newInterp`, `CPL.DeclSeq.interpFrom`, `DeclSeq.RedSys.symI`, `RedSys.sem`, `RedSys.symI_left`, `RedSys.symI_right` | CPL/Prog/Interp.lean | proved | `F̃` as least/greatest fixed points of arbitrary maps on sets, defined along the sequence; for a right object, `Ẽ_{R,j}({c}, C⃗)` in place of the paper's two forms (D16). Defined for a reduction system `R : ds.RedSys`; LAZY is `ds.lazy` |
| Def 4.3.5 (well-definedness: monotonicity) | `CPL.DeclSeq.RedSys.monoAt`, `RedSys.sem_varRel` | CPL/Prog/NormEntry.lean, CPL/Prog/NormExp.lean | proved | `VarRel` gives `⊆`, `⊇`, `=` by variance |
| Def 4.3.6 | `CPL.DeclSeq.RedSys.Omega`, `RedSys.omega_subst` | CPL/Prog/Interp.lean | proved | `Ω_K = K̃` for closed `K` |
| Def 4.3.7 | `CPL.DeclSeq.RedSys.Calc` | CPL/Prog/NormBasic.lean | proved | definition |
| Prop 4.3.9 | `CPL.DeclSeq.RedSys.functAt_left`, `DeclSeq.functAt_right`, `RedSys.mapE_calc` | CPL/Prog/NormEntry.lean, CPL/Prog/NormExp.lean | proved | by (co)induction on the fixed points instead of on `β` |
| Lemma 4.3.10, 4.3.11 | `CPL.DeclSeq.RedSys.Calc.id`, `Calc.comp` | CPL/Prog/NormBasic.lean | proved | |
| Lemma 4.3.12 | `CPL.DeclSeq.RedSys.calc_nt_left` | CPL/Prog/Normalization.lean | proved | |
| Lemma 4.3.13 | `CPL.DeclSeq.RedSys.calc_nt_right`, `RedSys.sem_decomp`, `RedSys.decompAt` | CPL/Prog/Normalization.lean, CPL/Prog/NormExp.lean, CPL/Prog/NormProd.lean | proved | for every domain productive in `R` (D16) |
| Lemma 4.3.14 | `CPL.DeclSeq.RedSys.calc_fac_left` | CPL/Prog/Normalization.lean | proved | |
| Lemma 4.3.15 | `CPL.DeclSeq.calc_fac_right`, `DeclSeq.RedSys.destGood`, `DeclSeq.destAt` | CPL/Prog/Normalization.lean, CPL/Prog/NormExp.lean, CPL/Prog/NormProd.lean | proved | for every domain productive in `R` (D16) |
| Thm 4.3.16 | `CPL.DeclSeq.calc_of_hasType`, `DeclSeq.RedSys.calc_of_hasType_of` | CPL/Prog/Normalization.lean | proved | by induction on the typing; uses `DeclSeq.goodAt` (induction on the order of the declarations, `RedSys.goodAt_of`, CPL/Prog/NormGood.lean) |
| Cor 4.3.17 | `CPL.DeclSeq.canonical_mem_omega` | CPL/Prog/Normalization.lean | proved | needs `T` terminal (`DeclSeq.IsTerminal`) |
| Thm 4.3.2 | `CPL.DeclSeq.normalization` | CPL/Prog/Normalization.lean | proved | for computable sequences with `T` a right object without natural transformations; see D16 |
| Cor 4.3.3 | `CPL.DeclSeq.exists_canonical` | CPL/Prog/Normalization.lean | proved | `≡` in the free category of the sequence |
| 4.3 (Fig 3.1) | `CPL.Examples.Normalization.library_normalization`, `library_exists_canonical`, `one_terminal` | CPL/Examples/Normalization.lean | proved | |
| Thm 4.4.1 | `CPL.DeclSem.left_isInitial`, `left_isIso`, `leftIso`, `left_unique` | CPL/Prog/DomainEq.lean | proved | in a structure satisfying the equations of the declaration, in a category with `m`-ary coproducts: an initial algebra of `X ↦ ∐ⱼ Eⱼ(X, A⃗)` (Mathlib's `Endofunctor.Algebra`); the isomorphism by Lambek's lemma |
| Thm 4.4.2 | `CPL.DeclSem.right_isTerminal`, `right_isIso`, `rightIso`, `right_unique` | CPL/Prog/DomainEq.lean | proved | dual, for a right object with every `Eⱼ = R`, in a category with `m`-ary products |
| Thm 4.4.3 | `CPL.DeclSeq.sym_splits`, `DeclSeq.productive_splits`, `FExp.splits_of_productive`, `DeclSem.splits_newSym` | CPL/Prog/ProductiveIso.lean | proved | on objects, in a model with finite products; see D17 |
| 4.4 (Fig 3.1) | `CPL.Examples.DomainEq.nat_isInitial`, `nat_isIso`, `inflist_isIso`, `conat_isTerminal`, `example₁_splits` | CPL/Examples/DomainEq.lean | proved | |
| Def 4.5.1 | `CPL.DeclSeq.IsUncond`, `DeclSeq.UCan` | CPL/Prog/Full.lean | defined | `ψC(…)` is written `ψC(…) ∘ I`; see D18 |
| Def 4.5.2 | `CPL.DeclSeq.FRed`, `DeclSeq.FDest` | CPL/Prog/Full.lean | defined | FN added, the destructuring of FULL-R-NAT as `FDest`; see D18 |
| 4.5 (well-definedness of FULL) | `CPL.DeclSeq.FRed.sound`, `FRed.ucan` | CPL/Prog/FullSound.lean, CPL/Prog/Full.lean | proved | reuses the cases of Thm 4.3.1 |
| Prop 4.5.3 | `CPL.DeclSeq.FRed.lazy` | CPL/Prog/FullSound.lean | proved | also `c' ≡ p'`; uses Thm 4.3.2, so `T` is terminal |
| 4.5 (determinism of FULL) | `CPL.DeclSeq.FRed.det`, `FDest.det` | CPL/Prog/FullDet.lean | proved | not in the paper |
| Def 4.3.5–4.3.7 for FULL | `CPL.DeclSeq.full` (`ds.full.symI`, `ds.full.sem`, `ds.full.Omega`, `ds.full.Calc`) | CPL/Prog/FNormBasic.lean | defined | FULL and unconditioned canonical elements as a reduction system; see D19 |
| Prop 4.3.9, Lemmas 4.3.10–4.3.15, Thm 4.3.16 for FULL | `CPL.DeclSeq.ffunctAt_right`, `fdestAt`, `fcalc_fac_right`, `fcalc_of_hasType` | CPL/Prog/FNormEntry.lean, CPL/Prog/FNormProd.lean, CPL/Prog/FNormalization.lean | proved | the rest is the generic part (`DeclSeq.RedSys`); new cases for unconditioned right objects (`ffunctAt_right_u`, `fcalc_fac_right_u`) |
| Thm 4.5.4 | `CPL.DeclSeq.full_normalization`, `exists_ucan`, `ucan_mem_fomega` | CPL/Prog/FNormalization.lean | proved | Tait's method; see D19 |
| 5.1 (evaluator) | `CPL.DeclSeq.eval`, `DeclSeq.evaluator`, `DeclSeq.Evaluator.step`, `DeclSeq.eval_sound` | CPL/Prog/Eval.lean | proved (soundness) | the paper describes the implementation; here an evaluator with fuel for the rules of Def 4.1.7, whose results are reductions. Examples in CPL/Examples/Eval.lean, printed with `CPL.DeclSeq.Names` (CPL/Prog/Show.lean) |
| 4.5 (examples) | `CPL.Examples.Full.pairSuccZero_not_ucan`, `pairSucc_full`, `fstPair_full`, `evalPair_full`, `library_full_normalization` | CPL/Examples/Full.lean | proved | |
