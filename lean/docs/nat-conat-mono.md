# `nat → conat` is a monomorphism

Hagino's thesis, §3.3.6 (pdf page 72), after the declaration of `conat`:

> there is a morphism from 'nat' to 'conat' given by
> `copr(pr(in1, in2 ∘ case(zero, succ)))`
> which we expect to be injective, but so far the author has been able neither to prove it
> nor to give a counter example.

This note proves that the morphism is a monomorphism in every category in which CPL's
declarations of §3.3 make sense. The proof is purely equational, so it also holds in the
equational theory of CPL itself (the free model). The Lean proof is in `CPL/CDT/Conat.lean`
(`CPL.NNO.toConat_mono`; the general form `CPL.NNO.mono_of_pred`). Its instance for every model
of the declarations of Figure 3.1 is in `CPL/Examples/LibraryConat.lean`
(`CPL.Examples.LibraryConat.toConatC_mono`), including the free model
(`free_toConatC_mono`). That the class of the CPL expression itself is this morphism in the free
model is not formalized yet (`PLAN.md` §8).

## Setting

`C` is a category with

- finite products and exponentials (cartesian closed). Hence `X × (A + B) ≅ X × A + X × B`.
- binary coproducts `A + B` with `in1`, `in2`, `case(f, g)`;
- a natural number object `nat` with `zero : 1 → nat`, `succ : nat → nat` and
  `pr(f, g)` (Hagino §3.3.4). Since `C` is cartesian closed, recursion with parameters exists
  and is unique (Prop 3.3.2);
- a final coalgebra `conat` of `X ↦ 1 + X`, with `pred : conat → 1 + conat` and
  `copr(f) : A → conat` for `f : A → 1 + A`.

Below, `h(a, b)` abbreviates `h ∘ pair(a, b)`, and equations between morphisms with a
variable `n`, `m` or `c` are equations between morphisms out of a product.

## Step 1: the predecessor of `nat`

Let `p = pr(in1, in2 ∘ case(zero, succ)) : nat → 1 + nat`.

- `case(zero, succ) ∘ p ∘ zero = case(zero, succ) ∘ in1 = zero` and
  `case(zero, succ) ∘ p ∘ succ = case(zero, succ) ∘ in2 ∘ case(zero, succ) ∘ p = succ ∘ (case(zero, succ) ∘ p)`.
  By uniqueness of `pr`, `case(zero, succ) ∘ p = I`.
- Hence `p ∘ zero = in1` and `p ∘ succ = in2 ∘ case(zero, succ) ∘ p = in2`.
- So `p ∘ case(zero, succ)` is `I` on both injections: `p` and `case(zero, succ)` are inverse
  (Lambek's lemma). Consequently two morphisms `nat → Y` agree as soon as they agree after
  `zero` and after `succ`; with a parameter `X`, two morphisms `X × nat → Y` agree as soon as
  they agree after `X × zero` and `X × succ` (use `X × nat ≅ X × 1 + X × nat`, or curry).

## Step 2: the morphism `u`

Let `u = copr(p) : nat → conat`. The defining square `pred ∘ u = (1 + u) ∘ p` and Step 1 give

- `pred ∘ u ∘ zero = in1`,
- `pred ∘ u ∘ succ = in2 ∘ u`.

## Step 3: truncation `t : nat × conat → nat`

Define `t` by primitive recursion on its first argument, the second argument changing at each
step (so the recursion goes through `exp(conat, nat)`):

```
t(0,   c) = 0
t(n+1, c) = case pred(c) of in1 _  ↦ 0
                          | in2 c' ↦ succ(t(n, c'))
```

Categorically: `T = pr(curry(zero ∘ !), step) : nat → exp(conat, nat)`, where `step` sends
`φ` to the morphism `c ↦ case(zero ∘ !, succ ∘ eval(φ, -))(pred c)` (the `case` is taken in
the context `φ`, which uses distributivity, or equivalently is computed in
`exp(exp(conat, nat), nat)`), and `t = eval ∘ prod(T, I)` up to the order of the factors.
In sets, `t(n, c) = min(n, c)`.

Let `M(n, m) = t(n, u(m)) : nat × nat → nat`. Step 2 gives

```
M(0,   m)   = 0
M(n+1, 0)   = 0
M(n+1, m+1) = succ(M(n, m))
```

These equations have at most one solution: by induction on `n` (uniqueness of `pr` into
`exp(nat, nat)`), using Step 1 to split on `m` for `M(n+1, -)`.

**Lemma A.** `M(n, n) = n`.
`D(n) = M(n, n)` satisfies `D(0) = 0` and `D(n+1) = succ(D(n))`, so `D = I` by uniqueness of `pr`.

**Lemma B.** `M(n, m) = M(m, n)`.
`M'(n, m) = M(m, n)` satisfies the three equations:

- `M'(0, m) = M(m, 0) = 0` (split on `m`: `M(0, 0) = 0`, `M(m+1, 0) = 0`);
- `M'(n+1, 0) = M(0, n+1) = 0`;
- `M'(n+1, m+1) = M(m+1, n+1) = succ(M(m, n)) = succ(M'(n, m))`.

By uniqueness, `M' = M`.

## Step 4: `u` is a monomorphism

Let `f, g : A → nat` with `u ∘ f = u ∘ g`. Then

```
f = M(f, f) = t(f, u∘f) = t(f, u∘g) = M(f, g)      (Lemma A)
  = M(g, f) = t(g, u∘f) = t(g, u∘g) = M(g, g) = g   (Lemma B, Lemma A)
```

so `f = g`. ∎

## Remarks

- Finality of `conat` is used only to define `u`; the proof uses `pred ∘ u` and the
  structure of `nat`. It proves more generally: any morphism `v : nat → K` into an object
  with `q : K → 1 + K` satisfying `q ∘ v ∘ zero = in1` and `q ∘ v ∘ succ = in2 ∘ v`
  (for which `t` can be defined with `q` instead of `pred`) is a monomorphism.
  By Step 1, these two equations say that `v` is a coalgebra morphism from `(nat, p)` to
  `(K, q)`. When `conat` exists, this general form is equivalent to the main result: the
  unique coalgebra morphism `w : K → conat` satisfies `w ∘ v = u` by finality, so `v` is a
  monomorphism whenever `u` is, and `u` itself is such a `v`. The general form is stronger
  only in that it does not need `conat` to exist.
- Exponentials are used to define `t` (recursion with a changing parameter) and for the
  uniqueness of `M`. Without exponentials (a distributive category with a parametrized natural
  number object), `t` can still be defined by iterating on the state `(1 + conat) × nat`, but
  the uniqueness argument does not carry over directly. Whether the result holds there is not
  settled here.
- Every morphism used (`t`, `M`) is definable in CPL, so the proof can also be read as a proof
  in the equational theory of CPL (the free model of the declarations).

## Related work

This section records a literature search made in December 2026. It is not exhaustive.
"AMM" is Adámek, Milius and Moss,
[*Initial Algebras and Terminal Coalgebras: The Theory of Fixed Points of Functors*][amm-book]
(Cambridge University Press, 2025). Numbers refer to the published book unless the
September 2019 draft is named.

### Known in other settings

- **Sets and type theory.** In sets, the morphism is the inclusion `ℕ ⊆ ℕ ∪ {∞}`, and it is
  obviously injective. In constructive mathematics and type theory, `ℕ∞` is usually presented
  as monotone binary sequences, and the inclusion of `ℕ` is known to be an embedding (e.g.
  [agda-unimath][unimath]). The [nLab entry on conatural numbers][nlab-conat] notes that this
  inclusion is surjective (together with `∞`) iff LPO holds. These proofs use induction on
  elements and the disjointness of `in1` and `in2`.
- **The canonical morphism `k : μF → νF`.** For an endofunctor `F` with an initial algebra
  `μF` and a final coalgebra `νF`, there is a unique morphism `k : μF → νF` that is both an
  algebra and a coalgebra morphism (AMM Remark 2.5.16, §13.1); `nat → conat` is the case
  `F = 1 + (-)`. Whether `k` is a monomorphism is well studied, always under hypotheses that
  allow iterating on subobjects:
  - **Smooth classes of monomorphisms** (AMM Cor 6.3.6). Let `M` be a smooth class of
    monomorphisms (AMM Def 6.2.2): for every object `A`, chains of `M`-subobjects of `A` have
    joins, given by colimits. The empty chain is included, so there is an initial object `0`
    and every `0 → A` is in `M`; and every `Sub_M(A)` is a set (AMM Remark 6.2.3(4)). If `F`
    preserves `M` and has a final coalgebra, then `k` is a monomorphism. This follows from the
    Initial-Algebra Theorem (AMM Thm 6.3.4, after Trnková, Adámek, Koubek and Reiterman,
    1975): `μF` is an `M`-subobject of every `M`-pre-fixed point. For every set functor `k` is
    a monomorphism (AMM Cor 6.3.10; see also [Barr][barr]).
  - **Well-founded coalgebras** (AMM §8.5, after Taylor's General Recursion Theorem). In a
    complete and well-powered category with smooth monomorphisms, for `F` preserving
    monomorphisms, the well-founded part of every fixed point is the initial algebra (AMM
    Thm 8.5.11); in particular `μF` is the well-founded part of `νF`. See also
    [Adámek, Milius, Moss and Sousa, *Well-Pointed Coalgebras*][amms],
    [Adámek, Milius and Moss, *On Well-Founded and Recursive Coalgebras*][amm-wf] and
    [Trimble's nLab notes][trimble].
  - **Taylor's well-founded coalgebras.** In
    [Taylor, *Well Founded Coalgebras and Recursion*][taylor-wf] (Cor 6.12), if `T` has a final
    coalgebra, its greatest well-founded subcoalgebra is the initial algebra, so again `k` is a
    monomorphism. The hypotheses (Provisional assumption 4.1, Def 4.17, Assumption 4.21) are
    close to AMM's smooth classes: an initial object whose maps out are in the chosen class
    `M` of monomorphisms, directed unions of `M`-subobjects given by colimits, well-poweredness,
    and `T` preserving `M`. In addition they ask for inverse images (pullbacks) of
    monomorphisms, since well-foundedness is defined through cartesian subcoalgebras.
    Well-poweredness and unions are taken relative to a base category `S` that may be an
    elementary topos (Def 4.7, Remark 4.11), so completeness is not needed; whether this
    covers every elementary topos with `T = 1 + (-)` we have not checked.
  - **Subobject classifiers.** In a finitely complete category with a subobject classifier,
    for `F` preserving inverse images, every recursive coalgebra is well-founded (AMM
    Thm 8.7.8, after Taylor). This is about coalgebras in general; it does not state that `k`
    is a monomorphism.
  - **Simple coalgebras** (AMM §9.1, in a cocomplete, well-powered and co-well-powered
    category). For `F` preserving monomorphisms, a coalgebra is simple iff every homomorphism
    out of it is a monomorphism (Observation 9.1.5); when `νF` exists, iff its morphism to `νF`
    is a monomorphism (Remark 9.1.7). In these terms, the general form in Remarks says that
    `(nat, p)` is simple.

  None of these applies to the setting above. A cartesian closed category with binary
  coproducts, a natural number object and a final coalgebra of `1 + (-)` need not have
  colimits of chains of subobjects, let alone ones that are joins; the free model is small,
  hence well-powered, but nothing suggests that it has such colimits. Nor do we know that
  `1 + (-)` preserves monomorphisms there, and the proof does not need it. The coproduct
  injections are monomorphisms, since a cartesian closed category is distributive
  ([Carboni, Lack and Walters][nlab-distrib]), but coproducts need not be disjoint: every
  Heyting algebra (e.g. the three-element chain) is a cartesian closed category with binary
  coproducts, in which the pullback of `a → a ∨ b ← b` is `a ∧ b`, not `⊥` in general. Nor
  does such a category need pullbacks, which Taylor's framework requires; the declarations of
  Hagino's Figure 3.1 provide none.

  Taylor explains why such hypotheses are needed. After Cor 6.12 he writes that the
  existence of a homomorphism from the initial algebra to the final coalgebra follows from
  Lambek's lemma, but

  > this property is self-dual, so the fact that A → F is mono must depend on the assumptions
  > in Section 4.

  The proof in this note fits this observation but uses different asymmetric structure:
  instead of subobjects, unions and well-poweredness it uses exponentials, through which the
  truncation `t` is defined by recursion with a changing parameter (Step 3) and the
  uniqueness of `M` is proved. For `F = 1 + (-)`, then, the structure of a cartesian closed
  category takes the place of the structure of subobjects.

### Checked without finding the result

- **AMM.** The published book: Remark 2.5.16, §§6.2–6.3, 8.5–8.7, the assumptions of §9.1,
  §13.1 and Remark 13.2.12; part of the index (natural number objects appear only briefly on
  p. 24, there is no entry for conatural numbers, and "distributive" occurs only in §12.3 on
  Kleisli categories); the [bibliography][amm-refs], which does not cite Hagino. The 2019 draft:
  chapters 7–9. The general results are the ones listed above.
- **Taylor**, [*Well Founded Coalgebras and Recursion*][taylor-wf] (preprint; AMM reference
  [288] cites the version of April 2021, while the PDF at the link is updated, the version
  read being dated 13 December 2026): Section 4 and Cor 6.12, discussed above.
- **Charity** (Cockett and Fukushima; the sources collected in
  [mietek/charity-lang][charity]): the examples define `nat_2_conat : nat -> conat`, both as a
  fold and as an unfold (the latter has the same shape as Hagino's `copr(pr(…))`), but use it
  only to build constants. No statement that it is injective or monic was found. Charity's
  semantics is moreover in distributive categories, a stronger setting than the one above.
- **Lambek and Scott**, *Introduction to Higher Order Categorical Logic* (1986): judging from
  the [table of contents][ls-toc] and the [index][ls-index], the book covers neither `conat` nor
  (co)algebras of functors.

### Status

The truncation argument is short, so the result may well be folklore. But we have not found
it stated in the setting of this note: any cartesian closed category with binary coproducts,
a natural number object and a final coalgebra of `1 + (-)`, without pullbacks, colimits of
chains, disjointness or preservation of monomorphisms, by a purely equational proof that
therefore also holds in the free model (the equational theory of CPL).

Not yet checked: the body of AMM §9.1 in the published book, the rest of its chapter 13 and
of its index (e.g. `N∞`); the rest of Taylor's preprint.

[unimath]: https://unimath.github.io/agda-unimath/set-theory.inclusion-natural-numbers-increasing-binary-sequences.html
[nlab-conat]: https://ncatlab.org/nlab/show/conatural+numbers
[barr]: https://www.math.mcgill.ca/barr/papers/trmclg.pdf
[amms]: https://lmcs.episciences.org/704
[amm-wf]: https://arxiv.org/abs/1910.09401
[trimble]: https://ncatlab.org/toddtrimble/published/Initial+algebras+and+terminal+coalgebras
[nlab-distrib]: https://ncatlab.org/nlab/show/distributive+category
[taylor-wf]: https://www.paultaylor.eu/ordinals/welfcr.pdf
[charity]: https://github.com/mietek/charity-lang
[ls-toc]: https://assets.cambridge.org/97805213/56534/toc/9780521356534_toc.pdf
[ls-index]: https://assets.cambridge.org/97805213/56534/index/9780521356534_index.pdf
[amm-book]: https://doi.org/10.1017/9781108884112
[amm-refs]: https://www.cambridge.org/core/books/initial-algebras-and-terminal-coalgebras/references/2D6D9A9F3DC5D89619FE6E3CD836295C
