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
- Exponentials are used to define `t` (recursion with a changing parameter) and for the
  uniqueness of `M`. Without exponentials (a distributive category with a parametrized natural
  number object), `t` can still be defined by iterating on the state `(1 + conat) × nat`, but
  the uniqueness argument does not carry over directly. Whether the result holds there is not
  settled here.
- Every morphism used (`t`, `M`) is definable in CPL, so the proof can also be read as a proof
  in the equational theory of CPL (the free model of the declarations).
