module

public import CPL.Prog.Element
public import CPL.CSL.MapExp

/-!
# The reduction rules of CPL (Hagino, Def 4.1.7)

Two relations, defined together over the ground expressions of the final signature `S'` of a
sequence of declarations:

* `ds.Red T e c c'`, Hagino's `⟨e, c⟩ ⇒ c'`: the expression `e` applied to the canonical element
  `c` gives the canonical element `c'`;
* `ds.Dest T i c E Ks es c''`, Hagino's `⟨c, E, R⟩ ⇝ ⟨ψR[Ks](e⃗), c''⟩`, for the right object `R`
  of the `i`-th declaration: `c = E[ψR[Ks](e⃗)/R] ∘ c''`. `E` has one variable, which stands for
  `R`; its other objects are already substituted.

`T` is the terminal object, the domain of every element (see `AExp.IsElement`). The rule R-NAT-F
builds the canonical element `ψP(…) ∘ I[T]`, which needs it.

The rules are stated for the symbols of the entries of the sequence (`DeclSeq.entry`), and the
objects of a declaration are read off the declared factorizer: `S'.facPremDom (entry i).fac j` and
`S'.facPremCod (entry i).fac j` are `E_j` and `E_j'` in the variables `X, X₁, …, Xₙ`, where `X` is
the variable that stands for the declared object.

Departures from the paper (`docs/deviations.md` D14):
* The rule FN reduces a functor application `F(e⃗)` by expanding it with `LFEQ`/`RFEQ`
  (`Entry.fnExpand`). The paper assumes that elements contain no functors, but the rules L-FACT
  and R-NAT produce `E[ψ(e⃗)/L]`, which does.
* In R-NAT-F, the paper's side conditions `R ∈ Eᵢ` and `Yᵢ ∈ E'_{P,j}` choose `i` and `j`; we add
  that the choices are unique (which holds when `E` is productive in `R`) and that `E_{P,j}` is
  `P`, so that `Dest` is deterministic without assumptions.
* In R-NAT-F, the premise `⟨êⱼ, c⟩ ⇒ c'` is replaced by `⟨E'_{P,j}[ψP(ê⃗)/P] ∘ êⱼ, c⟩ ⇒ c'`, the
  premise of R-NAT for `⟨α_{P,j}, ψP(ê⃗) ∘ c⟩` (`docs/deviations.md` D16). The two agree up to the
  identity `E'_{P,j}[ψP(ê⃗)/P] = E'_{P,j}[I⃗]`, since `P` does not occur in `E'_{P,j}`; the
  normalization proof (Thm 4.3.2) needs the reduction of `α_{P,j}` itself.
-/

@[expose] public section

namespace CPL

open AExp

namespace DeclSeq.Entry

variable {S' : CSig} (e : Entry S')

/-- `F[x/X]` with identities on the parameters: `F` has the variables `X, X₁, …, Xₙ`, and
`x : K → K'` replaces `X`. The objects `K, P₁, …, Pₙ` are put in the arguments of fixed variance,
where `X` does not occur for a valid declaration. -/
def mapSelf {n : ℕ} (F : FExp S'.Γ (n + 1)) (K : FExp S'.Γ 0) (Ps : Fin n → FExp S'.Γ 0)
    (x : GExp S') : GExp S' :=
  F.mapE (Fin.cons K Ps) (Fin.cons x fun p => .id (Ps p))

/-- The premise `eⱼ ∘ E_{L,j}[ψL[Ks](e⃗)/L]` of L-FACT. -/
def lfactArg (Ks : Fin (e.D.n + 1) → FExp S'.Γ 0) (es : Fin e.D.m → GExp S') (j : Fin e.D.m) :
    GExp S' :=
  .comp (es j)
    (mapSelf (S'.facPremDom e.fac j) (.app e.sym fun p => Ks p.succ) (fun p => Ks p.succ)
      (.fac e.fac Ks es))

/-- `E_{R,j}[R/X, K₁/X₁, …, Kₙ/Xₙ]`, with its one variable for `R`: the functorial expression
of R-NAT for `α_{R,j}[K⃗]`. -/
def rnatDom (j : Fin e.D.m) (Ks : Fin e.D.n → FExp S'.Γ 0) : FExp S'.Γ 1 :=
  (S'.facPremDom e.fac j).subst (Fin.cons (.var 0) fun p => (Ks p).subst Fin.elim0)

/-- The premise `E'_{R,j}[ψR[Ks](e⃗)/R] ∘ eⱼ` of R-NAT. -/
def rnatArg (j : Fin e.D.m) (Ks : Fin (e.D.n + 1) → FExp S'.Γ 0) (es : Fin e.D.m → GExp S') :
    GExp S' :=
  .comp (mapSelf (S'.facPremCod e.fac j) (Ks 0) (fun p => Ks p.succ) (.fac e.fac Ks es)) (es j)

/-- The arguments `ê₁ ∘ E_{P,1}[c/P], …, c'', …, êₘ ∘ E_{P,m}[c/P]` of the factorizer built by
R-NAT-F, with `c''` at `j`. -/
def natfArgs (T : FExp S'.Γ 0) (Ks : Fin (e.D.n + 1) → FExp S'.Γ 0) (es : Fin e.D.m → GExp S')
    (c : GExp S') (j : Fin e.D.m) (c'' : GExp S') : Fin e.D.m → GExp S' :=
  Function.update
    (fun k => .comp (es k) (mapSelf (S'.facPremDom e.fac k) T (fun p => Ks p.succ) c)) j c''

/-! ### Expanding functor applications (`LFEQ`, `RFEQ`) -/

/-- The domain `Aⱼ` of the `j`-th argument of `F(e⃗)` (its codomain when `F` is contravariant
in it). -/
def fnObjA (es : Fin e.D.n → GExp S') (p : Fin e.D.n) : FExp S'.Γ 0 :=
  (e.D.extVar p).src ((es p).type (Ctx.empty S' 0)).1 ((es p).type (Ctx.empty S' 0)).2

/-- The codomain `Bⱼ` of the `j`-th argument of `F(e⃗)`; it is `Aⱼ` when `F` has fixed variance
in it. -/
def fnObjB (es : Fin e.D.n → GExp S') (p : Fin e.D.n) : FExp S'.Γ 0 :=
  if e.D.extVar p = .fixed then e.fnObjA es p
  else (e.D.extVar p).tgt ((es p).type (Ctx.empty S' 0)).1 ((es p).type (Ctx.empty S' 0)).2

/-- The arguments `h⃗` of `LFEQ`/`RFEQ`: `eⱼ`, or `I[Aⱼ]` when `F` has fixed variance in it. -/
def fnArg (es : Fin e.D.n → GExp S') (p : Fin e.D.n) : GExp S' :=
  if e.D.extVar p = .fixed then .id (e.fnObjA es p) else es p

/-- The parameters at which `ψ` and `α` are taken: `B⃗` for a left object, `A⃗` for a right one. -/
def fnParams (es : Fin e.D.n → GExp S') : Fin e.D.n → FExp S'.Γ 0 :=
  match e.D.side with
  | .left => e.fnObjB es
  | .right => e.fnObjA es

/-- `L(B⃗)` (resp. `R(A⃗)`). -/
def fnObjX (es : Fin e.D.n → GExp S') : FExp S'.Γ 0 := .app e.sym (e.fnParams es)

/-- `F[I/L, h⃗/X⃗]` (Hagino's footnote 9). -/
def fnMap (es : Fin e.D.n → GExp S') (F : FExp S'.Γ (e.D.n + 1)) : GExp S' :=
  F.mapE (Fin.cons (e.fnObjX es) (e.fnObjA es)) (Fin.cons (.id (e.fnObjX es)) (e.fnArg es))

/-- The objects `L(B⃗), A⃗` (resp. `R(A⃗), B⃗`) at which `ψ` is taken. -/
def fnFacObjs (es : Fin e.D.n → GExp S') : Fin (e.D.n + 1) → FExp S'.Γ 0 :=
  Fin.cons (e.fnObjX es)
    (match e.D.side with
     | .left => e.fnObjA es
     | .right => e.fnObjB es)

/-- The right-hand side of `LFEQ` (resp. `RFEQ`) at `h⃗ = e⃗`:
`ψ(E₁'[I/L, e⃗/X⃗] ∘ α₁ ∘ E₁[I/L, e⃗/X⃗], …)`. -/
def fnExpand (es : Fin e.D.n → GExp S') : GExp S' :=
  .fac e.fac (e.fnFacObjs es) fun j =>
    .comp (e.fnMap es (S'.facPremCod e.fac j))
      (.comp (.nt (e.nt j) (e.fnParams es)) (e.fnMap es (S'.facPremDom e.fac j)))

end DeclSeq.Entry

namespace DeclSeq

variable {S S' : CSig} (ds : DeclSeq S S') (T : FExp S'.Γ 0)

mutual

/-- Hagino, Def 4.1.7: `⟨e, c⟩ ⇒ c'`, the expression `e` applied to `c` gives `c'`. -/
inductive Red : GExp S' → GExp S' → GExp S' → Prop
  /-- IDENT: `⟨I, c⟩ ⇒ c`. -/
  | ident (K : FExp S'.Γ 0) (c : GExp S') : Red (.id K) c c
  /-- COMP: from `⟨e₂, c⟩ ⇒ c''` and `⟨e₁, c''⟩ ⇒ c'`, `⟨e₁ ∘ e₂, c⟩ ⇒ c'`. -/
  | comp {e₁ e₂ c c'' c' : GExp S'} : Red e₂ c c'' → Red e₁ c'' c' → Red (.comp e₁ e₂) c c'
  /-- L-NAT: `⟨α_{L,j}, c⟩ ⇒ α_{L,j} ∘ c`. -/
  | lnat {i : Fin ds.length} (hl : (ds.entry i).D.side = .left) (j : Fin (ds.entry i).D.m)
      (Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0) (c : GExp S') :
      Red (.nt ((ds.entry i).nt j) Ks) c (.comp (.nt ((ds.entry i).nt j) Ks) c)
  /-- R-FACT: `⟨ψR(e⃗), c⟩ ⇒ ψR(e⃗) ∘ c`. -/
  | rfact {i : Fin ds.length} (hr : (ds.entry i).D.side = .right)
      (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0) (es : Fin (ds.entry i).D.m → GExp S')
      (c : GExp S') :
      Red (.fac (ds.entry i).fac Ks es) c (.comp (.fac (ds.entry i).fac Ks es) c)
  /-- L-FACT: from `⟨eⱼ ∘ E_{L,j}[ψL(e⃗)/L], c⟩ ⇒ c'`, `⟨ψL(e⃗), α_{L,j} ∘ c⟩ ⇒ c'`. -/
  | lfact {i : Fin ds.length} (hl : (ds.entry i).D.side = .left)
      {Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {es : Fin (ds.entry i).D.m → GExp S'}
      {j : Fin (ds.entry i).D.m} {Ks' : Fin (ds.entry i).D.n → FExp S'.Γ 0} {c c' : GExp S'} :
      Red ((ds.entry i).lfactArg Ks es j) c c' →
      Red (.fac (ds.entry i).fac Ks es) (.comp (.nt ((ds.entry i).nt j) Ks') c) c'
  /-- R-NAT: from `⟨c, E_{R,j}, R⟩ ⇝ ⟨ψR(e⃗), c''⟩` and `⟨E'_{R,j}[ψR(e⃗)/R] ∘ eⱼ, c''⟩ ⇒ c'`,
  `⟨α_{R,j}, c⟩ ⇒ c'`. -/
  | rnat {i : Fin ds.length} (hr : (ds.entry i).D.side = .right) {j : Fin (ds.entry i).D.m}
      {Ks : Fin (ds.entry i).D.n → FExp S'.Γ 0} {c : GExp S'}
      {KsR : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0} {esR : Fin (ds.entry i).D.m → GExp S'}
      {c'' c' : GExp S'} :
      Dest i c ((ds.entry i).rnatDom j Ks) KsR esR c'' →
      Red ((ds.entry i).rnatArg j KsR esR) c'' c' →
      Red (.nt ((ds.entry i).nt j) Ks) c c'
  /-- FN (not in the paper): from `⟨ψ(…), c⟩ ⇒ c'` for the right-hand side of `LFEQ`/`RFEQ`,
  `⟨F(e⃗), c⟩ ⇒ c'`. -/
  | fn {i : Fin ds.length} {es : Fin (ds.entry i).D.n → GExp S'} {c c' : GExp S'} :
      Red ((ds.entry i).fnExpand es) c c' → Red (.fn (ds.entry i).sym es) c c'

/-- Hagino, Def 4.1.7: `⟨c, E, R⟩ ⇝ ⟨ψR[Ks](e⃗), c''⟩` for the right object `R` of the `i`-th
declaration. -/
inductive Dest : (i : Fin ds.length) → GExp S' → FExp S'.Γ 1 →
    (Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0) → (Fin (ds.entry i).D.m → GExp S') → GExp S' →
    Prop
  /-- R-NAT-V: `⟨ψR(e⃗) ∘ c'', R, R⟩ ⇝ ⟨ψR(e⃗), c''⟩`. -/
  | var (i : Fin ds.length) (Ks : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0)
      (es : Fin (ds.entry i).D.m → GExp S') (c : GExp S') :
      Dest i (.comp (.fac (ds.entry i).fac Ks es) c) (.var 0) Ks es c
  /-- R-NAT-F: for `P` productive in `Y_q`, with `R` in `E_q` only and `Y_q` in `E'_{P,j}` only,
  from `⟨E'_{P,j}[ψP(ê⃗)/P] ∘ êⱼ, c⟩ ⇒ c'` and `⟨c', E'_{P,j}[E⃗/Y⃗], R⟩ ⇝ ⟨ψR(e⃗), c''⟩`,
  `⟨ψP(ê⃗) ∘ c, P(E⃗), R⟩ ⇝ ⟨ψR(e⃗), ψP(ê₁ ∘ E_{P,1}[c/P], …, c'', …) ∘ I⟩`. -/
  | app {i i' : Fin ds.length} (hr : (ds.entry i').D.side = .right)
      {Es : Fin (ds.entry i').D.n → FExp S'.Γ 1} {q : Fin (ds.entry i').D.n}
      (hq : (Es q).Occurs 0) (hq' : ∀ q', q' ≠ q → ¬ (Es q').Occurs 0)
      {j : Fin (ds.entry i').D.m} (hj : (S'.facPremDom (ds.entry i').fac j).IsVar 0)
      (hjq : (S'.facPremCod (ds.entry i').fac j).Occurs q.succ)
      (hj' : ∀ j', j' ≠ j → ¬ (S'.facPremCod (ds.entry i').fac j').Occurs q.succ)
      {Ksp : Fin ((ds.entry i').D.n + 1) → FExp S'.Γ 0} {ês : Fin (ds.entry i').D.m → GExp S'}
      {c c' : GExp S'} {KsR : Fin ((ds.entry i).D.n + 1) → FExp S'.Γ 0}
      {esR : Fin (ds.entry i).D.m → GExp S'} {c'' : GExp S'} :
      Red ((ds.entry i').rnatArg j Ksp ês) c c' →
      Dest i c' ((S'.facPremCod (ds.entry i').fac j).subst (Fin.cons (.app (ds.entry i').sym Es) Es))
        KsR esR c'' →
      Dest i (.comp (.fac (ds.entry i').fac Ksp ês) c) (.app (ds.entry i').sym Es) KsR esR
        (.comp (.fac (ds.entry i').fac (Fin.cons T fun p => (Es p).subst fun _ => KsR 0)
          ((ds.entry i').natfArgs T Ksp ês c j c'')) (.id T))

end

end DeclSeq

end CPL
