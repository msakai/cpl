module

public import CPL.Prog.SoundnessNatF

/-!
# Well-definedness of the reduction rules (Hagino, Thm 4.3.1)

For a computable sequence of declarations `ds` (Def 4.1.6) starting from the empty signature and a
canonical element `c`:

* if `⟨e, c⟩ ⇒ c'` and `e ∘ c : T → K`, then `c'` is a canonical element of `K` and `e ∘ c ≡ c'`
  in the free category of the theory of `ds` (`DeclSeq.Red.sound`);
* if `⟨c, E, R⟩ ⇝ ⟨ψR[K⃗](e⃗), c''⟩` for `E` productive in `R` and `c : T → E[R(P⃗)]`, then
  `K₁, …, Kₙ = P⃗`, `c''` is a canonical element of `E[K₀]` and `c ≡ E[ψR(e⃗)/R] ∘ c''`
  (`DeclSeq.Dest.sound`).

As the free category is initial among the models of the theory (Thm 2.6.9), `e ∘ c = c'` then holds
in every model.

The two statements are proved together, by induction on the derivations, as in the paper.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-! ### The theorem -/

mutual

/-- Thm 4.3.1 for `⟨e, c⟩ ⇒ c'`, by induction on the derivation. -/
theorem Red.sound' (hC : ds.Computable) {e c c' : GExp S'} :
    ds.Red T e c c' → RedSound ds T e c c'
  | .ident K c => red_ident K c
  | .comp h₂ h₁ => red_comp (Red.sound' hC h₂) (Red.sound' hC h₁)
  | .lnat hl j Ks c => red_lnat hl j Ks c
  | .rfact hr Ks es c => red_rfact hr Ks es c
  | .lfact hl h => red_lfact hC.leftComputable hl (Red.sound' hC h)
  | .rnat hr hd h => red_rnat hC hr (Dest.sound' hC hd) (Red.sound' hC h)
  | .fn h => red_fn (Red.sound' hC h)

/-- Thm 4.3.1 for `⟨c, E, R⟩ ⇝ ⟨ψR(e⃗), c''⟩`, by induction on the derivation. -/
theorem Dest.sound' (hC : ds.Computable) {i : Fin ds.length} {c : GExp S'} {E : FExp S'.Γ 1}
    {KsR : Fin ((ds.entry i).D.n + 1) → GFExp S'} {esR : Fin (ds.entry i).D.m → GExp S'}
    {c'' : GExp S'} : ds.Dest T i c E KsR esR c'' → DestSound ds T i c E KsR esR c''
  | .var i Ks es c => dest_var i Ks es c
  | .app hr hq _ hj hjq _ hred hdest =>
    dest_app hr hq hj hjq (Red.sound' hC hred) (Dest.sound' hC hdest)

end

/-- Hagino, Thm 4.3.1 (Well-Definedness Theorem): for a computable sequence of declarations, if
`e ∘ c` is an element of `K` with `c` canonical and `⟨e, c⟩ ⇒ c'`, then `c'` is a canonical
element of `K` and `e ∘ c ≡ c'` in the free category of the theory of the sequence. -/
theorem Red.sound (hC : ds.Computable) {e c c' : GExp S'} (h : ds.Red T e c c') (hc : ds.Canonical c) {K : GFExp S'}
    (ht : (AExp.comp e c).IsElement T K) :
    ds.IsCanonicalElement T c' K ∧ Rel ds.theory T K (.comp e c) c' :=
  let ⟨hc', ht', r⟩ := Red.sound' hC h K hc ht
  ⟨⟨hc', ht'⟩, r.rel ht⟩

/-- Hagino, Thm 4.3.1, the part for `⇝`: for a right object `R` and `E` productive in `R`, if
`c : 1 → E[R(P⃗)]` is a canonical element and `⟨c, E, R⟩ ⇝ ⟨ψR[K⃗](e⃗), c''⟩`, then `K⃗` ends with
`P⃗`, `c''` is a canonical element of `E[K₀]`, and `c ≡ E[ψR[K⃗](e⃗)/R] ∘ c''`. -/
theorem Dest.sound (hC : ds.Computable) {i : Fin ds.length} {c : GExp S'} {E : FExp S'.Γ 1}
    {KsR : Fin ((ds.entry i).D.n + 1) → GFExp S'} {esR : Fin (ds.entry i).D.m → GExp S'}
    {c'' : GExp S'} (h : ds.Dest T i c E KsR esR c'') (hr : (ds.entry i).D.side = .right)
    (hE : E.Productive ds.productive 0) (hc : ds.Canonical c)
    {Ps : Fin (ds.entry i).D.n → GFExp S'}
    (ht : c.IsElement T (E.subst fun _ => .app (ds.entry i).sym Ps)) :
    (fun p => KsR p.succ) = Ps ∧ ds.IsCanonicalElement T c'' (E.subst fun _ => KsR 0) ∧
      Rel ds.theory T (E.subst fun _ => .app (ds.entry i).sym Ps) c
        (.comp (E.mapE (fun _ => KsR 0) fun _ => .fac (ds.entry i).fac KsR esR) c'') :=
  let ⟨hKs, _, hc'', ht'', r⟩ := Dest.sound' hC h hr hE hc Ps ht
  ⟨hKs, ⟨hc'', ht''⟩, r.rel ht⟩

/-- Hagino, Thm 4.3.1: `e ∘ c = c'` holds in every model of the theory of the sequence. -/
theorem Red.den_eq.{v, u} (hC : ds.Computable) {e c c' : GExp S'} (h : ds.Red T e c c') (hc : ds.Canonical c)
    {K : GFExp S'} (ht : (AExp.comp e c).IsElement T K) (X : CStruct.{v, u} S')
    (hX : ds.IsModel X) (A : Fin 0 → X.carrier) (ω : MorAssignment X.ξ (Ctx.empty S' 0) A) :
    ∃ ht' : c'.IsElement T K, den X.ξ A ω (.comp e c) T K ht = den X.ξ A ω c' T K ht' :=
  let ⟨⟨_, ht'⟩, r⟩ := Red.sound hC h hc ht
  ⟨ht', Rel.sound hX A ω r ht ht'⟩

end DeclSeq

end CPL
