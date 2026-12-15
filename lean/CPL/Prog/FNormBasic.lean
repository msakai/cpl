module

public import CPL.Prog.FullDet
public import CPL.Prog.FullSound

/-!
# FULL reduction as a reduction system (Hagino, Section 4.5)

The normalization theorem for FULL (Thm 4.5.4) is proved by Tait's method, as the one for LAZY
(Section 4.3). `DeclSeq.full` makes FULL reductions `⇒⇒`, the destructuring `⇝⇝` and the
unconditioned canonical elements (`DeclSeq.UCan`) a reduction system (`DeclSeq.RedSys`), so that the
sets `F̃` of Def 4.3.5 and the parts of the proof that do not depend on the reductions of right
objects (CPL/Prog/Interp.lean, CPL/Prog/NormBasic.lean, CPL/Prog/NormExp.lean and the generic parts
of CPL/Prog/NormEntry.lean, CPL/Prog/NormProd.lean, CPL/Prog/NormGood.lean,
CPL/Prog/Normalization.lean) apply to it. The FULL-specific parts are in CPL/Prog/FNormEntry.lean,
CPL/Prog/FNormProd.lean and CPL/Prog/FNormalization.lean.

`DeclSeq.ucan_fred_id`: an unconditioned canonical element `p : T → K` reduces to itself on
`I[T]`. FULL evaluates elements again (FULL-C-FACT stores `eⱼ ∘ E_{C,j}[p/C]`); this is what makes
the elements of `F̃` calculable as expressions (`docs/deviations.md` D19).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp FreeCat

namespace DeclSeq

variable {S' : CSig} (ds : DeclSeq CSig.empty S') in
/-- FULL reduction (Def 4.5.1) and unconditioned canonical elements (Def 4.5.2) as a reduction
system. -/
abbrev full : ds.RedSys where
  red := ds.FRed
  can := ds.UCan
  dest := ds.FDest
  red_id _ K c := .ident K c
  red_comp := .comp
  red_lnat _ _ hl j Ks c := .lnat hl j Ks c
  red_lfact hl := .lfact hl
  red_fn := .fn
  dest_var _ := .var
  can_id := .id
  can_lnat hl j Ks _ hc := .nt hl j Ks hc
  sound hC h hc ht := ⟨(FRed.sound hC h hc ht).1, (FRed.sound hC h hc ht).2.1⟩

variable {S' : CSig} {ds : DeclSeq CSig.empty S'} {T : GFExp S'}

/-- An unconditioned canonical element `p : T → K` reduces to itself on `I[T]`. -/
theorem ucan_fred_id {p : GExp S'} (hp : ds.UCan p) {K : GFExp S'}
    (ht : HasType (Ctx.empty S' 0) p T K) : ds.FRed T p (.id T) p := by
  induction hp generalizing K with
  | id K' =>
    obtain ⟨rfl, -⟩ := HasType.unique (.id K') ht
    exact .ident _ _
  | nt hl j Ks _ ih => exact .comp (ih ht.comp_inv.2) (.lnat hl j Ks _)
  | rfac hr hu Ks es _ ih => exact .comp (ih ht.comp_inv.2) (.rfact hr hu Ks es _)
  | @cfac i hu Ks es K₀ _ ih =>
    obtain ⟨hψ, hid⟩ := ht.comp_inv
    obtain ⟨rfl, hK₀⟩ := HasType.unique (.id K₀) hid
    have hdom : (AExp.type (Ctx.empty S' 0) (.fac (ds.entry i).fac Ks es)).1 = Ks 0 := by
      simp only [AExp.type]
      exact facDom_entry hu.1 Ks
    have hKs0 : Ks 0 = K₀ := (hK₀.trans hdom).symm
    have hes := hψ.fac_inv'
    have h := FRed.cfact (ds := ds) (T := K₀) hu (Ks := Ks) (es := es) (es' := es) (p := .id K₀)
      (fun k hk => ih k hk (by
        have := hes k
        rw [FExp.isVar_iff.1 hk] at this
        rw [← hKs0]
        exact this))
      (fun _ _ => rfl)
    have hKs : (Fin.cons K₀ fun q => Ks q.succ : Fin _ → GFExp S') = Ks := by
      rw [← hKs0]; exact Fin.cons_self_tail Ks
    rw [hKs] at h
    exact .comp (.ident _ _) h

end DeclSeq

end CPL
