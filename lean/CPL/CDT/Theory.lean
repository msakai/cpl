module

public import CPL.CDT.TheoryFEQ

/-!
# CDT declarations as CSL theory extensions (Hagino, Section 3.4)

A declaration `D` over `⟨Γ, Δ, Ψ⟩` gives the equations

* for a left object: `LEQᵢ`, `LCEQ`, `LFEQ`,
* for a right object: `REQᵢ`, `RCEQ`, `RFEQ`,

in the extended signature (`CSig.declEqs`; the equations themselves are in
`CPL/CDT/TheoryEq.lean` and `CPL/CDT/TheoryFEQ.lean`), and the theory extension
`⟨Γ, Δ, Ψ, Θ⟩ → ⟨Γ ∪ {L}, Δ ∪ {α⃗}, Ψ ∪ {ψ}, σΘ ∪ {…}⟩` (Def 3.4.1, `CSig.declTheory`). A
sequence of declarations gives a sequence of theory extensions starting from the empty theory
(Def 3.4.3, `DeclSeq.theory`).
-/

@[expose] public section

namespace CPL

open CategoryTheory FExp AExp

universe v u

namespace CSig

variable (S : CSig) (D : Decl S.Γ)

/-- The equations given by the declaration `D`: `LEQ₁, …, LEQₘ, LCEQ, LFEQ` for a left object
and `REQ₁, …, REQₘ, RCEQ, RFEQ` for a right object. -/
def declEqs (hS : S.Γ.NoFree) (hD : D.Valid) : CTheory (S.extend D) :=
  match h : D.side with
  | .left => Set.range (DeclEq.leq S D hS hD h) ∪
      {DeclEq.lceq S D hS hD h, DeclEq.feq S D hS true (by simpa using h)}
  | .right => Set.range (DeclEq.req S D hS hD h) ∪
      {DeclEq.rceq S D hS hD h, DeclEq.feq S D hS false (by simpa using h)}

/-- Hagino, Def 3.4.1: the theory `σΘ ∪ {LEQ₁, …, LEQₘ, LCEQ, LFEQ}` (resp. with `REQ`, `RCEQ`,
`RFEQ`) of the extended signature. -/
def declTheory (hS : S.Γ.NoFree) (hD : D.Valid) (Θ : CTheory S) : CTheory (S.extend D) :=
  Θ.rename (S.extendHom D) ∪ S.declEqs D hS hD

/-- Hagino, Def 3.4.1: the inclusion is a theory morphism `⟨S, Θ⟩ → ⟨S.extend D, …⟩`: it maps
the equations of `Θ` into the extended theory. -/
theorem rename_subset_declTheory (hS : S.Γ.NoFree) (hD : D.Valid) (Θ : CTheory S) :
    Θ.rename (S.extendHom D) ⊆ S.declTheory D hS hD Θ :=
  Set.subset_union_left

theorem declEqs_subset_declTheory (hS : S.Γ.NoFree) (hD : D.Valid) (Θ : CTheory S) :
    S.declEqs D hS hD ⊆ S.declTheory D hS hD Θ :=
  Set.subset_union_right

/-- The empty signature has no free-variant functor symbols. -/
theorem empty_noFree : CSig.empty.Γ.NoFree := fun _ _ F => nomatch F

end CSig

namespace DeclSeq

/-- A sequence of declarations preserves the absence of free-variant functor symbols. -/
theorem noFree : {S S' : CSig} → DeclSeq S S' → S.Γ.NoFree → S'.Γ.NoFree
  | _, _, .nil _, h => h
  | _, _, .cons D _ ds, h => ds.noFree (D.extΓ_noFree h)

/-- The theory obtained from `Θ` by the declarations of a sequence, one theory extension
(Def 3.4.1) after the other. -/
def theoryFrom : {S S' : CSig} → DeclSeq S S' → S.Γ.NoFree → CTheory S → CTheory S'
  | _, _, .nil _, _, Θ => Θ
  | S, _, .cons D hD ds, hS, Θ => ds.theoryFrom (D.extΓ_noFree hS) (S.declTheory D hS hD Θ)

variable {S' : CSig} (ds : DeclSeq CSig.empty S')

/-- Hagino, Def 3.4.3: the theory `⟨Γₗ, Δₗ, Ψₗ, Θₗ⟩` defined by a sequence of declarations,
starting from the empty theory. -/
def theory : CTheory S' := ds.theoryFrom CSig.empty_noFree ∅

/-- Hagino, Def 3.4.3: a CSL structure of the declaration sequence is a model of its theory. -/
def IsModel (X : CStruct.{v, u} S') : Prop := X.Models ds.theory

/-- Hagino, Def 3.4.3: the free structure of the declaration sequence, the free category of its
theory (Section 2.6). -/
noncomputable abbrev freeStruct : CStruct.{0, 0} S' :=
  FreeCat.struct ds.theory (ds.noFree CSig.empty_noFree)

/-- The free structure is a structure of the sequence (Prop 2.6.8). -/
theorem freeStruct_isModel : ds.IsModel ds.freeStruct :=
  FreeCat.struct_models _ _

/-- The free structure is initial among the structures of the sequence (Thm 2.6.9). -/
noncomputable abbrev freeStructInitial (X : CStruct.{v, u} S') (hX : ds.IsModel X) :
    Unique (CStruct.Hom ds.freeStruct X) :=
  FreeCat.initial (ds.noFree CSig.empty_noFree) X hX

end DeclSeq

end CPL
