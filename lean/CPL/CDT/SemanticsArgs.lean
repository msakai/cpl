module

public import CPL.CDT.Theory
public import CPL.CDT.Dialgebra
public import CPL.CSL.MapExpDen

/-!
# The functors `F⃗`, `G⃗` of a CDT declaration in a model (Hagino, Prop 3.4.4, part 1)

Let `⟨C, ξ⟩` be a structure of the signature extended by a declaration `D`. Write
`P = C^{v₁} × ⋯ × C^{vₙ}` for the parameter category, where `v` is the variance of the declared
functor. This file builds the arguments of the functors `ξλ(L, X⃗).Eᵢ` (`DeclSem.covArgs`,
`DeclSem.conArgs`): the `L`-argument comes from `C` (`L` has variance `+` or `⊥` in each `Eᵢ`),
and the parameters come from `P` or `Pᵒᵖ` through the embeddings `C^{vⱼ} → C^{sᵢⱼ}` of Prop 2.1.7.

It also computes the denotations of `Eᵢ[x/L]` (`DeclSem.den_mapL_heq`, `DeclSem.den_mapR_heq`)
through these functors, using `FExp.den_mapE`.
-/
@[expose] public section

namespace CPL

open CategoryTheory Opposite FExp AExp
open scoped CategoryTheory.Prod

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

namespace DeclSem

variable {Γ : FSig} {n : ℕ} (w : Fin n → Var)

/-- The parameter category `P = C^{w₁} × ⋯ × C^{wₙ}`. -/
abbrev Par (C : Type u₁) [Category.{v₁} C] : Type u₁ := ∀ j, VarCat C (w j)

/-- The arguments of `ξλ(L, X⃗).E` for `E` covariant in the parameters (`sⱼ ⊑ wⱼ`):
`(X, A⃗) ↦ (X, A₁, …, Aₙ)`, through the embeddings. -/
def covArgs (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos) (hs : ∀ j, E.varity j.succ ≤ w j) :
    C × Par w C ⥤ ∀ k, VarCat C (E.varity k) :=
  Functor.pi' (Fin.cases (motive := fun k => C × Par w C ⥤ VarCat C (E.varity k))
    (CategoryTheory.Prod.fst _ _ ⋙ VarCat.posEquiv.inverse ⋙ VarCat.embed _ _ h₀)
    (fun j => CategoryTheory.Prod.snd _ _ ⋙ Pi.eval (fun j => VarCat C (w j)) j ⋙
      VarCat.embed _ _ (hs j)))

/-- The arguments of `ξλ(L, X⃗).E` for `E` contravariant in the parameters (`− • sⱼ ⊑ wⱼ`):
`(X, A⃗) ↦ (X, A₁, …, Aₙ)`, with `A⃗` taken from `Pᵒᵖ`. -/
def conArgs (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos)
    (hs : ∀ j, E.varity j.succ ≤ .neg * w j) :
    C × (Par w C)ᵒᵖ ⥤ ∀ k, VarCat C (E.varity k) :=
  Functor.pi' (Fin.cases (motive := fun k => C × (Par w C)ᵒᵖ ⥤ VarCat C (E.varity k))
    (CategoryTheory.Prod.fst _ _ ⋙ VarCat.posEquiv.inverse ⋙ VarCat.embed _ _ h₀)
    (fun j => CategoryTheory.Prod.snd _ _ ⋙ (Pi.eval (fun j => VarCat C (w j)) j).op ⋙
      (VarCat.negF (w j)).leftOp ⋙ VarCat.embed _ _ (hs j)))

variable {w}

theorem covArgs_obj (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos)
    (hs : ∀ j, E.varity j.succ ≤ w j) (X : C) (a : Fin n → C) :
    (covArgs (C := C) w E h₀ hs).obj (X, fun j => VarCat.ofC _ (a j)) =
      fun k => VarCat.ofC _ ((Fin.cons X a : Fin (n + 1) → C) k) := by
  funext k
  refine Fin.cases ?_ (fun j => ?_) k
  · exact VarCat.embedObj_ofC _ .pos h₀ X
  · exact VarCat.embedObj_ofC _ _ (hs j) (a j)

theorem conArgs_obj (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos)
    (hs : ∀ j, E.varity j.succ ≤ .neg * w j) (X : C) (a : Fin n → C) :
    (conArgs (C := C) w E h₀ hs).obj (X, op fun j => VarCat.ofC _ (a j)) =
      fun k => VarCat.ofC _ ((Fin.cons X a : Fin (n + 1) → C) k) := by
  funext k
  refine Fin.cases ?_ (fun j => ?_) k
  · exact VarCat.embedObj_ofC _ .pos h₀ X
  · change VarCat.embedObj _ _ _ (VarCat.negObj _ (VarCat.ofC _ (a j))) = _
    rw [VarCat.negObj_ofC]
    exact VarCat.embedObj_ofC _ _ (hs j) (a j)

/-- The parameter components of `covArgs.map (d ×ₘ 𝟙)` are identities. -/
theorem covArgs_map_succ (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos)
    (hs : ∀ j, E.varity j.succ ≤ w j) {X X' : C} (d : X ⟶ X') (A : Par w C) (j : Fin n) :
    (covArgs (C := C) w E h₀ hs).map (d ×ₘ 𝟙 A) j.succ = 𝟙 _ := by
  change (Pi.eval (fun j => VarCat C (w j)) j ⋙ VarCat.embed _ _ (hs j)).map (𝟙 A) = _
  exact CategoryTheory.Functor.map_id _ _

theorem conArgs_map_succ (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos)
    (hs : ∀ j, E.varity j.succ ≤ .neg * w j) {X X' : C} (d : X ⟶ X') (A : (Par w C)ᵒᵖ)
    (j : Fin n) : (conArgs (C := C) w E h₀ hs).map (d ×ₘ 𝟙 A) j.succ = 𝟙 _ := by
  change ((Pi.eval (fun j => VarCat C (w j)) j).op ⋙ (VarCat.negF (w j)).leftOp ⋙
    VarCat.embed _ _ (hs j)).map (𝟙 A) = _
  exact CategoryTheory.Functor.map_id _ _

theorem covArgs_map_zero (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos)
    (hs : ∀ j, E.varity j.succ ≤ w j) {X X' : C} (d : X ⟶ X') (A : Par w C) :
    (covArgs (C := C) w E h₀ hs).map (d ×ₘ 𝟙 A) 0 = (VarCat.embed _ _ h₀).map d :=
  rfl

theorem conArgs_map_zero (E : FExp Γ (n + 1)) (h₀ : E.varity 0 ≤ .pos)
    (hs : ∀ j, E.varity j.succ ≤ .neg * w j) {X X' : C} (d : X ⟶ X') (A : (Par w C)ᵒᵖ) :
    (conArgs (C := C) w E h₀ hs).map (d ×ₘ 𝟙 A) 0 = (VarCat.embed _ _ h₀).map d :=
  rfl

end DeclSem


/-- A morphism of `C^v` between objects of `C` as a morphism of `C` (`v ≠ ⊥`); the inverse of
`VarCat.ofHom`. -/
def VarCat.toHom' : (v : Var) → v ≠ .free → {x y : C} → (VarCat.ofC v x ⟶ VarCat.ofC v y) →
    (v.src x y ⟶ v.tgt x y)
  | .pos, _, _, _, f => f
  | .neg, _, _, _, f => f
  | .fixed, _, _, _, f => eqToHom (VarCat.fixed_eq f)
  | .free, h, _, _, _ => absurd rfl h

theorem VarCat.toHom'_heq (v : Var) (hv : v ≠ .free) (hv' : v = .pos ∨ v = .neg) {x y : C}
    (f : VarCat.ofC v x ⟶ VarCat.ofC v y) : VarCat.toHom' v hv f ≍ f := by
  rcases hv' with rfl | rfl <;> rfl

/-- An object of `C^v` as an object of `C` (`v ≠ ⊥`); the inverse of `VarCat.ofC`. -/
def VarCat.unC : (v : Var) → v ≠ .free → VarCat C v → C
  | .pos, _, X => X
  | .neg, _, X => X
  | .fixed, _, X => X
  | .free, h, _ => absurd rfl h

omit [Category.{v₁} C] in
theorem VarCat.ofC_unC (v : Var) (hv : v ≠ .free) (X : VarCat C v) :
    VarCat.ofC v (VarCat.unC v hv X) = X := by
  cases v
  · rfl
  · rfl
  · exact absurd rfl hv
  · rfl

omit [Category.{v₁} C] in
theorem VarCat.unC_ofC (v : Var) (hv : v ≠ .free) (x : C) :
    VarCat.unC v hv (VarCat.ofC v x) = x := by
  cases v
  · rfl
  · rfl
  · exact absurd rfl hv
  · rfl

theorem VarCat.eq_of_hom_fixed (v : Var) (hv : v = .fixed) {x y : C}
    (f : VarCat.ofC v x ⟶ VarCat.ofC v y) : x = y := by
  subst hv; exact VarCat.fixed_eq f


theorem VarCat.id_heq (v : Var) (hv : v = .pos ∨ v = .neg) (x : C) :
    𝟙 (VarCat.ofC v x) ≍ 𝟙 x := by
  rcases hv with rfl | rfl <;> rfl

namespace DeclSem

variable {S : CSig} {D : Decl S.Γ} (hS : S.Γ.NoFree) (hD : D.Valid)
  (ξ : (S.extend D).Assignment C)

include hD in
theorem E_zero_le (i : Fin D.m) : (DeclEq.E S D i).varity 0 ≤ .pos := by
  rcases DeclEq.varity_E_zero hD i with h | h
  · rw [h]
  · rw [h]; decide

include hD in
theorem E'_zero_le (i : Fin D.m) : (DeclEq.E' S D i).varity 0 ≤ .pos := by
  rcases DeclEq.varity_E'_zero hD i with h | h
  · rw [h]
  · rw [h]; decide

/-- `ofC` on all parameters. -/
abbrev ofCs (a : Fin D.n → C) : Par D.extVar C := fun j => VarCat.ofC _ (a j)

/-- `ξL(A⃗)` (resp. `ξR(A⃗)`) for objects `A⃗` of `C`. -/
abbrev Lobj (a : Fin D.n → C) : C := (ξ.fn (S.newSym D)).obj (ofCs a)

theorem newAppParams_obj (B : C) (a : Fin D.n → C) :
    (D.newAppParams).obj ξ.fn (Fin.cons B a) = Lobj ξ a := by
  change (FExp.app (S.newSym D) fun j => FExp.var j.succ).obj ξ.fn _ = _
  rw [obj_app]
  congr 1
  funext j
  rw [obj_var]
  rfl

theorem selfK_obj (B : C) (a : Fin D.n → C) (k : Fin (D.n + 1)) :
    (DeclEq.selfK S D k).obj ξ.fn (Fin.cons B a) =
      (Fin.cons (Lobj ξ a) a : Fin (D.n + 1) → C) k := by
  refine Fin.cases ?_ (fun j => ?_) k
  · exact newAppParams_obj ξ B a
  · change (FExp.var j.succ).obj ξ.fn _ = _
    rw [obj_var]
    rfl

theorem ntDom_obj (a : Fin D.n → C) (i : Fin D.m) :
    ((S.extend D).ntDom (S.newNT D i)).obj ξ.fn a =
      (DeclEq.E S D i).obj ξ.fn (Fin.cons (Lobj ξ a) a) := by
  change (D.substSelf (D.dom i)).obj ξ.fn a = _
  rw [Decl.substSelf, obj_subst]
  congr 1
  funext k
  refine Fin.cases ?_ (fun j => ?_) k
  · change (FExp.app (S.newSym D) FExp.var).obj ξ.fn a = _
    rw [obj_app]
    congr 1
    funext j
    rw [obj_var]
  · change (FExp.var j).obj ξ.fn a = _
    rw [obj_var]
    rfl

theorem ntCod_obj (a : Fin D.n → C) (i : Fin D.m) :
    ((S.extend D).ntCod (S.newNT D i)).obj ξ.fn a =
      (DeclEq.E' S D i).obj ξ.fn (Fin.cons (Lobj ξ a) a) := by
  change (D.substSelf (D.cod i)).obj ξ.fn a = _
  rw [Decl.substSelf, obj_subst]
  congr 1
  funext k
  refine Fin.cases ?_ (fun j => ?_) k
  · change (FExp.app (S.newSym D) FExp.var).obj ξ.fn a = _
    rw [obj_app]
    congr 1
    funext j
    rw [obj_var]
  · change (FExp.var j).obj ξ.fn a = _
    rw [obj_var]
    rfl


/-! ## The denotation of `E[x/L]` -/

section MapX

variable {Q : Type*} [Category Q]

include hS in
/-- The denotation of `F[x/L]` (left) at `X, A⃗` is `ξF(d, I, …, I)`, computed through any
argument functor `Φ` with the right objects and morphisms. -/
theorem den_mapL_heq (hl : D.side = .left) (F : FExp (S.extend D).Γ (D.n + 1))
    (hF : F.varity 0 = .pos ∨ F.varity 0 = .free) (h₀ : F.varity 0 ≤ .pos)
    (Φ : C × Q ⥤ ∀ k, VarCat C (F.varity k)) (q : Q) (a : Fin D.n → C)
    (hΦ : ∀ X, Φ.obj (X, q) = fun k => VarCat.ofC _ ((Fin.cons X a : Fin (D.n + 1) → C) k))
    (hΦ₀ : ∀ {X X' : C} (d : X ⟶ X'), Φ.map (d ×ₘ 𝟙 q) 0 ≍ (VarCat.embed _ .pos h₀).map d)
    (hΦs : ∀ {X X' : C} (d : X ⟶ X') (j : Fin D.n),
      Φ.map (d ×ₘ 𝟙 q) j.succ ≍ 𝟙 (VarCat.ofC (F.varity j.succ) (a j)))
    {B : C} (ω : MorAssignment ξ (DeclEq.ρ₁ S D) (Fin.cons B a))
    {x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)}
    (hx : HasType (DeclEq.ρ₁ S D) x D.facDom D.facCod) (d : Lobj ξ a ⟶ B)
    (hd : den ξ (Fin.cons B a) ω x _ _ hx ≍ d) :
    den ξ (Fin.cons B a) ω (DeclEq.mapL S D x F) _ _ (DeclEq.mapL_hasType hS hl hx F hF) ≍
      (F.interp ξ.fn).map (Φ.map (d ×ₘ 𝟙 q)) := by
  have harg : ∀ i, ArgOK (DeclEq.ρ₁ S D) .pos (F.varity i) (DeclEq.argsX S D x i)
      (DeclEq.selfK S D i) (.var i) := fun i => by
    refine Fin.cases ?_ (fun j => ?_) i
    · rcases hF with hF | hF
      · refine .inr (.inr ⟨.inl hF, ?_⟩)
        rw [hF]
        rw [DeclEq.facDom_left hl, DeclEq.facCod_left hl] at hx
        exact hx
      · exact .inl hF
    · exact ArgOK.id _ _ _
  refine (den_heq ξ _ ω _ (mapE_hasType (D.extΓ_noFree hS) F (.inl rfl) harg)).trans ?_
  refine den_mapE ξ _ ω (D.extΓ_noFree hS) F (.inl rfl) harg ?_ ?_ _ ?_
  · rw [hΦ]
    funext k
    congr 1
    exact (selfK_obj ξ B a k).symm
  · rw [hΦ]
    funext k
    congr 1
    exact (obj_var _ _ _).symm
  · intro k hk hes
    refine Fin.cases (motive := fun k => ∀ (hk : F.varity k = .pos ∨ F.varity k = .neg)
      (hes : HasType (DeclEq.ρ₁ S D) (DeclEq.argsX S D x k) ((.pos * F.varity k).src
        (DeclEq.selfK S D k) (.var k)) ((.pos * F.varity k).tgt (DeclEq.selfK S D k) (.var k))),
      Φ.map (d ×ₘ 𝟙 q) k ≍ den ξ (Fin.cons B a) ω (DeclEq.argsX S D x k) _ _ hes) ?_ ?_ k hk hes
    · intro hk hes
      have hp : F.varity 0 = .pos := by
        rcases hF with h | h
        · exact h
        · rw [h] at hk; rcases hk with h' | h' <;> cases h'
      exact (hΦ₀ d).trans ((VarCat.embed_map_heq_self _ _ h₀ hp d).trans
        (hd.symm.trans (den_heq ξ _ ω hx hes)))
    · intro j hk hes
      refine (hΦs d j).trans ((VarCat.id_heq _ hk _).trans ?_)
      refine (id_heq_id ?_).trans (den_id_heq ξ _ ω hes).symm
      change a j = ((Var.pos * F.varity j.succ).src (FExp.var j.succ)
        (FExp.var j.succ : FExp (S.extend D).Γ (D.n + 1))).obj ξ.fn (Fin.cons B a)
      rw [Var.src_self, obj_var]
      rfl

include hS in
/-- The denotation of `F[x/R]` (right) at `X, A⃗` is `ξF(d, I, …, I)`, computed through any
argument functor `Φ` with the right objects and morphisms. -/
theorem den_mapR_heq (hr : D.side = .right) (F : FExp (S.extend D).Γ (D.n + 1))
    (hF : F.varity 0 = .pos ∨ F.varity 0 = .free) (h₀ : F.varity 0 ≤ .pos)
    (Φ : C × Q ⥤ ∀ k, VarCat C (F.varity k)) (q : Q) (a : Fin D.n → C)
    (hΦ : ∀ X, Φ.obj (X, q) = fun k => VarCat.ofC _ ((Fin.cons X a : Fin (D.n + 1) → C) k))
    (hΦ₀ : ∀ {X X' : C} (d : X ⟶ X'), Φ.map (d ×ₘ 𝟙 q) 0 ≍ (VarCat.embed _ .pos h₀).map d)
    (hΦs : ∀ {X X' : C} (d : X ⟶ X') (j : Fin D.n),
      Φ.map (d ×ₘ 𝟙 q) j.succ ≍ 𝟙 (VarCat.ofC (F.varity j.succ) (a j)))
    {B : C} (ω : MorAssignment ξ (DeclEq.ρ₁ S D) (Fin.cons B a))
    {x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)}
    (hx : HasType (DeclEq.ρ₁ S D) x D.facDom D.facCod) (d : B ⟶ Lobj ξ a)
    (hd : den ξ (Fin.cons B a) ω x _ _ hx ≍ d) :
    den ξ (Fin.cons B a) ω (DeclEq.mapR S D x F) _ _ (DeclEq.mapR_hasType hS hr hx F hF) ≍
      (F.interp ξ.fn).map (Φ.map (d ×ₘ 𝟙 q)) := by
  have harg : ∀ i, ArgOK (DeclEq.ρ₁ S D) .pos (F.varity i) (DeclEq.argsX S D x i)
      (.var i) (DeclEq.selfK S D i) := fun i => by
    refine Fin.cases ?_ (fun j => ?_) i
    · rcases hF with hF | hF
      · refine .inr (.inr ⟨.inl hF, ?_⟩)
        rw [hF]
        rw [DeclEq.facDom_right hr, DeclEq.facCod_right hr] at hx
        exact hx
      · exact .inl hF
    · exact ArgOK.id _ _ _
  refine (den_heq ξ _ ω _ (mapE_hasType (D.extΓ_noFree hS) F (.inl rfl) harg)).trans ?_
  refine den_mapE ξ _ ω (D.extΓ_noFree hS) F (.inl rfl) harg ?_ ?_ _ ?_
  · rw [hΦ]
    funext k
    congr 1
    exact (obj_var _ _ _).symm
  · rw [hΦ]
    funext k
    congr 1
    exact (selfK_obj ξ B a k).symm
  · intro k hk hes
    refine Fin.cases (motive := fun k => ∀ (hk : F.varity k = .pos ∨ F.varity k = .neg)
      (hes : HasType (DeclEq.ρ₁ S D) (DeclEq.argsX S D x k) ((.pos * F.varity k).src
        (.var k) (DeclEq.selfK S D k)) ((.pos * F.varity k).tgt (.var k) (DeclEq.selfK S D k))),
      Φ.map (d ×ₘ 𝟙 q) k ≍ den ξ (Fin.cons B a) ω (DeclEq.argsX S D x k) _ _ hes) ?_ ?_ k hk hes
    · intro hk hes
      have hp : F.varity 0 = .pos := by
        rcases hF with h | h
        · exact h
        · rw [h] at hk; rcases hk with h' | h' <;> cases h'
      exact (hΦ₀ d).trans ((VarCat.embed_map_heq_self _ _ h₀ hp d).trans
        (hd.symm.trans (den_heq ξ _ ω hx hes)))
    · intro j hk hes
      refine (hΦs d j).trans ((VarCat.id_heq _ hk _).trans ?_)
      refine (id_heq_id ?_).trans (den_id_heq ξ _ ω hes).symm
      change a j = ((Var.pos * F.varity j.succ).src
        (FExp.var j.succ : FExp (S.extend D).Γ (D.n + 1))
        (FExp.var j.succ)).obj ξ.fn (Fin.cons B a)
      rw [Var.src_self, obj_var]
      rfl

end MapX

end DeclSem

end CPL
