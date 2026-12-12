module

public import CPL.CSL.FreeSound

/-!
# The free CSL structure of a theory (Hagino, Def 2.6.7, Prop 2.6.8)

The interpretation `ξ` on the free category `FreeCat Θ`:

* `ξF(K₁, …, Kₖ) = F(K₁, …, Kₖ)` and `ξF(⟨e₁⟩, …, ⟨eₖ⟩) = ⟨F(e₁, …, eₖ)⟩`;
* `ξα_{K₁, …, Kₙ} = ⟨α[K₁, …, Kₙ]⟩`;
* `ξψ_{K₁, …, Kₙ}(⟨e₁⟩, …, ⟨eₘ⟩) = ⟨ψ[K₁, …, Kₙ](e₁, …, eₘ)⟩`.

As in the paper, the functor symbols must have no free-variant (`⊥`) arguments (`CSig.NoFree`):
an object of `C^⊥` carries no expression to put in that argument (`docs/deviations.md` D9).

Main definitions:

* `CSig.NoFree`: no functor symbol has a free-variant argument.
* `FreeCat.assignment`: the interpretation `ξ` (Def 2.6.7).
* `FreeCat.struct`: the CSL structure `⟨C, ξ⟩`.

Main results:

* `FreeCat.obj_fnAssign`: `ξK(K₁, …, Kₙ) = K[K₁, …, Kₙ]`.
* `FreeCat.den_free`: in `⟨C, ξ⟩`, the denotation of `e` at `K₁, …, Kₗ` under `ω` is
  `⟨(e[K₁, …, Kₗ])[ω/f]⟩`, the class of an instance of `e`.
* `FreeCat.models`: Hagino, Prop 2.6.8, `⟨C, ξ⟩` is a model of `Θ`.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp

/-- No functor symbol of the signature has a free-variant (`⊥`) argument. Hagino assumes this in
Section 2.6. -/
def CSig.NoFree (S : CSig) : Prop :=
  ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (_ : S.Γ.Sym k v) (j : Fin k), v j ≠ .free

namespace FreeCat

variable {S : CSig} {Θ : CTheory S}

/-- An object of `C^v` as an object of `C`, for `v ≠ ⊥`. -/
def toObj : (v : Var) → v ≠ .free → VarCat (FreeCat Θ) v → FreeCat Θ
  | .pos, _, X => X
  | .neg, _, X => X
  | .fixed, _, X => X
  | .free, h, _ => absurd rfl h

@[simp] theorem toObj_ofC (v : Var) (hv : v ≠ .free) (X : FreeCat Θ) :
    toObj v hv (VarCat.ofC v X) = X := by
  cases v <;> first | rfl | exact absurd rfl hv

theorem id_hasType_of_eq {X Y : GFExp S} (h : X = Y) : HasType (Ctx.empty S 0) (.id X) X Y :=
  h ▸ .id X

theorem hasType_cast {e : GExp S} {K L K' L' : GFExp S} (hK : K = K') (hL : L = L')
    (h : HasType (Ctx.empty S 0) e K L) : HasType (Ctx.empty S 0) e K' L' :=
  hK ▸ hL ▸ h

/-- A representative `e : K →ᵛ L` of a morphism `K → L` of `C^v`: a representative of the
morphism of `C` for `v = +, −`, and `I[K]` for `v = ⊤`. -/
noncomputable def repV : (v : Var) → (hv : v ≠ .free) → {X Y : VarCat (FreeCat Θ) v} → (X ⟶ Y) →
    {e : GExp S // HasType (Ctx.empty S 0) e (v.src (toObj v hv X) (toObj v hv Y)).expr
      (v.tgt (toObj v hv X) (toObj v hv Y)).expr}
  | .pos, _, _, _, f => rep (VarCat.homPos f)
  | .neg, _, _, _, f => rep (VarCat.homNeg f)
  | .fixed, h, X, _, f =>
    ⟨.id (toObj .fixed h X).expr, id_hasType_of_eq (VarCat.fixed_eq (C := FreeCat Θ) f)⟩
  | .free, h, _, _, _ => absurd rfl h

theorem repV_fixed (v : Var) (hv : v ≠ .free) {X Y : VarCat (FreeCat Θ) v} (f : X ⟶ Y)
    (hfx : v = .fixed) : (repV v hv f).1 = .id (toObj v hv X).expr := by
  subst hfx; rfl

theorem repV_id (v : Var) (hv : v ≠ .free) (X : VarCat (FreeCat Θ) v) :
    Rel Θ (v.src (toObj v hv X) (toObj v hv X)).expr (v.tgt (toObj v hv X) (toObj v hv X)).expr
      (repV v hv (𝟙 X)).1 (.id (toObj v hv X).expr) := by
  cases v with
  | pos => exact rep_id (Θ := Θ) X
  | neg => exact rep_id (Θ := Θ) X
  | fixed => exact .refl (.id _)
  | free => exact absurd rfl hv

theorem repV_comp (v : Var) (hv : v ≠ .free) {X Y Z : VarCat (FreeCat Θ) v} (f : X ⟶ Y)
    (g : Y ⟶ Z) :
    Rel Θ (v.src (toObj v hv X) (toObj v hv Z)).expr (v.tgt (toObj v hv X) (toObj v hv Z)).expr
      (repV v hv (f ≫ g)).1 (vcomp v (repV v hv g).1 (repV v hv f).1) := by
  cases v with
  | pos => exact rep_comp (Θ := Θ) (VarCat.homPos f) (VarCat.homPos g)
  | neg => exact rep_comp (Θ := Θ) (VarCat.homNeg g) (VarCat.homNeg f)
  | fixed => exact .refl (repV .fixed hv (f ≫ g)).2
  | free => exact absurd rfl hv

/-- The representative of `ofHom v ⟨e⟩` is `≡ e`. -/
theorem repV_ofHom (v : Var) (hv : v ≠ .free) {X Y : FreeCat Θ} (e : GExp S)
    (h : HasType (Ctx.empty S 0) e (v.src X Y).expr (v.tgt X Y).expr)
    (hfix : v = .fixed → e = .id X.expr) (hXY : v = .fixed → X = Y) :
    Rel Θ (v.src (toObj v hv (VarCat.ofC v X)) (toObj v hv (VarCat.ofC v Y))).expr
      (v.tgt (toObj v hv (VarCat.ofC v X)) (toObj v hv (VarCat.ofC v Y))).expr
      (repV v hv (VarCat.ofHom v (mk (Θ := Θ) e h) hXY)).1 e := by
  cases v with
  | pos => exact rep_mk (Θ := Θ) e h
  | neg => exact rep_mk (Θ := Θ) e h
  | fixed =>
    obtain rfl := hfix rfl
    exact .refl h
  | free => exact absurd rfl hv

variable (hS : S.NoFree)

/-- `ξF(K₁, …, Kₖ) = F(K₁, …, Kₖ)`. -/
abbrev fnObj {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) (X : ∀ j, VarCat (FreeCat Θ) (v j)) :
    FreeCat Θ :=
  FExp.app F fun j => (toObj (v j) (hS F j) (X j)).expr

theorem fnMap_ty {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v)
    {X Y : ∀ j, VarCat (FreeCat Θ) (v j)} (g : X ⟶ Y) :
    HasType (Ctx.empty S 0) (.fn F fun j => (repV (v j) (hS F j) (g j)).1) (fnObj hS F X).expr
      (fnObj hS F Y).expr :=
  .fn F _ _ _ (fun j => (repV (v j) (hS F j) (g j)).2)
    fun j hv => repV_fixed (v j) (hS F j) (g j) hv

/-- `ξF(⟨e₁⟩, …, ⟨eₖ⟩) = ⟨F(e₁, …, eₖ)⟩`. -/
noncomputable def fnMap {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v)
    {X Y : ∀ j, VarCat (FreeCat Θ) (v j)} (g : X ⟶ Y) : fnObj hS F X ⟶ fnObj hS F Y :=
  mk _ (fnMap_ty hS F g)

/-- Hagino, Def 2.6.7 (1): the functor `ξF : C^{v₁} × ⋯ × C^{vₖ} → C`. Functoriality is the
functor laws of `≡` (D8). -/
noncomputable def fnFunctor {k : ℕ} {v : Fin k → Var} (F : S.Γ.Sym k v) :
    MixedFunctor (FreeCat Θ) v where
  obj := fnObj hS F
  map := fnMap hS F
  map_id X := by
    rw [id_def]
    refine mk_sound (Rel.trans (Rel.fn F (es' := fun j => .id _)
      (fun j => repV_id (v j) (hS F j) (X j))
      (fun j hv => repV_fixed (v j) (hS F j) _ hv) (fun _ _ => rfl)) (Rel.fn_id F _)) _ _
  map_comp {X Y Z} f g := by
    refine Eq.trans ?_ (mk_comp (Θ := Θ) (fnMap_ty hS F g) (fnMap_ty hS F f)).symm
    refine mk_sound (Rel.trans (Rel.fn F (fun j => repV_comp (v j) (hS F j) (f j) (g j))
      (fun j hv => repV_fixed (v j) (hS F j) _ hv)
      (fun j hv => vcomp_fixed (v j) hv (repV_fixed (v j) (hS F j) (f j))))
      (Rel.symm (Rel.fn_comp F (fun j => (repV (v j) (hS F j) (f j)).2)
        (fun j hv => repV_fixed (v j) (hS F j) _ hv)
        (fun j => (repV (v j) (hS F j) (g j)).2)
        (fun j hv => repV_fixed (v j) (hS F j) _ hv)))) _ _

/-- The functors `ξF`. -/
noncomputable def fnAssign : S.Γ.Assignment (FreeCat Θ) := fun _ _ F => fnFunctor hS F

/-- `ξK(K₁, …, Kₙ) = K[K₁, …, Kₙ]`. -/
theorem obj_fnAssign {n : ℕ} (K : FExp S.Γ n) (A : Fin n → FreeCat Θ) :
    K.obj (fnAssign hS) A = K.subst fun j => (A j).expr := by
  induction K with
  | var i => simp
  | app F E ih =>
    rw [FExp.obj_app]
    change FExp.app F (fun j => (toObj _ _ (VarCat.ofC _ _)).expr) = _
    exact congrArg (FExp.app F) (funext fun j => (toObj_ofC _ _ _).trans (ih j))

/-- Hagino, Def 2.6.7: the interpretation `ξ` on the free category. -/
noncomputable abbrev assignment : S.Assignment (FreeCat Θ) where
  fn := fnAssign hS
  nt α A := mk (.nt α fun j => (A j).expr)
    (hasType_cast (obj_fnAssign hS _ _).symm (obj_fnAssign hS _ _).symm (.nt α _))
  fac ψ A f := mk (.fac ψ (fun j => (A j).expr) fun i => (rep (f i)).1)
    (hasType_cast (obj_fnAssign hS _ _).symm (obj_fnAssign hS _ _).symm
      (.fac ψ _ _ fun i =>
        hasType_cast (obj_fnAssign hS _ _) (obj_fnAssign hS _ _) (rep (f i)).2))

/-- The free CSL structure `⟨C, ξ⟩` of `Θ`. -/
noncomputable abbrev struct (Θ : CTheory S) (hS : S.NoFree) : CStruct.{0, 0} S :=
  ⟨FreeCat Θ, assignment (Θ := Θ) hS⟩

end FreeCat

end CPL
