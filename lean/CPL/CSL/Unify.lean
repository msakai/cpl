module

public import CPL.CSL.Exp
public import Mathlib.Algebra.BigOperators.Fin
public import Mathlib.Data.Finset.Lattice.Fold

/-!
# Most general unifiers of functorial expressions (Hagino, Prop 2.4.4)

Closed functorial expressions are first-order terms, and Hagino proves Prop 2.4.4 by "the same
[argument] as ordinary unification of terms". We prove it for systems of equations, as needed by
type inference (Prop 2.4.8, `CPL/CSL/Inference.lean`).

A system `E` is a list of pairs of expressions of `n` variables, and `τ : Fin n → FExp Γ l`
unifies it if `s[τ] = t[τ]` for every `(s, t) ∈ E`. A most general unifier is a unifier
`σ : Fin n → FExp Γ n` through which every unifier `τ` factors as `τ = σ[τ]`. Robinson's
algorithm is not defined as a function: the existence of a most general unifier of a unifiable
system (`FExp.exists_mgu`) is proved by induction on the number of variables of the system and,
for a fixed number, on its size, following the steps of the algorithm (delete a trivial equation,
eliminate a variable, decompose an equation between two applications). Equality of functor symbols
is decided classically.

Main definitions:

* `FExp.vars`, `FExp.size`: the variables occurring in an expression and its size.
* `FExp.Unifies τ E`: `τ` unifies the system `E`.
* `FExp.IsMGU σ E`: `σ` is a most general unifier of `E`.

Main results:

* `FExp.exists_mgu`: a unifiable system has a most general unifier.
* `FExp.Unifiable.exists_mgu`: Hagino, Prop 2.4.4, for two expressions with different variables,
  in the strong form that every unifier factors through the most general one.
-/

@[expose] public section

namespace CPL

namespace FExp

variable {Γ : FSig} {n m l k : ℕ}

/-! ### Variables and size -/

/-- The variables occurring in an expression. -/
def vars : FExp Γ n → Finset (Fin n)
  | var i => {i}
  | app _ E => Finset.univ.biUnion fun j => vars (E j)

/-- The number of variable and symbol occurrences of an expression. -/
def size : FExp Γ n → ℕ
  | var _ => 1
  | app _ E => 1 + ∑ j, size (E j)

@[simp] theorem vars_var (i : Fin n) : (var i : FExp Γ n).vars = {i} := rfl

@[simp] theorem vars_app {v : Fin k → Var} (F : Γ.Sym k v) (E : Fin k → FExp Γ n) :
    (app F E).vars = Finset.univ.biUnion fun j => (E j).vars := rfl

theorem size_pos (t : FExp Γ n) : 0 < t.size := by
  cases t <;> simp only [size] <;> omega

/-- Substitution only depends on the variables that occur. -/
theorem subst_congr {t : FExp Γ n} {σ τ : Fin n → FExp Γ m} (h : ∀ i ∈ t.vars, σ i = τ i) :
    t.subst σ = t.subst τ := by
  induction t with
  | var i => exact h i (Finset.mem_singleton_self i)
  | app F E ih =>
    simp only [subst_app]
    congr 1
    funext j
    exact ih j fun i hi => h i (Finset.mem_biUnion.2 ⟨j, Finset.mem_univ _, hi⟩)

theorem vars_subst (t : FExp Γ n) (σ : Fin n → FExp Γ m) :
    (t.subst σ).vars = t.vars.biUnion fun i => (σ i).vars := by
  induction t with
  | var i => simp
  | app F E ih =>
    simp only [subst_app, vars_app, ih]
    rw [Finset.biUnion_biUnion]

/-- The image of a variable occurring in `t` is no larger than `t[σ]`. -/
theorem size_le_size_subst {t : FExp Γ n} {i : Fin n} (hi : i ∈ t.vars)
    (σ : Fin n → FExp Γ m) : (σ i).size ≤ (t.subst σ).size := by
  induction t with
  | var j =>
    rw [vars_var, Finset.mem_singleton] at hi
    subst hi
    exact le_rfl
  | app F E ih =>
    obtain ⟨j, -, hj⟩ := Finset.mem_biUnion.1 hi
    simp only [subst_app, size]
    have := Finset.single_le_sum (f := fun j => ((E j).subst σ).size)
      (fun _ _ => Nat.zero_le _) (Finset.mem_univ j)
    have := ih j hj
    omega

/-- The occurs check: if `Xᵢ[τ] = t[τ]` for some `t ≠ Xᵢ`, then `Xᵢ` does not occur in `t`. -/
theorem not_mem_vars_of_subst_eq {i : Fin n} {t : FExp Γ n} (ht : t ≠ var i)
    {τ : Fin n → FExp Γ m} (h : τ i = t.subst τ) : i ∉ t.vars := by
  intro hi
  cases t with
  | var j =>
    rw [vars_var, Finset.mem_singleton] at hi
    exact ht (by rw [hi])
  | app F E =>
    obtain ⟨j, -, hj⟩ := Finset.mem_biUnion.1 hi
    have h₁ := size_le_size_subst hj τ
    have h₂ := Finset.single_le_sum (f := fun j => ((E j).subst τ).size)
      (fun _ _ => Nat.zero_le _) (Finset.mem_univ j)
    have h₃ := congrArg size h
    simp only [subst_app, size] at h₃
    omega

/-! ### Systems of equations -/

/-- The variables of a system of equations. -/
def evars : List (FExp Γ n × FExp Γ n) → Finset (Fin n)
  | [] => ∅
  | p :: E => p.1.vars ∪ p.2.vars ∪ evars E

/-- The size of a system of equations. -/
def esize : List (FExp Γ n × FExp Γ n) → ℕ
  | [] => 0
  | p :: E => p.1.size + p.2.size + esize E

theorem mem_evars {E : List (FExp Γ n × FExp Γ n)} {i : Fin n} :
    i ∈ evars E ↔ ∃ p ∈ E, i ∈ p.1.vars ∨ i ∈ p.2.vars := by
  induction E with
  | nil => simp [evars]
  | cons p E ih => simp [evars, ih, or_assoc]

theorem esize_append (E E' : List (FExp Γ n × FExp Γ n)) :
    esize (E ++ E') = esize E + esize E' := by
  induction E with
  | nil => simp [esize]
  | cons p E ih => simp only [List.cons_append, esize, ih]; omega

theorem esize_ofFn (f : Fin k → FExp Γ n × FExp Γ n) :
    esize (List.ofFn f) = ∑ j, ((f j).1.size + (f j).2.size) := by
  induction k with
  | zero => simp [esize]
  | succ k ih => simp [List.ofFn_succ, esize, ih, Fin.sum_univ_succ]

/-- `τ` unifies the system `E`: `s[τ] = t[τ]` for every equation `(s, t)` of `E`. -/
def Unifies (τ : Fin n → FExp Γ m) (E : List (FExp Γ n × FExp Γ n)) : Prop :=
  ∀ p ∈ E, p.1.subst τ = p.2.subst τ

theorem unifies_cons {τ : Fin n → FExp Γ m} {p : FExp Γ n × FExp Γ n}
    {E : List (FExp Γ n × FExp Γ n)} :
    Unifies τ (p :: E) ↔ p.1.subst τ = p.2.subst τ ∧ Unifies τ E :=
  List.forall_mem_cons

theorem unifies_append {τ : Fin n → FExp Γ m} {E E' : List (FExp Γ n × FExp Γ n)} :
    Unifies τ (E ++ E') ↔ Unifies τ E ∧ Unifies τ E' :=
  List.forall_mem_append

theorem unifies_ofFn {τ : Fin n → FExp Γ m} {g : Fin k → FExp Γ n × FExp Γ n} :
    Unifies τ (List.ofFn g) ↔ ∀ i, (g i).1.subst τ = (g i).2.subst τ := by
  simp [Unifies, List.mem_ofFn]

/-- `σ` is a most general unifier of `E`: it unifies `E`, and every unifier `τ` of `E` factors
through it, `τ = σ[τ]`. -/
def IsMGU (σ : Fin n → FExp Γ n) (E : List (FExp Γ n × FExp Γ n)) : Prop :=
  Unifies σ E ∧ ∀ (m : ℕ) (τ : Fin n → FExp Γ m), Unifies τ E → ∀ i, (σ i).subst τ = τ i

/-- The substitution `Xᵢ ↦ t` (other variables unchanged). -/
def elim (i : Fin n) (t : FExp Γ n) : Fin n → FExp Γ n :=
  fun j => if j = i then t else var j

theorem elim_subst {i : Fin n} {t : FExp Γ n} {τ : Fin n → FExp Γ m} (h : τ i = t.subst τ)
    (j : Fin n) : (elim i t j).subst τ = τ j := by
  unfold elim
  split_ifs with hj
  · rw [hj, h]
  · rfl

theorem subst_elim_subst {i : Fin n} {t : FExp Γ n} {τ : Fin n → FExp Γ m}
    (h : τ i = t.subst τ) (s : FExp Γ n) : (s.subst (elim i t)).subst τ = s.subst τ := by
  rw [subst_subst]
  exact congrArg s.subst (funext (elim_subst h))

theorem subst_elim_self {i : Fin n} {t : FExp Γ n} (hi : i ∉ t.vars) :
    t.subst (elim i t) = t := by
  conv_rhs => rw [← subst_var t]
  refine subst_congr fun j hj => ?_
  have : j ≠ i := fun h => hi (h ▸ hj)
  simp only [elim, this, ↓reduceIte]

theorem vars_subst_elim {i : Fin n} {t : FExp Γ n} (s : FExp Γ n) :
    (s.subst (elim i t)).vars ⊆ (s.vars.erase i) ∪ t.vars := by
  intro j hj
  rw [vars_subst, Finset.mem_biUnion] at hj
  obtain ⟨j', hj', hj⟩ := hj
  unfold elim at hj
  split_ifs at hj with h
  · exact Finset.mem_union_right _ hj
  · rw [vars_var, Finset.mem_singleton] at hj
    subst hj
    exact Finset.mem_union_left _ (Finset.mem_erase.2 ⟨h, hj'⟩)

/-- The system `E[Xᵢ ↦ t]`. -/
def elimSys (i : Fin n) (t : FExp Γ n) (E : List (FExp Γ n × FExp Γ n)) :
    List (FExp Γ n × FExp Γ n) :=
  E.map fun p => (p.1.subst (elim i t), p.2.subst (elim i t))

theorem unifies_elimSys {i : Fin n} {t : FExp Γ n} {τ : Fin n → FExp Γ m}
    (h : τ i = t.subst τ) {E : List (FExp Γ n × FExp Γ n)} :
    Unifies τ (elimSys i t E) ↔ Unifies τ E := by
  simp only [Unifies, elimSys, List.forall_mem_map, subst_elim_subst h]

theorem evars_elimSys_ssubset {i : Fin n} {t : FExp Γ n} (hi : i ∉ t.vars)
    (E : List (FExp Γ n × FExp Γ n)) :
    evars (elimSys i t E) ⊂ evars ((var i, t) :: E) := by
  refine lt_of_le_of_lt (b := (evars ((var i, t) :: E)).erase i) ?_
    (Finset.erase_ssubset (by simp [evars]))
  intro j hj
  obtain ⟨p, hp, hj⟩ := mem_evars.1 hj
  obtain ⟨q, hq, rfl⟩ := List.mem_map.1 hp
  have hji : j ≠ i := by
    rintro rfl
    rcases hj with hj | hj <;>
    · rcases Finset.mem_union.1 (vars_subst_elim _ hj) with h | h
      · simp at h
      · exact hi h
  refine Finset.mem_erase.2 ⟨hji, ?_⟩
  have hq' : j ∈ evars E → j ∈ evars ((var i, t) :: E) := by simp [evars]; tauto
  rcases hj with hj | hj <;>
  · rcases Finset.mem_union.1 (vars_subst_elim _ hj) with h | h
    · exact hq' (mem_evars.2 ⟨q, hq, by simp only [Finset.mem_erase] at h; tauto⟩)
    · simp [evars, h]

/-- Eliminating a variable: a most general unifier of `E[Xᵢ ↦ t]` gives one of `(Xᵢ, t) :: E`. -/
theorem isMGU_elim {i : Fin n} {t : FExp Γ n} (hi : i ∉ t.vars) {E : List (FExp Γ n × FExp Γ n)}
    {σ : Fin n → FExp Γ n} (hσ : IsMGU σ (elimSys i t E)) :
    IsMGU (fun j => (elim i t j).subst σ) ((var i, t) :: E) := by
  have hσt : t.subst (fun j => (elim i t j).subst σ) = t.subst σ := by
    rw [← subst_subst, subst_elim_self hi]
  refine ⟨unifies_cons.2 ⟨?_, ?_⟩, fun m τ hτ j => ?_⟩
  · rw [subst_var', hσt]
    simp only [elim, ↓reduceIte]
  · intro p hp
    rw [← subst_subst, ← subst_subst]
    exact hσ.1 _ (List.mem_map.2 ⟨p, hp, rfl⟩)
  · have hτi : τ i = t.subst τ := (unifies_cons.1 hτ).1
    have hτ' := (unifies_elimSys hτi).2 (unifies_cons.1 hτ).2
    rw [subst_subst, show (fun j => (σ j).subst τ) = τ from funext (hσ.2 m τ hτ')]
    exact elim_subst hτi j

theorem unifies_swap {τ : Fin n → FExp Γ m} {s t : FExp Γ n} {E : List (FExp Γ n × FExp Γ n)} :
    Unifies τ ((t, s) :: E) ↔ Unifies τ ((s, t) :: E) := by
  simp only [unifies_cons, eq_comm]

/-- Decomposing `F(a⃗) = F(b⃗)` into `aⱼ = bⱼ`. -/
def decomp (a b : Fin k → FExp Γ n) (E : List (FExp Γ n × FExp Γ n)) :
    List (FExp Γ n × FExp Γ n) :=
  List.ofFn (fun j => (a j, b j)) ++ E

theorem unifies_decomp {v : Fin k → Var} {F : Γ.Sym k v} {a b : Fin k → FExp Γ n}
    {E : List (FExp Γ n × FExp Γ n)} {τ : Fin n → FExp Γ m} :
    Unifies τ (decomp a b E) ↔ Unifies τ ((app F a, app F b) :: E) := by
  simp only [decomp, unifies_append, unifies_cons, subst_app, app.injEq, heq_eq_eq, true_and,
    funext_iff]
  simp [Unifies, List.mem_ofFn]

theorem evars_decomp {v : Fin k → Var} (F : Γ.Sym k v) (a b : Fin k → FExp Γ n)
    (E : List (FExp Γ n × FExp Γ n)) :
    evars (decomp a b E) = evars ((app F a, app F b) :: E) := by
  ext i
  simp only [mem_evars, decomp, List.mem_append, List.mem_ofFn, List.mem_cons]
  constructor
  · rintro ⟨p, (⟨j, rfl⟩ | hp), h⟩
    · refine ⟨_, Or.inl rfl, ?_⟩
      simp only [vars_app, Finset.mem_biUnion, Finset.mem_univ, true_and]
      exact h.imp (fun h => ⟨j, h⟩) (fun h => ⟨j, h⟩)
    · exact ⟨p, Or.inr hp, h⟩
  · rintro ⟨p, (rfl | hp), h⟩
    · simp only [vars_app, Finset.mem_biUnion, Finset.mem_univ, true_and] at h
      rcases h with ⟨j, h⟩ | ⟨j, h⟩
      · exact ⟨_, Or.inl ⟨j, rfl⟩, Or.inl h⟩
      · exact ⟨_, Or.inl ⟨j, rfl⟩, Or.inr h⟩
    · exact ⟨p, Or.inr hp, h⟩

theorem esize_decomp {v : Fin k → Var} (F : Γ.Sym k v) (a b : Fin k → FExp Γ n)
    (E : List (FExp Γ n × FExp Γ n)) :
    esize (decomp a b E) < esize ((app F a, app F b) :: E) := by
  simp only [decomp, esize_append, esize_ofFn, esize, size, Finset.sum_add_distrib]
  omega

theorem evars_subset_cons (p : FExp Γ n × FExp Γ n) (E : List (FExp Γ n × FExp Γ n)) :
    evars E ⊆ evars (p :: E) :=
  Finset.subset_union_right

/-- The equation `Xᵢ = t` with `t ≠ Xᵢ` in front of a unifiable system: eliminate `Xᵢ`. -/
private theorem mgu_step_var {i : Fin n} {t : FExp Γ n} (ht : t ≠ var i)
    {E : List (FExp Γ n × FExp Γ n)} {m : ℕ} {τ : Fin n → FExp Γ m}
    (hτ : Unifies τ ((var i, t) :: E))
    (ih : ∀ E' : List (FExp Γ n × FExp Γ n), evars E' ⊂ evars ((var i, t) :: E) →
      (∃ (m : ℕ) (τ : Fin n → FExp Γ m), Unifies τ E') → ∃ σ, IsMGU σ E') :
    ∃ σ, IsMGU σ ((var i, t) :: E) := by
  have hτi : τ i = t.subst τ := (unifies_cons.1 hτ).1
  have hi := not_mem_vars_of_subst_eq ht hτi
  obtain ⟨σ, hσ⟩ := ih _ (evars_elimSys_ssubset hi E)
    ⟨m, τ, (unifies_elimSys hτi).2 (unifies_cons.1 hτ).2⟩
  exact ⟨_, isMGU_elim hi hσ⟩

theorem isMGU_swap {σ : Fin n → FExp Γ n} {s t : FExp Γ n} {E : List (FExp Γ n × FExp Γ n)} :
    IsMGU σ ((t, s) :: E) ↔ IsMGU σ ((s, t) :: E) := by
  simp only [IsMGU, unifies_swap]

private theorem exists_mgu_aux (N : ℕ) : ∀ (S : ℕ) (E : List (FExp Γ n × FExp Γ n)),
    (evars E).card ≤ N → esize E ≤ S → (∃ (m : ℕ) (τ : Fin n → FExp Γ m), Unifies τ E) →
    ∃ σ, IsMGU σ E := by
  induction N using Nat.strong_induction_on with
  | _ N ihN =>
  intro S
  induction S using Nat.strong_induction_on with
  | _ S ihS =>
  intro E hN hS ⟨m, τ, hτ⟩
  -- a system with fewer variables
  have ihV : ∀ E', evars E' ⊂ evars E → (∃ (m : ℕ) (τ : Fin n → FExp Γ m), Unifies τ E') →
      ∃ σ, IsMGU σ E' := fun E' h hu =>
    ihN _ (lt_of_lt_of_le (Finset.card_lt_card h) hN) _ E' le_rfl le_rfl hu
  -- a smaller system with no more variables
  have ihE : ∀ E', evars E' ⊆ evars E → esize E' < esize E →
      (∃ (m : ℕ) (τ : Fin n → FExp Γ m), Unifies τ E') → ∃ σ, IsMGU σ E' := fun E' h₁ h₂ hu =>
    ihS _ (lt_of_lt_of_le h₂ hS) E' (le_trans (Finset.card_le_card h₁) hN) le_rfl hu
  match E with
  | [] => exact ⟨var, fun _ h => absurd h List.not_mem_nil, fun _ _ _ _ => rfl⟩
  | (s, t) :: E =>
    by_cases hst : s = t
    · subst hst
      obtain ⟨σ, hσ, hσ'⟩ := ihE E (evars_subset_cons _ E)
        (by have := size_pos s; simp only [esize]; omega) ⟨m, τ, (unifies_cons.1 hτ).2⟩
      exact ⟨σ, unifies_cons.2 ⟨rfl, hσ⟩, fun m τ hτ => hσ' m τ (unifies_cons.1 hτ).2⟩
    · cases s with
      | var i => exact mgu_step_var (Ne.symm hst) hτ ihV
      | app F a =>
        cases t with
        | var i =>
          have ihV' : ∀ E', evars E' ⊂ evars ((var i, app F a) :: E) →
              (∃ (m : ℕ) (τ : Fin n → FExp Γ m), Unifies τ E') → ∃ σ, IsMGU σ E' :=
            fun E' h => ihV E' (by simpa only [evars, Finset.union_comm (vars (var i))] using h)
          obtain ⟨σ, hσ⟩ := mgu_step_var hst (unifies_swap.2 hτ) ihV'
          exact ⟨σ, isMGU_swap.1 hσ⟩
        | app G b =>
          have h := (unifies_cons.1 hτ).1
          simp only [subst_app] at h
          injection h with hk hv hF hab
          subst hk
          obtain rfl := eq_of_heq hv
          obtain rfl := eq_of_heq hF
          obtain ⟨σ, hσ, hσ'⟩ := ihE (decomp a b E) (evars_decomp F a b E).subset
            (esize_decomp F a b E) ⟨m, τ, unifies_decomp.2 hτ⟩
          exact ⟨σ, unifies_decomp.1 hσ, fun m τ hτ => hσ' m τ (unifies_decomp.2 hτ)⟩

/-- A unifiable system of equations has a most general unifier (Hagino, Prop 2.4.4, for
systems). -/
theorem exists_mgu {E : List (FExp Γ n × FExp Γ n)}
    (h : ∃ (m : ℕ) (τ : Fin n → FExp Γ m), Unifies τ E) : ∃ σ, IsMGU σ E :=
  exists_mgu_aux _ _ E le_rfl le_rfl h

/-- Hagino, Prop 2.4.4: unifiable closed functorial expressions `K` (of `n` variables) and `L` (of
`m` variables) have a most general unification: `K[K⃗] = L[L⃗]`, and for every unification
`K[K⃗'] = L[L⃗']` there are `N⃗` with `K⃗' = K⃗[N⃗]` and `L⃗' = L⃗[N⃗]`. In particular every
expression less general than `K` and `L` is less general than `K[K⃗]` (the form stated in the
paper). -/
theorem Unifiable.exists_mgu {K : FExp Γ n} {L : FExp Γ m} (h : Unifiable K L) :
    ∃ (Ks : Fin n → FExp Γ (n + m)) (Ls : Fin m → FExp Γ (n + m)),
      K.subst Ks = L.subst Ls ∧
      ∀ (p : ℕ) (Ks' : Fin n → FExp Γ p) (Ls' : Fin m → FExp Γ p), K.subst Ks' = L.subst Ls' →
        ∃ Ns : Fin (n + m) → FExp Γ p,
          (∀ i, (Ks i).subst Ns = Ks' i) ∧ (∀ j, (Ls j).subst Ns = Ls' j) := by
  let K' : FExp Γ (n + m) := K.subst fun i => var (Fin.castAdd m i)
  let L' : FExp Γ (n + m) := L.subst fun j => var (Fin.natAdd n j)
  have hK : ∀ {p} (τ : Fin (n + m) → FExp Γ p), K'.subst τ = K.subst fun i => τ (Fin.castAdd m i) :=
    fun τ => by simp only [K', subst_subst, subst_var']
  have hL : ∀ {p} (τ : Fin (n + m) → FExp Γ p), L'.subst τ = L.subst fun j => τ (Fin.natAdd n j) :=
    fun τ => by simp only [L', subst_subst, subst_var']
  have happ : ∀ {p} (Ks' : Fin n → FExp Γ p) (Ls' : Fin m → FExp Γ p),
      K.subst Ks' = L.subst Ls' → Unifies (Fin.append Ks' Ls') [(K', L')] := by
    intro p Ks' Ls' he
    refine unifies_cons.2 ⟨?_, fun _ h => absurd h List.not_mem_nil⟩
    simp only [hK, hL, Fin.append_left, Fin.append_right]
    exact he
  obtain ⟨l, K'', ⟨Ks', hKs'⟩, ⟨Ls', hLs'⟩⟩ := h
  obtain ⟨σ, hσ, hσ'⟩ := FExp.exists_mgu ⟨l, _, happ Ks' Ls' (hKs'.trans hLs'.symm)⟩
  refine ⟨fun i => σ (Fin.castAdd m i), fun j => σ (Fin.natAdd n j), ?_, ?_⟩
  · have := (unifies_cons.1 hσ).1
    rwa [hK, hL] at this
  · intro p Ks' Ls' he
    have := hσ' p _ (happ Ks' Ls' he)
    refine ⟨Fin.append Ks' Ls', fun i => ?_, fun j => ?_⟩
    · rw [this, Fin.append_left]
    · rw [this, Fin.append_right]

end FExp

end CPL
