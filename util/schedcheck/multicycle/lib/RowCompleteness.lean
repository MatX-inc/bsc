import RowAtomicity

/-!
Exact completeness, necessity, and canonical row synthesis for the
row-to-footprint atomicity bridge (`RowAtomicity`).

Main results:
1. `satisfiable_iff_no_scc_separate`: a sample and row table admit a valid
   placement `(owner, q)` (even when `prior` contains SB cycles) if and only if
   no two calls in the same strongly connected component of `prior` are marked
   `separate`.
2. `impliesForbid_iff_no_placement`: on any satisfiable sample with finite live
   inventory, `ImpliesForbid s rows a b p` holds if and only if NO valid
   placement puts `(a, b)` in position `p`.
3. `rowsCoverFootprints_iff_all_placements_supported`: on any satisfiable
   `FootprintModel` with finite live inventory, `RowsCoverFootprints` is BOTH
   sufficient and necessary for every row-satisfying placement to be
   footprint-supported.
4. `canonicalRows_exact` & `canonicalRows_principal`: every `FootprintModel`
   with finite live inventory has a sparse canonical row table that covers its
   footprints, admits every footprint-supported placement, and is principal
   (weakest sound row set).
-/
namespace Multicycle.Annotations
open ProtectedCut (Before before_asymm before_total)
open Grouping (Rel Path Weak Acyclic quotient path_scope acyclic_order quotient_inventory)

section SCC

variable {H : Type}

/-- Two calls lie in the same strongly connected component of `r`. -/
def SameSCC (r : Rel H) (x y : H) : Prop := Weak r x y ∧ Weak r y x

theorem sameSCC_refl (r : Rel H) (x : H) : SameSCC r x x :=
  ⟨.inl rfl, .inl rfl⟩

theorem sameSCC_symm {r : Rel H} {x y : H} (h : SameSCC r x y) : SameSCC r y x :=
  ⟨h.2, h.1⟩

theorem sameSCC_trans {r : Rel H} {x y z : H} (xy : SameSCC r x y) (yz : SameSCC r y z) :
    SameSCC r x z :=
  ⟨xy.1.join yz.1, yz.2.join xy.2⟩

/-- Canonical representative of `x`'s strongly connected component of `r`,
    chosen from a covering finite inventory `ids`. -/
noncomputable def sccOwner (ids : List H) (r : Rel H) (x : H) : H := by
  classical
  exact (ids.find? (fun y => decide (SameSCC r x y))).getD x

private theorem sccOwner_sameSCC (ids : List H) (r : Rel H) (x : H) :
    SameSCC r x (sccOwner ids r x) := by
  classical
  unfold sccOwner
  cases h : ids.find? (fun y => decide (SameSCC r x y)) with
  | none => exact sameSCC_refl r x
  | some w =>
    have hw := List.find?_some h
    simpa using hw

private theorem sccOwner_eq_iff (ids : List H) {r : Rel H}
    (scope : ∀ a b, r a b → a ∈ ids ∧ b ∈ ids) (x y : H) :
    sccOwner ids r x = sccOwner ids r y ↔ SameSCC r x y := by
  classical
  constructor
  · intro eq
    have hx := sccOwner_sameSCC ids r x
    have hy := sccOwner_sameSCC ids r y
    rw [eq] at hx
    exact sameSCC_trans hx (sameSCC_symm hy)
  · intro same
    by_cases eq : x = y
    · subst eq; rfl
    · have pxy : Path r x y := same.1.resolve_left eq
      have hxMem : x ∈ ids := (path_scope scope pxy).1
      have predEq : (fun z => decide (SameSCC r x z)) = (fun z => decide (SameSCC r y z)) := by
        funext z
        exact decide_eq_decide.mpr
          ⟨fun h => sameSCC_trans (sameSCC_symm same) h, fun h => sameSCC_trans same h⟩
      unfold sccOwner
      cases h : ids.find? (fun z => decide (SameSCC r x z)) with
      | none =>
        have hnone := List.find?_eq_none.mp h x hxMem
        simp [sameSCC_refl] at hnone
      | some w =>
        have h' : ids.find? (fun z => decide (SameSCC r y z)) = some w := by
          rw [← predEq]; exact h
        simp [h']

private theorem scc_quotient_path (ids : List H) {r : Rel H}
    (scope : ∀ a b, r a b → a ∈ ids ∧ b ∈ ids) {p q : H}
    (path : Path (quotient r (sccOwner ids r)) p q) :
    ∀ x y, sccOwner ids r x = p → sccOwner ids r y = q → Path r x y := by
  induction path with
  | one e =>
    obtain ⟨_, a, b, rab, ha, hb⟩ := e
    intro x y hx hy
    have sxa : SameSCC r x a := (sccOwner_eq_iff ids scope x a).mp (hx.trans ha.symm)
    have sby : SameSCC r b y := (sccOwner_eq_iff ids scope b y).mp (hb.trans hy.symm)
    exact (Path.one rab).left sxa.1 |>.right sby.1
  | snoc _ e ih =>
    obtain ⟨_, a, b, rab, ha, hb⟩ := e
    intro x y hx hy
    have pxa : Path r x a := ih x a hx ha
    have sby : SameSCC r b y := (sccOwner_eq_iff ids scope b y).mp (hb.trans hy.symm)
    exact (pxa.snoc rab).right sby.1

private theorem scc_quotient_acyclic (ids : List H) {r : Rel H}
    (scope : ∀ a b, r a b → a ∈ ids ∧ b ∈ ids) :
    Acyclic (quotient r (sccOwner ids r)) := by
  intro p loop
  cases loop with
  | one e => exact e.1 rfl
  | snoc pre e =>
    obtain ⟨ne, a, b, rab, ha, hb⟩ := e
    have pba : Path r b a := scc_quotient_path ids scope pre b a hb ha
    have same : SameSCC r a b := ⟨.inr (.one rab), .inr pba⟩
    have eq := (sccOwner_eq_iff ids scope a b).mpr same
    exact ne (ha.symm.trans (eq.trans hb))

private def addEdge {A : Type} (g : Rel A) (u₀ v₀ : A) : Rel A :=
  fun x y => g x y ∨ (x = u₀ ∧ y = v₀)

private theorem addEdge_path_decomp {A : Type} {g : Rel A} {u₀ v₀ x y : A}
    (p : Path (addEdge g u₀ v₀) x y) :
    Path g x y ∨ (Weak g x u₀ ∧ Weak g v₀ y) := by
  induction p with
  | one e =>
    rcases e with e | ⟨rfl, rfl⟩
    · exact .inl (.one e)
    · exact .inr ⟨.inl rfl, .inl rfl⟩
  | snoc _ e ih =>
    rcases e with e | ⟨rfl, rfl⟩
    · rcases ih with p | ⟨xu, vy⟩
      · exact .inl (p.snoc e)
      · exact .inr ⟨xu, vy.join (.inr (.one e))⟩
    · rcases ih with p | ⟨xu, _⟩
      · exact .inr ⟨.inr p, .inl rfl⟩
      · exact .inr ⟨xu, .inl rfl⟩

private theorem addEdge_acyclic {A : Type} {g : Rel A} {u₀ v₀ : A}
    (acy : Acyclic g) (noBack : ¬ Weak g v₀ u₀) : Acyclic (addEdge g u₀ v₀) := by
  intro x loop
  rcases addEdge_path_decomp loop with p | ⟨xu, vx⟩
  · exact acy x p
  · exact noBack (vx.join xu)

private noncomputable def jointOwner (ids : List H) (r : Rel H) (a b x : H) : Option H := by
  classical
  exact if InInterval r a b x then none else some (sccOwner ids r x)

private theorem jointOwner_none_iff (ids : List H) (r : Rel H) (a b x : H) :
    jointOwner ids r a b x = none ↔ InInterval r a b x := by
  classical
  unfold jointOwner
  split <;> simp_all

private theorem jointOwner_some_iff (ids : List H) (r : Rel H) (a b x p : H) :
    jointOwner ids r a b x = some p ↔ ¬ InInterval r a b x ∧ sccOwner ids r x = p := by
  classical
  unfold jointOwner
  split <;> simp_all

private def ReachJoint (ids : List H) (r : Rel H) (a b : H) : Option H → Option H → Prop
  | some px, some qy =>
      Path (quotient r (sccOwner ids r)) px qy ∨
      ∀ x y, jointOwner ids r a b x = some px → jointOwner ids r a b y = some qy →
        (∃ u, InInterval r a b u ∧ Path r x u) ∧ (∃ v, InInterval r a b v ∧ Path r v y)
  | none, some qy =>
      ∀ y, jointOwner ids r a b y = some qy → ∃ u, InInterval r a b u ∧ Path r u y
  | some px, none =>
      ∀ x, jointOwner ids r a b x = some px → ∃ v, InInterval r a b v ∧ Path r x v
  | none, none => False

private theorem joint_path_reach (ids : List H) {r : Rel H}
    (scope : ∀ x y, r x y → x ∈ ids ∧ y ∈ ids) (a b : H) {p q : Option H}
    (path : Path (quotient r (jointOwner ids r a b)) p q) :
    ReachJoint ids r a b p q := by
  induction path with
  | @one q' e =>
    obtain ⟨ne, c, d, rcd, hc, hd⟩ := e
    cases p with
    | none =>
      cases q' with
      | none => exact (ne rfl).elim
      | some qy =>
        have cin : InInterval r a b c := (jointOwner_none_iff ids r a b c).mp hc
        have ⟨_, hsd⟩ := (jointOwner_some_iff ids r a b d qy).mp hd
        intro y hy
        have ⟨_, hsy⟩ := (jointOwner_some_iff ids r a b y qy).mp hy
        have sdy : SameSCC r d y := (sccOwner_eq_iff ids scope d y).mp (hsd.trans hsy.symm)
        exact ⟨c, cin, (Path.one rcd).right sdy.1⟩
    | some px =>
      cases q' with
      | none =>
        have ⟨_, hsc⟩ := (jointOwner_some_iff ids r a b c px).mp hc
        have din : InInterval r a b d := (jointOwner_none_iff ids r a b d).mp hd
        intro x hx
        have ⟨_, hsx⟩ := (jointOwner_some_iff ids r a b x px).mp hx
        have sxc : SameSCC r x c := (sccOwner_eq_iff ids scope x c).mp (hsx.trans hsc.symm)
        exact ⟨d, din, (Path.one rcd).left sxc.1⟩
      | some qy =>
        have ⟨_, hsc⟩ := (jointOwner_some_iff ids r a b c px).mp hc
        have ⟨_, hsd⟩ := (jointOwner_some_iff ids r a b d qy).mp hd
        have neP : px ≠ qy := fun h => ne (congrArg some h)
        exact .inl (.one ⟨neP, c, d, rcd, hsc, hsd⟩)
  | @snoc mid q' _ e ih =>
    obtain ⟨ne, c, d, rcd, hc, hd⟩ := e
    cases mid with
    | none =>
      have cin : InInterval r a b c := (jointOwner_none_iff ids r a b c).mp hc
      cases q' with
      | none => exact (ne rfl).elim
      | some qy =>
        have ⟨_, hsd⟩ := (jointOwner_some_iff ids r a b d qy).mp hd
        cases p with
        | none => exact ih.elim
        | some px =>
          refine .inr fun x y hx hy => ⟨ih x hx, ?_⟩
          have ⟨_, hsy⟩ := (jointOwner_some_iff ids r a b y qy).mp hy
          have sdy : SameSCC r d y := (sccOwner_eq_iff ids scope d y).mp (hsd.trans hsy.symm)
          exact ⟨c, cin, (Path.one rcd).right sdy.1⟩
    | some mz =>
      have ⟨cout, hsc⟩ := (jointOwner_some_iff ids r a b c mz).mp hc
      cases q' with
      | none =>
        have din : InInterval r a b d := (jointOwner_none_iff ids r a b d).mp hd
        cases p with
        | none =>
          obtain ⟨u, uin, puc⟩ := ih c hc
          exact cout (inInterval_convex uin din (.inr puc) (.inr (.one rcd)))
        | some px =>
          intro x hx
          rcases ih with qpath | split
          · have ⟨_, hsx⟩ := (jointOwner_some_iff ids r a b x px).mp hx
            have pxc : Path r x c := scc_quotient_path ids scope qpath x c hsx hsc
            exact ⟨d, din, pxc.snoc rcd⟩
          · exact (split x c hx hc).1
      | some qy =>
        have ⟨_, hsd⟩ := (jointOwner_some_iff ids r a b d qy).mp hd
        have neM : mz ≠ qy := fun h => ne (congrArg some h)
        have edgeM : quotient r (sccOwner ids r) mz qy := ⟨neM, c, d, rcd, hsc, hsd⟩
        cases p with
        | none =>
          intro y hy
          have ⟨_, hsy⟩ := (jointOwner_some_iff ids r a b y qy).mp hy
          have sdy : SameSCC r d y := (sccOwner_eq_iff ids scope d y).mp (hsd.trans hsy.symm)
          obtain ⟨u, uin, puc⟩ := ih c hc
          exact ⟨u, uin, (puc.snoc rcd).right sdy.1⟩
        | some px =>
          rcases ih with qpath | split
          · exact .inl (qpath.snoc edgeM)
          · refine .inr fun x y hx hy => ?_
            have ⟨left, ⟨v, vin, pvc⟩⟩ := split x c hx hc
            have ⟨_, hsy⟩ := (jointOwner_some_iff ids r a b y qy).mp hy
            have sdy : SameSCC r d y := (sccOwner_eq_iff ids scope d y).mp (hsd.trans hsy.symm)
            exact ⟨left, v, vin, (pvc.snoc rcd).right sdy.1⟩

private theorem joint_quotient_acyclic (ids : List H) {r : Rel H}
    (scope : ∀ x y, r x y → x ∈ ids ∧ y ∈ ids) (a b : H) :
    Acyclic (quotient r (jointOwner ids r a b)) := by
  intro p loop
  have rj := joint_path_reach ids scope a b loop
  cases hp : p with
  | none =>
    rw [hp] at rj
    exact rj
  | some px =>
    rw [hp] at rj
    rcases rj with qloop | split
    · exact scc_quotient_acyclic ids scope px qloop
    · have hex : ∃ x, jointOwner ids r a b x = some px := by
        cases loop with
        | one e => exact ⟨e.2.choose, hp ▸ e.2.choose_spec.choose_spec.2.1⟩
        | snoc _ e => exact ⟨e.2.choose_spec.choose, hp ▸ e.2.choose_spec.choose_spec.2.2⟩
      obtain ⟨x, hx⟩ := hex
      have xout : ¬ InInterval r a b x := ((jointOwner_some_iff ids r a b x px).mp hx).1
      obtain ⟨⟨u, uin, pxu⟩, ⟨v, vin, pvx⟩⟩ := split x x hx hx
      exact xout (inInterval_convex vin uin (.inr pvx) (.inr pxu))

private theorem nodup_map_some {A : Type} {xs : List A} (nd : xs.Nodup) :
    (xs.map some).Nodup :=
  List.Pairwise.map some (fun _ _ ne eq => ne (Option.some.inj eq)) nd

private theorem before_map_some {A : Type} {u v : A} {xs : List A} (h : Before u v xs) :
    Before (some u) (some v) (xs.map some) := by
  induction xs with
  | nil => exact (ProtectedCut.before_nil u v h).elim
  | cons x xs ih =>
    rcases (ProtectedCut.before_cons u v x xs).mp h with ⟨rfl, hv⟩ | tail
    · exact (ProtectedCut.before_cons _ _ _ _).mpr (.inl ⟨rfl, List.mem_map_of_mem hv⟩)
    · exact (ProtectedCut.before_cons _ _ _ _).mpr (.inr (ih tail))

end SCC

section Completeness

variable {H M G : Type} [DecidableEq M] [DecidableEq H]

theorem matches_live (s : Sample H M G) {r : Interaction M G} {a b : H}
    (h : r.matches s a b = true) :
    a ≠ b ∧ s.live a = true ∧ s.live b = true := by
  simp only [Interaction.matches, Bool.and_eq_true, decide_eq_true_eq] at h
  grind

theorem selected_live (s : Sample H M G) (rows : List (Interaction M G))
    {a b : H} {k : Restriction} (h : k ∈ selected s rows a b) :
    a ≠ b ∧ s.live a = true ∧ s.live b = true := by
  obtain ⟨_, _, hm, _⟩ := (selected_iff s rows a b k).mp h
  exact matches_live s hm

theorem prior_live (s : Sample H M G) (rows : List (Interaction M G))
    {a b : H} (h : (lower s rows).prior a b) :
    a ≠ b ∧ s.live a = true ∧ s.live b = true := by
  rcases h with h | h
  · exact selected_live s rows h
  · obtain ⟨ne, lb, la⟩ := selected_live s rows h
    exact ⟨Ne.symm ne, la, lb⟩

theorem separate_live (s : Sample H M G) (rows : List (Interaction M G))
    {a b : H} (h : (lower s rows).separate a b) :
    a ≠ b ∧ s.live a = true ∧ s.live b = true :=
  selected_live s rows h

/-- No two calls in the same strongly connected component of `prior` are marked
    `separate`. -/
def NoSCCSeparate (s : Sample H M G) (rows : List (Interaction M G)) : Prop :=
  ∀ x y, SameSCC (lower s rows).prior x y → ¬ (lower s rows).separate x y

theorem satisfies_noSCCSeparate (s : Sample H M G) (rows : List (Interaction M G))
    {P : Type} {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies s rows owner q) : NoSCCSeparate s rows := by
  intro x y same sep
  have acc := (lower_iff s rows owner q).mpr sat
  have hxy : owner x = owner y ∨ Before (owner x) (owner y) q :=
    same.1.elim (fun e => .inl (congrArg owner e)) fun p =>
      (Grouping.map_path owner p).imp id fun qp =>
        qp.implies (t := fun u v => Before u v q) (fun _ _ _ => Selection.transitive nd) acc.2.2
  have hyx : owner y = owner x ∨ Before (owner y) (owner x) q :=
    same.2.elim (fun e => .inl (congrArg owner e)) fun p =>
      (Grouping.map_path owner p).imp id fun qp =>
        qp.implies (t := fun u v => Before u v q) (fun _ _ _ => Selection.transitive nd) acc.2.2
  have eq : owner x = owner y := by
    rcases hxy with h | bxy
    · exact h
    · rcases hyx with h | byx
      · exact h.symm
      · exact (before_asymm nd bxy byx).elim
  exact acc.2.1 x y sep eq

/-- **Exact Satisfiability Characterization.**
    A sample and row table (even with cyclic `SB` chains) admit a valid
    placement if and only if no `separate` clause lies inside a strongly
    connected component of `prior`. -/
theorem satisfiable_iff_no_scc_separate (s : Sample H M G) (rows : List (Interaction M G))
    (ids : List H) (covered : ∀ h, s.live h = true → h ∈ ids) :
    (∃ (owner : H → H) (q : List H), q.Nodup ∧ Satisfies s rows owner q) ↔
      NoSCCSeparate s rows := by
  constructor
  · rintro ⟨owner, q, nd, sat⟩
    exact satisfies_noSCCSeparate s rows nd sat
  · intro noSep
    let r := (lower s rows).prior
    have scope : ∀ a b, r a b → a ∈ ids ∧ b ∈ ids := fun a b h =>
      let live := prior_live s rows h
      ⟨covered a live.2.1, covered b live.2.2⟩
    let owner := sccOwner ids r
    obtain ⟨q, nd, memQ, ord⟩ := acyclic_order (ids.map owner)
      (quotient_inventory scope owner) (scc_quotient_acyclic ids scope)
    refine ⟨owner, q, nd, (lower_iff s rows owner q).mp ⟨?_, ?_, ord⟩⟩
    · intro h live
      exact (memQ _).mpr (List.mem_map_of_mem (covered h live))
    · intro x y sep eq
      exact noSep x y ((sccOwner_eq_iff ids scope x y).mp eq) sep

/-- **Constructive Witness for Non-Forbidden Positions.**
    If a sample is satisfiable (`NoSCCSeparate`) and `rows` does not imply a
    forbid on `(a, b)` at position `p`, then there exists a valid placement
    `(owner, q)` satisfying `rows` that places `(a, b)` in position `p`. -/
theorem not_impliesForbid_has_placement (s : Sample H M G) (rows : List (Interaction M G))
    (ids : List H) (covered : ∀ h, s.live h = true → h ∈ ids)
    (satOK : NoSCCSeparate s rows)
    {a b : H} (la : s.live a = true) (lb : s.live b = true) (ne : a ≠ b)
    {p : Position} (notForb : ¬ ImpliesForbid s rows a b p) :
    ∃ (owner : H → Option H) (q : List (Option H)),
      q.Nodup ∧ Satisfies s rows owner q ∧ At (owner a) (owner b) q p := by
  let r := (lower s rows).prior
  have scope : ∀ x y, r x y → x ∈ ids ∧ y ∈ ids := fun x y h =>
    let live := prior_live s rows h
    ⟨covered x live.2.1, covered y live.2.2⟩
  cases p with
  | forward =>
    let base := sccOwner ids r
    let owner : H → Option H := fun x => some (base x)
    let g := quotient r base
    have noBack : ¬ Weak g (base b) (base a) := by
      rintro (eq | path)
      · have same : SameSCC r b a := (sccOwner_eq_iff ids scope b a).mp eq
        exact notForb (same.1.resolve_left (Ne.symm ne))
      · exact notForb (scc_quotient_path ids scope path b a rfl rfl)
    have acy' : Acyclic (addEdge g (base a) (base b)) :=
      addEdge_acyclic (scc_quotient_acyclic ids scope) noBack
    have scope' : ∀ u v, addEdge g (base a) (base b) u v →
        u ∈ ids.map base ∧ v ∈ ids.map base := by
      rintro u v (e | ⟨rfl, rfl⟩)
      · exact quotient_inventory scope base u v e
      · exact ⟨List.mem_map_of_mem (covered a la), List.mem_map_of_mem (covered b lb)⟩
    obtain ⟨q0, nd0, mem0, ord0⟩ := acyclic_order (ids.map base) scope' acy'
    let q := q0.map some
    have nd : q.Nodup := nodup_map_some nd0
    refine ⟨owner, q, nd, (lower_iff s rows owner q).mp ⟨?_, ?_, ?_⟩, ?_⟩
    · intro h lh
      exact List.mem_map_of_mem ((mem0 _).mpr (List.mem_map_of_mem (covered h lh)))
    · intro x y sep eq
      exact satOK x y ((sccOwner_eq_iff ids scope x y).mp (Option.some.inj eq)) sep
    · rintro _ _ ⟨neP, x, y, rxy, rfl, rfl⟩
      have neB : base x ≠ base y := fun h => neP (congrArg some h)
      exact before_map_some (ord0 _ _ (.inl ⟨neB, x, y, rxy, rfl, rfl⟩))
    · exact before_map_some (ord0 _ _ (.inr ⟨rfl, rfl⟩))
  | reverse =>
    let base := sccOwner ids r
    let owner : H → Option H := fun x => some (base x)
    let g := quotient r base
    have noBack : ¬ Weak g (base a) (base b) := by
      rintro (eq | path)
      · have same : SameSCC r a b := (sccOwner_eq_iff ids scope a b).mp eq
        exact notForb (same.1.resolve_left ne)
      · exact notForb (scc_quotient_path ids scope path a b rfl rfl)
    have acy' : Acyclic (addEdge g (base b) (base a)) :=
      addEdge_acyclic (scc_quotient_acyclic ids scope) noBack
    have scope' : ∀ u v, addEdge g (base b) (base a) u v →
        u ∈ ids.map base ∧ v ∈ ids.map base := by
      rintro u v (e | ⟨rfl, rfl⟩)
      · exact quotient_inventory scope base u v e
      · exact ⟨List.mem_map_of_mem (covered b lb), List.mem_map_of_mem (covered a la)⟩
    obtain ⟨q0, nd0, mem0, ord0⟩ := acyclic_order (ids.map base) scope' acy'
    let q := q0.map some
    have nd : q.Nodup := nodup_map_some nd0
    refine ⟨owner, q, nd, (lower_iff s rows owner q).mp ⟨?_, ?_, ?_⟩, ?_⟩
    · intro h lh
      exact List.mem_map_of_mem ((mem0 _).mpr (List.mem_map_of_mem (covered h lh)))
    · intro x y sep eq
      exact satOK x y ((sccOwner_eq_iff ids scope x y).mp (Option.some.inj eq)) sep
    · rintro _ _ ⟨neP, x, y, rxy, rfl, rfl⟩
      have neB : base x ≠ base y := fun h => neP (congrArg some h)
      exact before_map_some (ord0 _ _ (.inl ⟨neB, x, y, rxy, rfl, rfl⟩))
    · exact before_map_some (ord0 _ _ (.inr ⟨rfl, rfl⟩))
  | joint =>
    let owner := jointOwner ids r a b
    obtain ⟨q, nd, memQ, ord⟩ := acyclic_order (ids.map owner)
      (quotient_inventory scope owner) (joint_quotient_acyclic ids scope a b)
    refine ⟨owner, q, nd, (lower_iff s rows owner q).mp ⟨?_, ?_, ord⟩, ?_⟩
    · intro h lh
      exact (memQ _).mpr (List.mem_map_of_mem (covered h lh))
    · intro x y sep eq
      cases hx : owner x with
      | none =>
        have hy : owner y = none := eq.symm.trans hx
        exact notForb ⟨x, y, (jointOwner_none_iff ids r a b x).mp hx,
          (jointOwner_none_iff ids r a b y).mp hy, sep⟩
      | some px =>
        have hy : owner y = some px := eq.symm.trans hx
        have hsx := ((jointOwner_some_iff ids r a b x px).mp hx).2
        have hsy := ((jointOwner_some_iff ids r a b y px).mp hy).2
        exact satOK x y ((sccOwner_eq_iff ids scope x y).mp (hsx.trans hsy.symm)) sep
    · change jointOwner ids r a b a = jointOwner ids r a b b
      rw [(jointOwner_none_iff ids r a b a).mpr (inInterval_left r a b),
          (jointOwner_none_iff ids r a b b).mpr (inInterval_right r a b)]

/-- **Exact Forbidding Completeness Theorem.**
    On any satisfiable sample with finite live inventory, `ImpliesForbid`
    captures *exactly* the positions excluded from every satisfying placement. -/
theorem impliesForbid_iff_no_placement (s : Sample H M G) (rows : List (Interaction M G))
    (ids : List H) (covered : ∀ h, s.live h = true → h ∈ ids)
    (satOK : NoSCCSeparate s rows)
    {a b : H} (la : s.live a = true) (lb : s.live b = true) (ne : a ≠ b) (p : Position) :
    ImpliesForbid s rows a b p ↔
      ∀ (owner : H → Option H) (q : List (Option H)),
        q.Nodup → Satisfies s rows owner q → ¬ At (owner a) (owner b) q p := by
  constructor
  · intro forb owner q nd sat atPos
    exact satisfies_not_impliesForbid s rows nd sat atPos forb
  · intro noPlace
    apply Classical.byContradiction
    intro notForb
    obtain ⟨owner, q, nd, sat, atPos⟩ :=
      not_impliesForbid_has_placement s rows ids covered satOK la lb ne notForb
    exact noPlace owner q nd sat atPos

/-- **Two-Way Bridge Characterization (Necessity + Sufficiency).**
    On any satisfiable `FootprintModel` with finite live inventory,
    `m.RowsCoverFootprints rows` holds if and only if every placement satisfying
    `rows` is footprint-supported. -/
theorem rowsCoverFootprints_iff_all_placements_supported {E K V T : Type} [LE T]
    (m : FootprintModel H M G E K V T) (rows : List (Interaction M G))
    (ids : List H) (covered : ∀ h, m.sample.live h = true → h ∈ ids)
    (satOK : NoSCCSeparate m.sample rows) :
    m.RowsCoverFootprints rows ↔
      ∀ (owner : H → Option H) (q : List (Option H)),
        q.Nodup → Satisfies m.sample rows owner q → m.PlacementSupported owner q := by
  constructor
  · intro cover owner q nd sat
    exact m.rows_support_placement cover nd sat
  · intro allSup ha hb la lb ne p unsup
    exact (impliesForbid_iff_no_placement m.sample rows ids covered satOK la lb ne p).mpr
      fun owner q nd sat atPos => unsup (allSup owner q nd sat ha hb la lb ne p atPos)

/-- **Sharpness / Missing-Row Witness Theorem.**
    Whenever a satisfiable row table fails `RowsCoverFootprints`, there exists a
    row-satisfying placement `(owner, q)` that places an interfering live pair
    in an unsupported position. -/
theorem missing_row_has_unsupported_placement {E K V T : Type} [LE T]
    (m : FootprintModel H M G E K V T) (rows : List (Interaction M G))
    (ids : List H) (covered : ∀ h, m.sample.live h = true → h ∈ ids)
    (satOK : NoSCCSeparate m.sample rows)
    (notCover : ¬ m.RowsCoverFootprints rows) :
    ∃ (owner : H → Option H) (q : List (Option H)),
      q.Nodup ∧ Satisfies m.sample rows owner q ∧ ¬ m.PlacementSupported owner q := by
  apply Classical.byContradiction
  intro noneBad
  apply notCover
  exact (rowsCoverFootprints_iff_all_placements_supported m rows ids covered satOK).mpr
    fun owner q nd sat => Classical.byContradiction fun bad => noneBad ⟨owner, q, nd, sat, bad⟩

end Completeness

section CanonicalRows

variable {H M G E K V T : Type} [LE T]

/-- Exact placement mask of positions supported by `m`'s footprints on `(a, b)`. -/
noncomputable def FootprintModel.supportMask (m : FootprintModel H M G E K V T)
    (a b : H) : Mask := by
  classical
  exact ⟨decide (m.Supports a b .joint),
         decide (m.Supports a b .forward),
         decide (m.Supports a b .reverse)⟩

theorem FootprintModel.supportMask_permits (m : FootprintModel H M G E K V T)
    (a b : H) (p : Position) :
    (m.supportMask a b).permits p = true ↔ m.Supports a b p := by
  classical
  cases p <;> simp [FootprintModel.supportMask, Mask.permits]

theorem FootprintModel.supportMask_swap (m : FootprintModel H M G E K V T) (a b : H) :
    (m.supportMask b a).swap = m.supportMask a b := by
  classical
  unfold FootprintModel.supportMask Mask.swap
  congr 1
  · exact decide_eq_decide.mpr (m.supports_joint_symm b a)
  · exact decide_eq_decide.mpr (m.supports_reverse_iff b a)
  · exact decide_eq_decide.mpr (m.supports_reverse_iff a b).symm

/-- Canonical sparse occurrence-level row table synthesized directly from a
    `FootprintModel`'s supported placement masks. -/
noncomputable def FootprintModel.canonicalRows (m : FootprintModel H M G E K V T)
    (ids : List H) : List (Interaction H Empty) :=
  OrderExport.sparse (OrderExport.emit ids fun a b => Mask.spell (m.supportMask a b))

theorem FootprintModel.canonicalRows_nonempty (m : FootprintModel H M G E K V T)
    (ids : List H) :
    ∀ r ∈ m.canonicalRows ids, r.restrictions ≠ [] := by
  intro r hr
  have ne := (List.mem_filter.mp hr).2
  simpa using ne

/-- Re-index `m` onto its canonical occurrence-labeled sample `OrderExport.sample ids cut`. -/
def FootprintModel.withCanonicalSample [DecidableEq H] (m : FootprintModel H M G E K V T)
    (ids : List H) (cut : H → Calendar.Cut)
    (sameLive : ∀ h, m.sample.live h = true ↔ h ∈ ids) :
    FootprintModel H H Empty E K V T where
  sample := OrderExport.sample ids cut
  R := m.R
  W := m.W
  step := m.step
  locality := m.locality
  phys := m.phys
  physNodup := m.physNodup
  stamp := m.stamp
  chronological := m.chronological
  callEvents := m.callEvents
  eventCall := m.eventCall
  callOwned := fun h lh e he =>
    m.callOwned h ((sameLive h).mpr (by simpa [OrderExport.sample] using lh)) e he
  callNodup := fun h lh =>
    m.callNodup h ((sameLive h).mpr (by simpa [OrderExport.sample] using lh))
  inventory := fun e => (m.inventory e).trans <|
    exists_congr fun h => and_congr_left fun _ => by
      simp [OrderExport.sample, sameLive h]
  callPublish := m.callPublish
  callDeadline := fun h lh e he =>
    m.callDeadline h ((sameLive h).mpr (by simpa [OrderExport.sample] using lh)) e he
  callInternal := fun h lh =>
    m.callInternal h ((sameLive h).mpr (by simpa [OrderExport.sample] using lh))
  jointOrder := m.jointOrder

theorem FootprintModel.canonical_lower_selected [DecidableEq H] (m : FootprintModel H M G E K V T)
    (ids : List H) (cut : H → Calendar.Cut) {a b : H}
    (ha : a ∈ ids) (hb : b ∈ ids) (ne : a ≠ b) (p : Position) :
    (Mask.lower (selected (OrderExport.sample ids cut) (m.canonicalRows ids) a b)).permits p =
      (m.supportMask a b).permits p := by
  have iffTrue :
      (Mask.lower (selected (OrderExport.sample ids cut) (m.canonicalRows ids) a b)).permits p = true ↔
        (m.supportMask a b).permits p = true := by
    rw [Mask.lower_exact, ← Mask.roundtrip (m.supportMask a b), Mask.lower_exact]
    refine forall_congr' fun k => imp_congr_left ?_
    simp only [canonicalRows, OrderExport.sparsify, OrderExport.produced, ha, hb, true_and]
    exact ⟨fun h => h.2, fun h => ⟨ne, h⟩⟩
  cases hl : (Mask.lower (selected (OrderExport.sample ids cut) (m.canonicalRows ids) a b)).permits p <;>
  cases hr : (m.supportMask a b).permits p <;> simp_all

theorem FootprintModel.canonicalRows_forbids_iff [DecidableEq H] (m : FootprintModel H M G E K V T)
    (ids : List H) (cut : H → Calendar.Cut) {a b : H}
    (ha : a ∈ ids) (hb : b ∈ ids) (ne : a ≠ b) (p : Position) :
    Forbids (OrderExport.sample ids cut) (m.canonicalRows ids) a b p ↔ ¬ m.Supports a b p := by
  unfold Forbids pairMask
  have h1 := m.canonical_lower_selected ids cut ha hb ne p
  have h2 : ((Mask.lower (selected (OrderExport.sample ids cut) (m.canonicalRows ids) b a)).swap).permits p =
      (m.supportMask a b).permits p := by
    rw [← m.supportMask_swap a b]
    cases p with
    | joint => exact m.canonical_lower_selected ids cut hb ha (Ne.symm ne) .joint
    | forward => exact m.canonical_lower_selected ids cut hb ha (Ne.symm ne) .reverse
    | reverse => exact m.canonical_lower_selected ids cut hb ha (Ne.symm ne) .forward
  have hm :
      ((Mask.lower (selected (OrderExport.sample ids cut) (m.canonicalRows ids) a b)).meet
        (Mask.lower (selected (OrderExport.sample ids cut) (m.canonicalRows ids) b a)).swap).permits p =
      (m.supportMask a b).permits p := by
    cases p <;> simp [Mask.meet, Mask.permits] at h1 h2 ⊢ <;> simp [h1, h2]
  rw [hm]
  cases h : (m.supportMask a b).permits p with
  | true =>
    simp [(m.supportMask_permits a b p).mp h]
  | false =>
    exact iff_of_true rfl fun hs =>
      Bool.noConfusion (((m.supportMask_permits a b p).mpr hs).symm.trans h)

/-- **Canonical Direct Soundness.**
    `canonicalRows` directly forbids every position `m`'s footprints cannot support. -/
theorem FootprintModel.canonicalRows_directCover [DecidableEq H] (m : FootprintModel H M G E K V T)
    (ids : List H) (cut : H → Calendar.Cut)
    (sameLive : ∀ h, m.sample.live h = true ↔ h ∈ ids) :
    (m.withCanonicalSample ids cut sameLive).DirectRowsCoverFootprints (m.canonicalRows ids) := by
  intro ha hb la lb ne p unsup
  have ha' : ha ∈ ids := by simpa [withCanonicalSample, OrderExport.sample] using la
  have hb' : hb ∈ ids := by simpa [withCanonicalSample, OrderExport.sample] using lb
  exact (m.canonicalRows_forbids_iff ids cut ha' hb' ne p).mpr unsup

/-- **Canonical Exactness Theorem.**
    A placement satisfies `m.canonicalRows ids` if and only if it lists every
    live call and is footprint-supported (`PlacementSupported`). -/
theorem FootprintModel.canonicalRows_exact [DecidableEq H] {P : Type} (m : FootprintModel H M G E K V T)
    (ids : List H) (cut : H → Calendar.Cut)
    (sameLive : ∀ h, m.sample.live h = true ↔ h ∈ ids)
    (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies (OrderExport.sample ids cut) (m.canonicalRows ids) owner q ↔
      (∀ h ∈ ids, owner h ∈ q) ∧ m.PlacementSupported owner q := by
  rw [satisfies_iff_not_forbids _ _ owner nd]
  constructor
  · rintro ⟨active, noForb⟩
    refine ⟨fun h hh => active h (by simp [OrderExport.sample, hh]),
      fun ha hb la lb ne p atPos => ?_⟩
    have ha' : ha ∈ ids := (sameLive ha).mp la
    have hb' : hb ∈ ids := (sameLive hb).mp lb
    have nf := noForb ha hb (by simp [OrderExport.sample, ha'])
      (by simp [OrderExport.sample, hb']) p atPos
    exact Classical.byContradiction fun unsup =>
      nf ((m.canonicalRows_forbids_iff ids cut ha' hb' ne p).mpr unsup)
  · rintro ⟨active, sup⟩
    refine ⟨fun h lh => active h (by simpa [OrderExport.sample] using lh),
      fun ha hb la lb p atPos hf => ?_⟩
    have ha' : ha ∈ ids := by simpa [OrderExport.sample] using la
    have hb' : hb ∈ ids := by simpa [OrderExport.sample] using lb
    have ne : ha ≠ hb := by
      rcases p with _ | _ | _
      · rcases (forbids_joint_iff ..).mp hf with h | h
        · exact (separate_live _ _ h).1
        · exact Ne.symm (separate_live _ _ h).1
      · exact Ne.symm (prior_live _ _ ((forbids_forward_iff ..).mp hf)).1
      · exact (prior_live _ _ ((forbids_reverse_iff ..).mp hf)).1
    exact ((m.canonicalRows_forbids_iff ids cut ha' hb' ne p).mp hf)
      (sup ha hb ((sameLive ha).mpr ha') ((sameLive hb).mpr hb') ne p atPos)

/-- **Canonical Principality Theorem.**
    Every sound row set `rows` (with `m.RowsCoverFootprints rows`) refines
    `m.canonicalRows ids`: no sound row table admits any placement that
    `canonicalRows` rejects. -/
theorem FootprintModel.canonicalRows_principal [DecidableEq M] [DecidableEq H] {P : Type}
    (m : FootprintModel H M G E K V T)
    (ids : List H) (cut : H → Calendar.Cut)
    (sameLive : ∀ h, m.sample.live h = true ↔ h ∈ ids)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q) :
    Satisfies (OrderExport.sample ids cut) (m.canonicalRows ids) owner q :=
  (m.canonicalRows_exact ids cut sameLive owner nd).mpr
    ⟨fun h hh => sat.1 h ((sameLive h).mpr hh), m.rows_support_placement cover nd sat⟩

end CanonicalRows

end Multicycle.Annotations
#audit_multicycle
