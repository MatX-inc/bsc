import Examples

/-! Choose a logical order for a finite sample with fixed source owners.
The preference list breaks ties. Only the supplied strict edges and
applicable rows constrain the answer. The original checker has the last
word, including when the graph has no remaining source vertex. -/

namespace Multicycle.Annotations.RowOrder
open ProtectedCut (Before before_cons before_filter before_asymm before_total)
open PrincipalSource (pair_members pairs)

variable {P H M G : Type}

def Respects (edges : List (P × P)) (q : List P) : Prop :=
  ∀ e ∈ edges, Before e.1 e.2 q

variable [DecidableEq P]

private def ready (edges : List (P × P)) (p : P) : Bool :=
  edges.all fun e => decide (e.2 ≠ p)

private def dropSource (edges : List (P × P)) (p : P) :=
  edges.filter fun e => decide (e.1 ≠ p)

private def sort : Nat → List P → List (P × P) → List P
  | 0, ps, _ => ps
  | fuel+1, ps, edges =>
    match ps.find? (ready edges) with
    | none => ps
    | some p => p :: sort fuel (ps.erase p) (dropSource edges p)

private theorem perm (fuel : Nat) (ps : List P) (edges : List (P × P)) :
    (sort fuel ps edges).Perm ps := by
  induction fuel generalizing ps edges with
  | zero => exact List.Perm.refl _
  | succ n ih =>
    rw [sort]
    split
    · exact List.Perm.refl _
    · rename_i p pick
      exact ((ih _ _).cons p).trans (List.perm_cons_erase (List.mem_of_find?_eq_some pick)).symm

private theorem head_ready {p : P} {ps : List P} {edges : List (P × P)}
    (nd : (p :: ps).Nodup) (ok : Respects edges (p :: ps)) : ready edges p = true := by
  apply List.all_eq_true.mpr
  intro e mem
  apply decide_eq_true
  intro eq
  have tail : e.2 ∈ ps := ((before_cons ..).mp (ok e mem)).elim And.right
    (fun h => (pair_members h).2)
  exact (List.nodup_cons.mp nd).1 (eq ▸ tail)

private theorem remove_ready {q : List P} {edges : List (P × P)} {p : P}
    (nd : q.Nodup) (ok : Respects edges q) (free : ready edges p = true) :
    Respects (dropSource edges p) (q.erase p) := by
  intro e mem
  obtain ⟨orig, other⟩ := List.mem_filter.mp mem
  have out : e.1 ≠ p := of_decide_eq_true other
  have inc : e.2 ≠ p := of_decide_eq_true (List.all_eq_true.mp free e orig)
  rw [nd.erase_eq_filter, before_filter]
  exact ⟨by simp [out], by simp [inc], ok e orig⟩

/-- Any ready vertex can go first. Deleting it from an arbitrary
witness leaves a witness for the remaining graph. -/
private theorem complete {q ps : List P} {edges : List (P × P)} (fuel : Nat)
    (bound : ps.length ≤ fuel) (same : q.Perm ps) (nd : q.Nodup) (ok : Respects edges q) :
    Respects edges (sort fuel ps edges) := by
  induction fuel generalizing ps q edges with
  | zero =>
    have emp : ps = [] := List.eq_nil_of_length_eq_zero (by omega)
    subst ps
    have := List.eq_nil_of_length_eq_zero same.length_eq
    subst q
    exact ok
  | succ n ih =>
    rw [sort]
    split
    · rename_i missing
      cases q with
      | nil =>
        have := List.eq_nil_of_length_eq_zero same.length_eq.symm
        subst ps
        exact ok
      | cons p qs =>
        exact False.elim (List.find?_eq_none.mp missing _ (same.subset List.mem_cons_self)
          (head_ready nd ok))
    · rename_i p pick
      have free := List.find?_some pick
      have tail := ih (by rw [List.length_erase_of_mem (List.mem_of_find?_eq_some pick)]; omega)
        (same.erase p) (nd.erase p) (remove_ready nd ok free)
      intro e mem
      rw [before_cons]
      by_cases out : e.1 = p
      · have inc : e.2 ≠ p := of_decide_eq_true (List.all_eq_true.mp free e mem)
        exact .inl ⟨out, (perm _ _ _).mem_iff.mpr ((List.mem_erase_of_ne inc).mpr
          (same.subset (pair_members (ok e mem)).2))⟩
      · exact .inr (tail e (List.mem_filter.mpr ⟨mem, decide_eq_true out⟩))

private theorem stable {ps : List P} {edges : List (P × P)}
    (nd : ps.Nodup) (ok : Respects edges ps) : sort ps.length ps edges = ps := by
  induction ps generalizing edges with
  | nil => rfl
  | cons p ps ih =>
    have free := head_ready nd ok
    have rest := remove_ready nd ok free
    simp only [List.erase_cons_head] at rest
    rw [List.length_cons, sort, List.find?_cons_of_pos free]
    simp only [List.erase_cons_head, ih (List.nodup_cons.mp nd).2 rest]

/-- Inside an owner, before adds no edge. A violated separation produces
a self-loop so that a scheduler cannot repair it by permuting owners. -/
private def demand (a b : P) : Restriction → List (P × P)
  | .before => if a = b then [] else [(a,b)]
  | .after => if a = b then [] else [(b,a)]
  | .separate => if a = b then [(a,a)] else []

private theorem demand_iff {q : List P} (nd : q.Nodup) (a b : P) (k : Restriction) :
    Respects (demand a b k) q ↔ Holds a b q k := by
  have noSelf (p : P) : ¬ Before p p q := fun h => before_asymm nd h h
  cases k <;> by_cases eq : a = b <;> simp [Respects, demand, Holds, eq, noSelf]

omit [DecidableEq P] in
private theorem respects_flatMap {α : Type} {xs : List α} {f : α → List (P × P)} {q : List P} :
    Respects (xs.flatMap f) q ↔ ∀ x ∈ xs, Respects (f x) q := List.forall_mem_flatMap

variable [DecidableEq M] [DecidableEq H]
    (s : Sample H M G) (rows : List (Interaction M G)) (ids : List H) (owner : H → P)

def edges : List (P × P) :=
  ids.flatMap fun a => ids.flatMap fun b =>
    (selected s rows a b).flatMap (demand (owner a) (owner b))

private theorem checked_iff (q : List P) :
    check s rows ids owner q = true ↔ q.Nodup ∧
      (∀ a ∈ ids, s.live a = true → owner a ∈ q) ∧ Respects (edges s rows ids owner) q := by
  simp only [check, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, Bool.or_eq_true,
    Bool.not_eq_true', obeys_iff, and_assoc]
  apply and_congr_right
  intro nd
  simp only [edges, respects_flatMap, demand_iff nd]
  refine and_congr ?_ Iff.rfl
  constructor
  · intro all a ha live
    exact (all a ha).resolve_left (by simp [live])
  · intro all a ha
    cases h : s.live a with
    | false => exact .inl rfl
    | true => exact .inr (all a ha h)

variable (priority : List P) (required : List (P × P))

def Admits (q : List P) : Prop :=
  q.Perm priority ∧ check s rows ids owner q = true ∧ Respects required q

def infer : Option (List P) :=
  let q := sort priority.length priority (required ++ edges s rows ids owner)
  if check s rows ids owner q && required.all (fun e => decide (e ∈ pairs q)) then some q else none

theorem infer_sound {q : List P} (found : infer s rows ids owner priority required = some q) :
    Admits s rows ids owner priority required q := by
  dsimp only [infer] at found
  split at found
  · rename_i pass
    cases found
    obtain ⟨checked, extra⟩ := Bool.and_eq_true_iff.mp pass
    exact ⟨perm _ _ _, checked, fun e mem => by
      simpa [Before] using List.all_eq_true.mp extra e mem⟩
  · contradiction

theorem infer_iff : (infer s rows ids owner priority required).isSome = true ↔
    ∃ q, Admits s rows ids owner priority required q := by
  constructor
  · intro got
    obtain ⟨q, hq⟩ := Option.isSome_iff_exists.mp got
    exact ⟨q, infer_sound _ _ _ _ _ _ hq⟩
  · rintro ⟨q, same, checked, extra⟩
    obtain ⟨nd, covered, rowsOk⟩ := (checked_iff _ _ _ _ q).mp checked
    have graph : Respects (required ++ edges s rows ids owner) q :=
      List.forall_mem_append.mpr ⟨extra, rowsOk⟩
    let result := sort priority.length priority (required ++ edges s rows ids owner)
    have sorted : Respects (required ++ edges s rows ids owner) result :=
      complete _ (Nat.le_refl _) same nd graph
    have reorder : q.Perm result := same.trans (perm _ _ _).symm
    have pass : check s rows ids owner result = true :=
      (checked_iff _ _ _ _ _).mpr ⟨reorder.nodup_iff.mp nd, fun i hi live =>
        reorder.subset (covered i hi live), (List.forall_mem_append.mp sorted).2⟩
    have more : required.all (fun e => decide (e ∈ pairs result)) = true :=
      List.all_eq_true.mpr fun e he => decide_eq_true ((List.forall_mem_append.mp sorted).1 e he)
    unfold result at pass more
    simp [infer, pass, more]

theorem keep_priority (ok : check s rows ids owner priority = true)
    (extra : Respects required priority) : infer s rows ids owner priority required = some priority := by
  obtain ⟨nd, _, rowsOk⟩ := (checked_iff _ _ _ _ _).mp ok
  have graph : Respects (required ++ edges s rows ids owner) priority :=
    List.forall_mem_append.mpr ⟨extra, rowsOk⟩
  have more : required.all (fun e => decide (e ∈ pairs priority)) = true :=
    List.all_eq_true.mpr fun e he => decide_eq_true (extra e he)
  simp [infer, stable nd graph, ok, more]

/-- Ask whether one more strict precedence is possible, keeping every
other choice available. The successful search supplies a witness. -/
theorem can_precede_iff (a b : P) :
    (infer s rows ids owner priority ((a,b) :: required)).isSome = true ↔
      ∃ q, Admits s rows ids owner priority required q ∧ Before a b q := by
  rw [infer_iff]
  simp only [Admits, Respects, List.forall_mem_cons]
  exact exists_congr fun _ => by grind

/-- Once feasibility is established, a comparison is forced exactly
when the opposite edge would leave no legal order. -/
theorem forced_iff {a b : P} (ne : a ≠ b) (ha : a ∈ priority) (hb : b ∈ priority) :
    (infer s rows ids owner priority ((b,a) :: required)).isSome = false ↔
      ∀ q, Admits s rows ids owner priority required q → Before a b q := by
  rw [← Bool.not_eq_true, can_precede_iff]
  constructor
  · intro no q ok
    exact (before_total ne (ok.1.mem_iff.mpr ha) (ok.1.mem_iff.mpr hb)).resolve_right
      (fun rev => no ⟨q, ok, rev⟩)
  · rintro all ⟨q, ok, rev⟩
    exact before_asymm ((checked_iff _ _ _ _ _).mp ok.2.1).1 (all q ok) rev

variable (others : List (Sample H M G))

/-- One observable decision, several possible underlying samples. The
inventory covers their union. Combine public consequences after each
sample has selected its own applicable rows. -/
def common : Option (List P) :=
  let more := others.flatMap fun t => edges t rows ids owner
  (infer s rows ids owner priority (required ++ more)).filter fun q =>
    others.all fun t => check t rows ids owner q

def CommonOrder (q : List P) : Prop :=
  q.Perm priority ∧ Respects required q ∧
    ∀ t ∈ s :: others, check t rows ids owner q = true

theorem common_sound {q : List P}
    (found : common s rows ids owner priority required others = some q) :
    CommonOrder s rows ids owner priority required others q := by
  obtain ⟨chosen, rest⟩ := Option.filter_eq_some_iff.mp found
  obtain ⟨same, checked, all⟩ := infer_sound _ _ _ _ _ _ chosen
  exact ⟨same, (List.forall_mem_append.mp all).1,
    List.forall_mem_cons.mpr ⟨checked, List.all_eq_true.mp rest⟩⟩

/-- In particular, separate successful searches for each hidden sample
are insufficient. A single order must pass all of their checks. -/
theorem common_iff : (common s rows ids owner priority required others).isSome = true ↔
    ∃ q, CommonOrder s rows ids owner priority required others q := by
  constructor
  · intro got
    obtain ⟨q, hq⟩ := Option.isSome_iff_exists.mp got
    exact ⟨q, common_sound _ _ _ _ _ _ _ hq⟩
  · rintro ⟨q, same, extra, all⟩
    obtain ⟨base, rest⟩ := List.forall_mem_cons.mp all
    let more := others.flatMap fun t => edges t rows ids owner
    have graph : Respects (required ++ more) q :=
      List.forall_mem_append.mpr ⟨extra, respects_flatMap.mpr fun t ht =>
        ((checked_iff _ _ _ _ _).mp (rest t ht)).2.2⟩
    have possible := (infer_iff s rows ids owner priority (required ++ more)).mpr
      ⟨q, same, base, graph⟩
    obtain ⟨order, chosen⟩ := Option.isSome_iff_exists.mp possible
    obtain ⟨perm', pass, valid⟩ := infer_sound _ _ _ _ _ _ chosen
    have reorder := same.trans perm'.symm
    refine Option.isSome_iff_exists.mpr ⟨order, Option.filter_eq_some_iff.mpr
      ⟨chosen, List.all_eq_true.mpr ?_⟩⟩
    intro t ht
    obtain ⟨_, cover, _⟩ := (checked_iff _ _ _ _ _).mp (rest t ht)
    exact (checked_iff _ _ _ _ _).mpr ⟨((checked_iff _ _ _ _ _).mp pass).1,
      fun i hi live => reorder.subset (cover i hi live),
      respects_flatMap.mp (List.forall_mem_append.mp valid).2 t ht⟩

end Multicycle.Annotations.RowOrder
#audit_multicycle
