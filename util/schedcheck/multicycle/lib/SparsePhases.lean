import SparseChildren

namespace Multicycle.SparseSchedule

open PublicInteractions

structure Launch (M A : Type) where
  method : M
  arg : A
  start : Nat

/-- A finite fixed placement for each call site in this specialization. -/
structure TimedSite (C A B : Type) (span : Nat) where
  phase : Fin span
  site : Site C A B

def phaseBody (body : M → List (TimedSite C A B span)) (key : M × Fin span) :
    List (Site C A B) :=
  ((body key.1).filter (fun s => decide (s.phase = key.2))).map TimedSite.site

/-- Only the public method, argument and elapsed phase are visible to the parent. -/
def presented (span t : Nat) (l : Launch M A) : Option ((M × Fin span) × A) :=
  if l.start ≤ t then
    if h : t - l.start < span then some ((l.method,⟨t-l.start,h⟩),l.arg)
    else none
  else none

/-- Independent reference semantics: a site contributes iff its absolute
    scheduled clock is t. Site order and atomic-owner grouping are preserved. -/
def actual (t : Nat) (body : M → List (TimedSite C A B span)) (l : Launch M A) :
    List (C × B) :=
  ((body l.method).filter (fun s => decide (l.start + s.phase.val = t))).map
    (fun s => callAt l.arg s.site)

private theorem one_launch (body : M → List (TimedSite C A B span))
    (l : Launch M A) (t : Nat) :
    (presented span t l).toList.flatMap (calls (phaseBody body)) = actual t body l := by
  unfold presented
  split
  next started =>
    split
    next inside =>
      simp only [Option.toList_some,List.flatMap_cons,List.flatMap_nil,List.append_nil,calls,
        phaseBody,actual,List.map_map,Function.comp_def]
      congr 2
      funext s
      exact decide_eq_decide.mpr (by rw [Fin.ext_iff]; simp; omega)
    next outside =>
      simp only [Option.toList_none,List.flatMap_nil,actual]
      have empty : ∀ s : TimedSite C A B span, l.start + s.phase.val ≠ t := by
        intro s; have := s.phase.isLt; omega
      simp [empty]
  next early =>
    simp only [Option.toList_none,List.flatMap_nil,actual]
    have empty : ∀ s : TimedSite C A B span, l.start + s.phase.val ≠ t := by intro s; omega
    simp [empty]

private theorem owner_expand (body : M → List (TimedSite C A B span))
    (owner : List (Launch M A)) (t : Nat) :
    (owner.filterMap (presented span t)).flatMap (calls (phaseBody body)) =
    owner.flatMap (actual t body) := by
  induction owner with
  | nil => rfl
  | cons l ls ih =>
    have eq := one_launch body l t
    cases h : presented span t l <;> simp [h] at eq ⊢ <;> simp [eq,ih]

/-- Equivalent clock-by-clock judgments for every supplied launch history.
    A child checks its primitive contract at each supplied clock, including idle
    clocks with mandatory calls. The client checks exported method/phase rows. -/
theorem phased_native_exact {M C A B : Type} [DecidableEq M] [DecidableEq C] [DecidableEq B]
    (a : Modular.Ann C) (methods : List C) (complete : ∀ m, a.alwaysEn m = true → m ∈ methods)
    (span : Nat) (body : M → List (TimedSite C A B span))
    (keys : List (M × Fin span)) (full : ∀ k, k ∈ keys)
    (owners : List (List (Launch M A))) (t : Nat) :
    (((fromNative (V := B) a methods).lift (phaseBody body)).export keys).check
        (owners.map (fun owner => owner.filterMap (presented span t))) = true ↔
      Modular.Legal a (owners.map (fun owner => owner.flatMap (actual t body))) := by
  rw [export_native_exact _ _ complete _ _ full]
  simp only [expand,List.map_map,Function.comp_def,owner_expand]

namespace Example

private def exclusive : Modular.Ann Unit where
  prec _ _ := false
  sbr _ _ := false
  conf _ _ := true
  share _ := false
  hasEn _ := true
  alwaysEn _ := false
  alwaysRdy _ := true

/-- The same two-port source, specialized at any delay d (including zero). -/
private def uses (d : Nat) : Bool → List (TimedSite Unit Unit Unit (d+1))
  | false => [⟨⟨0,by omega⟩,((),id)⟩]
  | true => [⟨⟨d,by omega⟩,((),id)⟩]

private def requests (left right : Nat) : List (List (Launch Bool Unit)) :=
  [[⟨false,(),left⟩],[⟨true,(),right⟩]]

theorem offset_collision (d left right t : Nat) (keys : List (Bool × Fin (d+1)))
    (full : ∀ k, k ∈ keys) :
    (((fromNative (V := Unit) exclusive [()]).lift (phaseBody (uses d))).export keys).check
      ((requests left right).map (fun owner => owner.filterMap (presented (d+1) t))) = true ↔
      ¬ (left = t ∧ right + d = t) := by
  have complete : ∀ c, exclusive.alwaysEn c = true → c ∈ [()] := by simp [exclusive]
  rw [phased_native_exact _ _ complete _ _ _ full,← native_exact,
    ← nativeTable_meaning exclusive [()] complete,← Table.check_exact]
  by_cases l : left = t <;> by_cases r : right+d = t <;>
    simp [requests,actual,uses,callAt,l,r,exclusive,nativeTable,Table.check,checkPairs,
      Modular.Ann.Follow,Modular.Ann.Group]

end Example

end Multicycle.SparseSchedule

#audit_multicycle
