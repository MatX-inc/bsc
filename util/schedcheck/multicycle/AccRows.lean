import RowFootprintExamples
import MethodRows

/-! From a finite set of calls to the accumulator's public methods.
The timing of interfering events determines the two strict orders.
The public interface also excludes a reset in the same owner as a mac.
Keep this grouping requirement distinct from the physical timestamps. -/

open Multicycle.Annotations Multicycle.PrincipalSource
namespace Schedcheck.Multicycle

structure Inventory {H M G : Type} (s : Sample H M G) where
  ids : List H
  unique : ids.Nodup
  full : ∀ h, s.live h = true ↔ h ∈ ids

namespace Inventory
variable {H M G E : Type} {s : Sample H M G} (i : Inventory s)
  (events : H → List E) (stamp : E → CutTime)

/-- Tie order within a tick has no bearing on footprint support. -/
def trace := (i.ids.flatMap events).mergeSort (fun a b => decide (stamp a ≤ stamp b))

theorem chronological : (i.trace events stamp).Pairwise (fun a b => stamp a ≤ stamp b) := by
  have sorted := List.pairwise_mergeSort (le := fun a b => decide (stamp a ≤ stamp b))
    (fun _ _ _ h g => decide_eq_true (CutTime.le_trans (of_decide_eq_true h) (of_decide_eq_true g)))
    (fun a b => by simp only [Bool.or_eq_true, decide_eq_true_eq]; exact CutTime.le_total _ _)
    (i.ids.flatMap events)
  exact sorted.imp (fun h => of_decide_eq_true h)

theorem mem_trace (e : E) :
    e ∈ i.trace events stamp ↔ ∃ h, s.live h = true ∧ e ∈ events h := by
  simp only [trace, List.mem_mergeSort, List.mem_flatMap, i.full]

theorem nodup (call : E → H) (one : ∀ h, (events h).Nodup)
    (owned : ∀ h, ∀ e ∈ events h, call e = h) : (i.trace events stamp).Nodup := by
  apply (List.mergeSort_perm _ _).nodup_iff.mpr
  apply List.pairwise_flatMap.mpr
  refine ⟨fun h _ => one h, i.unique.imp ?_⟩
  intro a b ne e ha f hb eq
  subst f
  exact ne ((owned a e ha).symm.trans (owned b e hb))

end Inventory

namespace AccRows
open Contract_Acc (Method)
open RowFootprintExamples

variable {H P : Type} [DecidableEq H] {s : Sample H Method String}
  (i : Inventory s) (delta : H → Nat)

def physical :=
  accModel s delta (i.trace (accEvents s) (accStamp s))
    (i.nodup _ _ Prod.fst (by intro h; cases m : s.method h <;> simp [accEvents, m])
      (by
        intro h e he
        cases m : s.method h <;> simp [accEvents, m] at he <;> rcases he with rfl | rfl <;> rfl))
    (i.chronological _ _) (i.mem_trace _ _)

theorem physical_cover :
    (physical i delta).DirectRowsCoverFootprints Contract_Acc.contract.rows :=
  acc_rows_cover_footprints s delta _ _ _ _

/-- With only chronological joint order, mixed owners are prohibited
at the two write collisions. At lags 1 through 3 the two directions
are both banned, so only a joint owner survives. -/
def physicalRows : List (Interaction Method String) := [
  { lhs := [.m_mac], rhs := [.m_mac], restrictions := [.before,.after,.separate] },
  { lhs := [.m_mac], rhs := [.m_mac], restrictions := [.before], lag := ⟨some 1, none⟩ },
  { lhs := [.m_mac], rhs := [.m_clear], restrictions := [.before], lag := ⟨some 0, none⟩ },
  { lhs := [.m_mac], rhs := [.m_clear], restrictions := [.after], lag := ⟨none, some 4⟩ },
  { lhs := [.m_mac], rhs := [.m_clear], restrictions := [.separate] },
  { lhs := [.m_mac], rhs := [.m_clear], restrictions := [.separate], lag := .atCycle 4 },
  { lhs := [.m_clear], rhs := [.m_clear], restrictions := [.before,.after,.separate] },
  { lhs := [.m_clear], rhs := [.m_clear], restrictions := [.before], lag := ⟨some 1, none⟩ }]

def rows (separateReset : Bool) :=
  if separateReset then Contract_Acc.contract.rows else physicalRows

def permits (separateReset : Bool) (k : MethodRows.Key Method) : Position → Prop
  | .forward => 0 < k.2.2 ∧ (k.1 = .m_mac → k.2.1 = .m_clear → 4 < k.2.2)
  | .reverse => k.2.2 < 0 ∧ (k.1 = .m_clear → k.2.1 = .m_mac → k.2.2 < -4)
  | .joint => k.2.2 ≠ 0 ∧
      (k.1 = .m_mac → k.2.1 = .m_clear → separateReset = false ∧ k.2.2 ≠ 4) ∧
      (k.1 = .m_clear → k.2.1 = .m_mac → separateReset = false ∧ k.2.2 ≠ -4)

instance (separateReset : Bool) (k : MethodRows.Key Method) (p : Position) :
    Decidable (permits separateReset k p) := by
  cases p <;> unfold permits <;> infer_instance

/-- Evaluate the proved support test once per ordered pair of calls.
The table is independent of payloads and of any proposed owner order. -/
def project (separateReset : Bool) :=
  MethodRows.synthesize s i.ids fun a b p => decide (permits separateReset (MethodRows.key s a b) p)

theorem bans (separateReset : Bool) {a b : H}
    (la : s.live a = true) (lb : s.live b = true) (ne : a ≠ b) (p : Position) :
    Forbids s (rows separateReset) a b p ↔ ¬ permits separateReset (MethodRows.key s a b) p := by
  cases separateReset <;> cases p <;>
    simp only [forbids_joint_iff, forbids_forward_iff, forbids_reverse_iff, lower,
      selected_iff, rows, Bool.false_eq_true, ite_false, ite_true, Contract_Acc.contract,
      physicalRows] <;>
    cases ma : s.method a <;> cases mb : s.method b <;>
    simp [Interaction.matches, ma, mb, la, lb, ne, Ne.symm ne, Span.atCycle,
      Span.any, Span.contains, Option.all, CalendarSyntax.Guard.eval, permits,
      MethodRows.key, Multicycle.Calendar.lag] <;> grind

omit [DecidableEq H] in
private theorem front (s : Sample H Method String) (a : H) :
    (a,false) ∈ accEvents s a ∧
    accStamp s (a,false) = ⟨(s.accept a).cycle, 0⟩ ∧
    accW s (a,false) (.inl false) := by
  cases h : s.method a <;> simp [accEvents, accStamp, accW, h]

omit [DecidableEq H] in
private theorem fronts (s : Sample H Method String) (a b : H) :
    Interferes (accR s) (accW s) (a,false) (b,false) :=
  .inl ⟨_, (front s a).2.2, .inr (front s b).2.2⟩

omit [DecidableEq H] in
private theorem back {a b : H} (ma : s.method a = .m_mac) (mb : s.method b = .m_clear) :
    (a,true) ∈ accEvents s a ∧
    accStamp s (a,true) = ⟨((s.accept a).cycle + 4 : Nat), 0⟩ ∧
    Interferes (accR s) (accW s) (a,true) (b,false) := by
  refine ⟨by simp [accEvents, ma], by simp [accStamp, ma], ?_⟩
  exact .inl ⟨.inl true, by simp [accW, ma], .inr (by simp [accW, mb])⟩

private theorem le_zero (x y : Int) :
    (⟨x,0⟩ : CutTime) ≤ ⟨y,0⟩ ↔ x ≤ y := by
  change (x < y ∨ (x = y ∧ (0 : Int) ≤ 0)) ↔ _
  omega

private theorem strict {a b : H} (ok : (physical i delta).Supports a b .forward) :
    (s.accept a).cycle < (s.accept b).cycle ∧
      (s.method a = .m_mac → s.method b = .m_clear →
        (s.accept a).cycle + 4 < (s.accept b).cycle) := by
  have lt (e : AccEv H) (mem : e ∈ accEvents s a)
      (dep : Interferes (accR s) (accW s) e (b,false)) :
      ¬ accStamp s (b,false) ≤ accStamp s e :=
    (ok e mem _ (front s b).1 dep).1
  constructor
  · have h := lt _ (front s a).1 (fronts s a b)
    rw [(front s a).2.1, (front s b).2.1, le_zero] at h
    omega
  · intro ma mb
    obtain ⟨mem, stamp, dep⟩ := back ma mb
    have h := lt _ mem dep
    rw [stamp, (front s b).2.1, le_zero] at h
    omega

private theorem distinct {a b : H} (ok : (physical i delta).Supports a b .joint) :
    (s.accept a).cycle ≠ (s.accept b).cycle ∧
      (s.method a = .m_mac → s.method b = .m_clear →
        (s.accept a).cycle + 4 ≠ (s.accept b).cycle) := by
  have diff (e : AccEv H) (mem : e ∈ accEvents s a)
      (dep : Interferes (accR s) (accW s) e (b,false)) :
      accStamp s e ≠ accStamp s (b,false) := by
    obtain ⟨ord, ab, ba⟩ := ok e mem _ (front s b).1 dep
    intro eq
    exact ord.elim (fun h => ab h (by change accStamp s _ ≤ accStamp s _; rw [eq]; exact CutTime.le_refl _))
      (fun h => ba h (by change accStamp s _ ≤ accStamp s _; rw [eq]; exact CutTime.le_refl _))
  constructor
  · have h := diff _ (front s a).1 (fronts s a b)
    rw [(front s a).2.1, (front s b).2.1] at h
    exact fun eq => h (by rw [eq])
  · intro ma mb
    obtain ⟨mem, stamp, dep⟩ := back ma mb
    have h := diff _ mem dep
    rw [stamp, (front s b).2.1] at h
    exact fun eq => h (by rw [eq])

/-- For the physical model, a mixed pair may share one owner if
neither accumulator write coincides with the clear. -/
private theorem mixed {a b : H} (ma : s.method a = .m_mac) (mb : s.method b = .m_clear)
    (early : (s.accept a).cycle ≠ (s.accept b).cycle)
    (late : (s.accept a).cycle + 4 ≠ (s.accept b).cycle) :
    (physical i delta).Supports a b .joint := by
  intro e he f hf _
  change e ∈ accEvents s a at he
  change f ∈ accEvents s b at hf
  simp [accEvents, ma, mb] at he hf
  subst f
  refine ⟨?_, id, id⟩
  change ¬ accStamp s _ ≤ accStamp s _ ∨ ¬ accStamp s _ ≤ accStamp s _
  rcases he with rfl | rfl <;> simp only [accStamp, ma, mb, le_zero] <;> omega

theorem physical_iff {a b : H} (la : s.live a = true) (lb : s.live b = true)
    (ne : a ≠ b) (p : Position) :
    (physical i delta).Supports a b p ↔ permits false (MethodRows.key s a b) p := by
  constructor
  · intro ok
    cases p with
    | forward =>
      obtain ⟨lt, bound⟩ := strict i delta ok
      simp only [permits, MethodRows.key, Multicycle.Calendar.lag]
      exact ⟨by omega, fun ma mb => by have := bound ma mb; omega⟩
    | reverse =>
      obtain ⟨lt, bound⟩ := strict i delta (((physical i delta).supports_reverse_iff a b).mp ok)
      simp only [permits, MethodRows.key, Multicycle.Calendar.lag]
      exact ⟨by omega, fun ma mb => by have := bound mb ma; omega⟩
    | joint =>
      obtain ⟨diff, ab⟩ := distinct i delta ok
      have ba := (distinct i delta (((physical i delta).supports_joint_symm a b).mp ok)).2
      simp only [permits, MethodRows.key, Multicycle.Calendar.lag]
      exact ⟨by omega, fun ma mb => ⟨trivial, by have := ab ma mb; omega⟩,
        fun ma mb => ⟨trivial, by have := ba mb ma; omega⟩⟩
  · intro ok
    have enough (pass : permits true (MethodRows.key s a b) p) :
        (physical i delta).Supports a b p :=
      Classical.byContradiction fun bad => (bans true la lb ne p).mp
        (physical_cover i delta a b la lb ne p bad) pass
    cases p with
    | forward | reverse => exact enough ok
    | joint =>
      simp only [permits, MethodRows.key, Multicycle.Calendar.lag] at ok enough
      cases ma : s.method a <;> cases mb : s.method b
      · exact enough (by simp [ma, mb, ok.1])
      · have late := (ok.2.1 ma mb).2
        exact mixed i delta ma mb (by omega) (by omega)
      · have late := (ok.2.2 ma mb).2
        exact ((physical i delta).supports_joint_symm a b).mpr
          (mixed i delta mb ma (by omega) (by omega))
      · exact enough (by simp [ma, mb, ok.1])

/-- The optional interface rule disallows an intra-owner order between
a clear and a mac. No event, access, timestamp or transition changes. -/
def model (separateReset : Bool) :=
  let m := physical i delta
  { m with jointOrder := if separateReset then
      fun e f => s.method e.1 = s.method f.1 ∧ m.jointOrder e f
    else m.jointOrder }

theorem joint_iff {a b : H} (la : s.live a = true) (lb : s.live b = true) :
    (model i delta true).Supports a b .joint ↔
      (physical i delta).Supports a b .joint ∧ s.method a = s.method b := by
  let m := physical i delta
  have same {e f : AccEv H} (he : e ∈ m.callEvents a) (hf : f ∈ m.callEvents b)
      (eq : s.method a = s.method b) : s.method e.1 = s.method f.1 := by
    have l : e.1 = a := m.callOwned a la e he
    have r : f.1 = b := m.callOwned b lb f hf
    rw [l,r,eq]
  constructor
  · intro ok
    have eq : s.method a = s.method b := by
      rcases (ok _ (front s a).1 _ (front s b).1 (fronts s a b)).1 with ab | ba
      · exact ab.1
      · exact Eq.symm ba.1
    refine ⟨?_,eq⟩
    intro e he f hf dep
    obtain ⟨ord, left, right⟩ := ok e he f hf dep
    have h := same he hf eq
    exact ⟨ord.imp And.right And.right, fun lt => left ⟨h,lt⟩, fun lt => right ⟨h.symm,lt⟩⟩
  · rintro ⟨ok,eq⟩ e he f hf dep
    obtain ⟨ord, left, right⟩ := ok e he f hf dep
    have h := same he hf eq
    exact ⟨ord.imp (fun lt => ⟨h,lt⟩) (fun lt => ⟨h.symm,lt⟩),
      fun lt => left lt.2, fun lt => right lt.2⟩

theorem supports_iff (separateReset : Bool) {a b : H} (la : s.live a = true)
    (lb : s.live b = true) (ne : a ≠ b) (p : Position) :
    (model i delta separateReset).Supports a b p ↔
      permits separateReset (MethodRows.key s a b) p := by
  cases separateReset with
  | false => exact physical_iff i delta la lb ne p
  | true =>
    cases p with
    | forward => exact physical_iff i delta la lb ne .forward
    | reverse => exact physical_iff i delta la lb ne .reverse
    | joint =>
      rw [joint_iff i delta la lb, physical_iff i delta la lb ne]
      cases ma : s.method a <;> cases mb : s.method b <;> simp [permits, MethodRows.key, ma, mb]

theorem uniform (separateReset : Bool) : MethodRows.Uniform (model i delta separateReset) := by
  intro a b x y ha hb hx hy ne diff same p
  change MethodRows.key s a b = MethodRows.key s x y at same
  rw [supports_iff i delta separateReset ha hb ne, supports_iff i delta separateReset hx hy diff, same]

theorem project_eq (separateReset : Bool) :
    project i separateReset = MethodRows.canonical (model i delta separateReset) i.ids := by
  refine MethodRows.synthesize_eq i.ids (model i delta separateReset)
    (fun a b p => decide (permits separateReset (MethodRows.key s a b) p)) ?_
  intro a ha b hb ne p
  simp only [decide_eq_true_eq]
  exact (supports_iff i delta separateReset ((i.full a).mpr ha) ((i.full b).mpr hb) ne p).symm

/-- Reuse the projected table on another sample. An unseen key
contributes no bans, even when the interval table would forbid it. -/
theorem reuse_iff (separateReset : Bool) {J : Type} [DecidableEq J]
    (t : Sample J Method String) {x y : J} (lx : t.live x = true)
    (ly : t.live y = true) (ne : x ≠ y) (p : Position) :
    Forbids t (MethodRows.canonical (model i delta separateReset) i.ids) x y p ↔
      (∃ a ∈ i.ids, ∃ b ∈ i.ids, a ≠ b ∧ MethodRows.key s a b = MethodRows.key t x y) ∧
      Forbids t (rows separateReset) x y p := by
  rw [MethodRows.canonical_at i.ids _ t ne lx ly, bans separateReset lx ly ne]
  constructor
  · rintro ⟨a,ha,b,hb,diff,same,bad⟩
    refine ⟨⟨a,ha,b,hb,diff,same⟩, ?_⟩
    rw [supports_iff i delta separateReset ((i.full a).mpr ha) ((i.full b).mpr hb) diff] at bad
    exact same ▸ bad
  · rintro ⟨⟨a,ha,b,hb,diff,same⟩,bad⟩
    refine ⟨a,ha,b,hb,diff,same,?_⟩
    rw [supports_iff i delta separateReset ((i.full a).mpr ha) ((i.full b).mpr hb) diff, same]
    exact bad

/-- The unbounded interval table works for every inventory. -/
theorem method_iff (separateReset : Bool) {a b : H} (la : s.live a = true)
    (lb : s.live b = true) (ne : a ≠ b) (p : Position) :
    Forbids s (MethodRows.canonical (model i delta separateReset) i.ids) a b p ↔
      Forbids s (rows separateReset) a b p := by
  rw [reuse_iff i delta separateReset s la lb ne]
  exact and_iff_right ⟨a, (i.full a).mp la, b, (i.full b).mp lb, ne, rfl⟩

theorem canonical_iff (separateReset : Bool) (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies (OrderExport.sample i.ids s.accept) ((model i delta separateReset).canonicalRows i.ids)
      owner q ↔ Satisfies s (rows separateReset) owner q := by
  have lifted := MethodRows.agrees i.ids (model i delta separateReset) i.full
    (uniform i delta separateReset) owner nd
  refine lifted.symm.trans ?_
  change Satisfies s _ owner q ↔ _
  rw [satisfies_iff_not_forbids _ _ owner nd, satisfies_iff_not_forbids _ _ owner nd]
  refine and_congr_right fun _ => forall_congr' fun a => forall_congr' fun b =>
    forall_congr' fun ha => forall_congr' fun hb => forall_congr' fun p =>
      forall_congr' fun _ => ?_
  by_cases eq : a = b
  · subst b; exact iff_of_true (MethodRows.not_self s _ a p) (MethodRows.not_self s _ a p)
  exact not_congr (method_iff i delta separateReset ha hb eq p)

theorem project_iff (separateReset : Bool) (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies s (project i separateReset) owner q ↔ Satisfies s (rows separateReset) owner q := by
  let zero := fun _ : H => 0
  rw [project_eq i zero]
  exact (MethodRows.agrees i.ids (model i zero separateReset) i.full
    (uniform i zero separateReset) owner nd).trans (canonical_iff i zero separateReset owner nd)

private def named (groups : List (List (Method × Nat))) :
    Inventory (NamedCalls.sample groups (fun _ : String => false)) where
  ids := List.finRange (NamedCalls.table groups).length
  unique := List.nodup_finRange _
  full h := iff_of_true rfl (List.mem_finRange h)

/-- Generate ordinary method rows for exactly the keys present in
the given calls. By default use the published reset grouping policy. -/
def fromCalls (groups : List (List (Method × Nat))) (separateReset : Bool := true) :=
  project (named groups) separateReset

theorem fromCalls_exact (groups : List (List (Method × Nat))) (separateReset : Bool) :
    checkOrder (fromCalls groups separateReset) groups (fun _ => false) =
      checkOrder (rows separateReset) groups (fun _ => false) := by
  rw [Bool.eq_iff_iff,checkOrder_exact,checkOrder_exact]
  exact project_iff (named groups) separateReset _ List.nodup_range

/-- Shift both clocks by eight and reverse the proposed order. The
lag-five table still decides correctly. Lag four needs new evidence. -/
theorem projected_examples :
    let rs := fromCalls [[(.m_mac,0)],[(.m_clear,5)]]
    let accept := fun table calls => checkOrder table calls (fun _ : String => false)
    let early := [[(Method.m_mac,8)],[(Method.m_clear,12)]]
    accept rs [[(.m_mac,8)],[(.m_clear,13)]] = true ∧
    accept rs [[(.m_clear,13)],[(.m_mac,8)]] = false ∧
    accept rs early = true ∧ accept (fromCalls early) early = false ∧
    accept Contract_Acc.contract.rows early = false := by decide

/-- Exactly one additional condition separates the published Acc rows
from the original chronological model, for arbitrary owner groupings. -/
theorem contract_iff (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies s Contract_Acc.contract.rows owner q ↔
      Satisfies (OrderExport.sample i.ids s.accept) ((physical i delta).canonicalRows i.ids) owner q ∧
      ∀ a b, s.live a = true → s.live b = true → owner a = owner b → s.method a = s.method b := by
  refine (canonical_iff i delta true owner nd).symm.trans ?_
  rw [FootprintModel.canonicalRows_exact _ _ _ i.full owner nd,
    FootprintModel.canonicalRows_exact _ _ _ i.full owner nd]
  constructor
  · rintro ⟨listed, ok⟩
    refine ⟨⟨listed, ?_⟩, ?_⟩
    · intro a b ha hb ne p atPos
      cases p with
      | forward => exact ok a b ha hb ne .forward atPos
      | reverse => exact ok a b ha hb ne .reverse atPos
      | joint => exact ((joint_iff i delta ha hb).mp (ok a b ha hb ne .joint atPos)).1
    · intro a b ha hb eq
      by_cases same : a = b
      · rw [same]
      exact ((joint_iff i delta ha hb).mp (ok a b ha hb same .joint eq)).2
  · rintro ⟨⟨listed,ok⟩,sep⟩
    refine ⟨listed, ?_⟩
    intro a b ha hb ne p atPos
    cases p with
    | forward => exact ok a b ha hb ne .forward atPos
    | reverse => exact ok a b ha hb ne .reverse atPos
    | joint =>
      exact (joint_iff i delta ha hb).mpr ⟨ok a b ha hb ne .joint atPos, sep a b ha hb atPos⟩

/-- With native publication, a joint mixed owner would publish at
the very writeback collision. The physical model already excludes it. -/
theorem native_iff (owner : H → P) {q : List P} (nd : q.Nodup)
    (publication : P → CutTime)
    (native : ∀ h, s.live h = true → publication (owner h) = (physical i delta).callPublish h) :
    Satisfies (OrderExport.sample i.ids s.accept) ((physical i delta).canonicalRows i.ids) owner q ↔
      Satisfies s Contract_Acc.contract.rows owner q := by
  rw [contract_iff i delta owner nd]
  refine ⟨fun ok => ⟨ok, ?_⟩, And.left⟩
  intro a b ha hb eq
  by_cases same : a = b
  · rw [same]
  have stamp := (native a ha).symm.trans ((congrArg publication eq).trans (native b hb))
  have sat := ((physical i delta).canonicalRows_exact i.ids s.accept i.full owner nd).mp ok
  have joint := (physical_iff i delta ha hb same .joint).mp (sat.2 a b ha hb same .joint eq)
  change callPublishTime Contract_Acc.contract s (fun _ => 1) a =
    callPublishTime Contract_Acc.contract s (fun _ => 1) b at stamp
  cases ma : s.method a <;> cases mb : s.method b <;>
    simp [ma, mb, callPublishTime, Contract_Acc.contract, Contract_Acc.clock, permits,
      MethodRows.key, Multicycle.Calendar.lag] at stamp joint ⊢ <;> omega

/-- The choice of chronological trace (including tie order) is
irrelevant. This form applies directly to the original accModel. -/
theorem native_trace_iff (phys : List (AccEv H)) (dp : phys.Nodup)
    (chrono : phys.Pairwise (fun a b => accStamp s a ≤ accStamp s b))
    (inv : ∀ e, e ∈ phys ↔ ∃ h, s.live h = true ∧ e ∈ accEvents s h)
    (owner : H → P) {q : List P} (nd : q.Nodup) (publication : P → CutTime)
    (native : ∀ h, s.live h = true →
      publication (owner h) = callPublishTime Contract_Acc.contract s (fun _ => 1) h) :
    Satisfies (OrderExport.sample i.ids s.accept)
      ((accModel s delta phys dp chrono inv).canonicalRows i.ids) owner q ↔
      Satisfies s Contract_Acc.contract.rows owner q :=
  native_iff i delta owner nd publication native

private def exampleSample : Sample Bool Method String where
  live _ := true
  method b := if b then .m_clear else .m_mac
  accept b := ⟨if b then 5 else 0, 0⟩
  observe _ _ _ := false

private def exampleCalls : Inventory exampleSample :=
  ⟨[false,true], by decide, by intro h; cases h <;> decide⟩

/-- A common later owner can group these two calls by chronological
footprints alone. The public contract deliberately refuses this. -/
theorem mixed_at_five :
    let owner := fun _ : Bool => ()
    Satisfies (OrderExport.sample exampleCalls.ids exampleSample.accept)
      ((physical exampleCalls (fun _ => 1)).canonicalRows exampleCalls.ids) owner [()] ∧
    ¬ Satisfies exampleSample Contract_Acc.contract.rows owner [()] := by
  let convert := fun rows => check_iff exampleSample rows exampleCalls.ids
    (fun h => (exampleCalls.full h).mp) (fun _ => ()) [()]
  constructor
  · apply (canonical_iff exampleCalls (fun _ => 1) false _ (by decide : [()].Nodup)).mpr
    exact ((convert physicalRows).mp (by decide)).2
  · intro ok
    have bad := (convert Contract_Acc.contract.rows).mpr ⟨by decide,ok⟩
    contradiction

end AccRows
end Schedcheck.Multicycle
