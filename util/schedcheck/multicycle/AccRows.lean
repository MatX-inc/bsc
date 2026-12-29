import RowFootprintExamples
import CallInventory
import HorizonInventory

/-! From a finite set of calls to the accumulator's public methods.
The timing of interfering events determines the two strict orders.
The public interface also excludes a reset in the same owner as a mac.
Keep this grouping requirement distinct from the physical timestamps. -/

open Multicycle.Annotations Multicycle.PrincipalSource
namespace Schedcheck.Multicycle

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

/-- Generate both variants from the same timed accesses. The reset
policy changes joint support only. -/
def physicalRows := AccHorizon.generated false

def rows (separateReset : Bool) :=
  if separateReset then Contract_Acc.contract.rows else physicalRows

theorem rows_eq (flag : Bool) : rows flag = AccHorizon.generated flag := by
  cases flag
  · rfl
  · exact AccHorizon.exported.symm

def permits (flag : Bool) (k : MethodRows.Key Method) (p : Position) : Prop :=
  (AccHorizon.pattern flag).test k.1 k.2.1 (Horizon.bin AccHorizon.depth k.2.2) p = true

instance (flag : Bool) (k : MethodRows.Key Method) (p : Position) :
    Decidable (permits flag k p) := by unfold permits; infer_instance

/-- Evaluate the proved support test once per ordered pair of calls.
The table is independent of payloads and of any proposed owner order. -/
def project (separateReset : Bool) :=
  MethodRows.synthesize s i.ids fun a b p => decide (permits separateReset (MethodRows.key s a b) p)

theorem bans (flag : Bool) {a b : H}
    (la : s.live a = true) (lb : s.live b = true) (ne : a ≠ b) (p : Position) :
    Forbids s (rows flag) a b p ↔ ¬ permits flag (MethodRows.key s a b) p := by
  rw [rows_eq, AccHorizon.compact_eq, Forbids, Horizon.Pattern.check_exact _ _ _
    AccHorizon.full (AccHorizon.checked flag) s la lb ne, ← Bool.not_eq_true,
    Horizon.Pattern.mask_permits]
  rfl

/-- The optional interface rule disallows an intra-owner order between
a clear and a mac. No event, access, timestamp or transition changes. -/
def model (flag : Bool) := AccHorizon.withPolicy (physical i delta) flag

theorem describes (flag : Bool) :
    (AccHorizon.pattern flag).Describes (model i delta flag) Prod.mk :=
  AccHorizon.describes s delta _ _ _ _ flag

theorem supports_iff (flag : Bool) {a b : H} (la : s.live a = true)
    (lb : s.live b = true) (ne : a ≠ b) (p : Position) :
    (model i delta flag).Supports a b p ↔ permits flag (MethodRows.key s a b) p := by
  have exactMask := Horizon.Pattern.horizon (AccHorizon.bounded flag) (describes i delta flag)
    (h := a) (k := b) la lb ne p
  rw [Horizon.Pattern.mask_permits] at exactMask
  exact exactMask.symm

theorem physical_iff {a b : H} (la : s.live a = true) (lb : s.live b = true)
    (ne : a ≠ b) (p : Position) :
    (physical i delta).Supports a b p ↔ permits false (MethodRows.key s a b) p :=
  supports_iff i delta false la lb ne p

/-- Both methods write the back cell on their publication clock.
This extracts just the ordering fact needed to enclose the child. -/
theorem back_order (flag : Bool) {x y : Method} {a b : Int} {p : Position}
    (ok : permits flag (x,y,b-a) p) :
    let left := a + (Contract_Acc.clock x).publish
    let right := b + (Contract_Acc.clock y).publish
    match p with
    | .forward => left < right
    | .reverse => right < left
    | .joint => left ≠ right := by
  let f := AccHorizon.pattern flag
  let last := fun z : Method => decide (z = .m_mac)
  have mem (z : Method) : last z ∈ f.sites z := by
    change last z ∈ (AccHorizon.pattern false).sites z
    cases z <;> decide
  have hit : f.interferes x (last x) y (last y) = true := by
    cases x <;> cases y <;> rfl
  have offset (z : Method) : f.time z (last z) = ⟨(Contract_Acc.clock z).publish,0⟩ := by
    cases z <;> rfl
  have edge := List.all_eq_true.mp (List.all_eq_true.mp
    (show f.test x y (Horizon.bin AccHorizon.depth (b-a)) p = true from ok)
    _ (mem x)) _ (mem y)
  have bound (z : Method) : (f.time z (last z)).cycle ≤ AccHorizon.depth :=
    (AccHorizon.bounded flag z).2 _ (mem z)
  have le (i j : Int) : (⟨i,0⟩ : CutTime) ≤ ⟨j,0⟩ ↔ i ≤ j := by
    change (i < j ∨ (i = j ∧ (0 : Int) ≤ 0)) ↔ _
    omega
  rw [ite_eq_left hit] at edge
  cases p <;>
    simp only [Horizon.Pattern.permits, Horizon.Pattern.permitsWith, Horizon.Pattern.cutOrder,
      Horizon.leAt_eq (bound x) (bound y), Horizon.leAt_flip (bound x) (bound y)] at edge <;>
    simp only [offset, Horizon.Offset.atTime, le, Bool.and_eq_true, Bool.or_eq_true,
      Bool.not_eq_true', decide_eq_false_iff_not] at edge ⊢ <;> grind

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

/-- One zero-time anchor and clocks 0 through L for each method.
The two zero-time calls have different identities. -/
def basis : Inventory (Horizon.probeSample (G := String) AccHorizon.methods AccHorizon.depth) where
  ids := Horizon.probes AccHorizon.methods AccHorizon.depth
  unique := by decide
  full _ := by simp [Horizon.probeSample]

/-- Executable recovery from the twelve probe calls. The interior
is read back from their projected occurrence rows. -/
def table (flag : Bool) :=
  (AccHorizon.pattern flag).fromInventory AccHorizon.methods AccHorizon.depth (project basis flag)

theorem table_eq (flag : Bool) :
    table flag = (AccHorizon.pattern flag).inventory AccHorizon.methods AccHorizon.depth := by
  let zero := fun _ : Method × Option Nat => 0
  rw [table,project_eq basis zero]
  exact Horizon.Pattern.fromInventory_eq (AccHorizon.bounded flag) (describes basis zero flag)
    (fun a => (basis.full a).mpr) (Horizon.probes_complete AccHorizon.full _) _

include i in
/-- The table recovered from the probes gives exactly the public
decisions on every live pair of any other inventory. -/
theorem table_exact (flag : Bool) {a b : H}
    (la : s.live a = true) (lb : s.live b = true) (ne : a ≠ b) (p : Position) :
    Forbids s ((table flag).map Horizon.Line.row) a b p ↔ Forbids s (rows flag) a b p := by
  have real := describes i (fun _ => 0) flag
  rw [table_eq,rows_eq]
  exact (Horizon.Pattern.inventory_exact AccHorizon.full (AccHorizon.bounded flag) real la lb ne p).trans
    (Horizon.Pattern.generate_exact AccHorizon.full (AccHorizon.bounded flag) real la lb ne p).symm

def render (flag : Bool := true) : Option String :=
  (AccHorizon.pattern flag).render? AccHorizon.methods AccHorizon.depth fun
    | .m_mac => "mac"
    | .m_clear => "clear"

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
  have order := back_order (x := s.method a) (y := s.method b)
    (a := (s.accept a).cycle) (b := (s.accept b).cycle) (p := .joint) false joint
  apply False.elim
  apply order
  simpa [callPublishTime, Contract_Acc.contract] using congrArg CutTime.cycle stamp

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
