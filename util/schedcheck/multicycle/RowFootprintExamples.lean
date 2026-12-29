import RowFootprintBridge
import Contract_Reg
import Contract_Acc

/-!
End-to-end instantiations and sharpness counterexamples for the row-to-footprint
atomicity bridge:

1. `Reg` (`examples/Reg.sched`): proves universally across all samples that
   `Contract_Reg.contract.rows` covers the register's read/write footprints and
   Bluespec pre-state read semantics. A satisfying realization with native
   publication can include joint `[read@0 write@0]`. A joint owner spanning
   different native cuts needs the enclosing publication argument below.
   Also proves that dropping `write separate read @1..*`
   admits `[write@0 read@1]` and genuinely breaks atomic publication.
2. `Acc` (`examples/Acc.sched`): multi-event pipelined accumulator (`mac` with
   forwarded update at `+0` and writeback at `+4`, `clear` writing both cells
   at `+0`). Proves universally that `Contract_Acc.contract.rows` covers the
   footprints, so every satisfying placement publishes atomically at every cut.
3. Opaque supplier with a hidden private operation `U`: demonstrates
   `opaque_rows_publish_atomically` synthesizing a mixed atomic order `z` with
   `publics z = q`.
4. Enclosing parent with delayed owner publication: demonstrates
   `rows_publish_atomically_enclosing` via public visibility and proves a
   sharpness counterexample when an interfering later owner publishes too early.
-/
open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.PrincipalSource
namespace Schedcheck.Multicycle.RowFootprintExamples

/-! ### Helpers for proving `Forbids`, `Interaction.matches`, and `CutTime` bounds -/

private theorem forbids_of_row {H M G : Type} [DecidableEq M] [DecidableEq H]
    {s : Sample H M G} {rows : List (Interaction M G)} {a b : H}
    {r : Interaction M G} (hr : r ∈ rows) (hit : r.matches s a b = true) :
    (.before ∈ r.restrictions → Forbids s rows a b .reverse) ∧
    (.after ∈ r.restrictions → Forbids s rows a b .forward) ∧
    (.separate ∈ r.restrictions → Forbids s rows a b .joint) := by
  refine ⟨fun h => ?_, fun h => ?_, fun h => ?_⟩
  · exact (forbids_reverse_iff s rows a b).mpr (.inl ((selected_iff s rows a b .before).mpr ⟨r, hr, hit, h⟩))
  · exact (forbids_forward_iff s rows a b).mpr (.inr ((selected_iff s rows a b .after).mpr ⟨r, hr, hit, h⟩))
  · exact (forbids_joint_iff s rows a b).mpr (.inl ((selected_iff s rows a b .separate).mpr ⟨r, hr, hit, h⟩))

private theorem forbids_of_row_rev {H M G : Type} [DecidableEq M] [DecidableEq H]
    {s : Sample H M G} {rows : List (Interaction M G)} {a b : H}
    {r : Interaction M G} (hr : r ∈ rows) (hit : r.matches s b a = true) :
    (.before ∈ r.restrictions → Forbids s rows a b .forward) ∧
    (.after ∈ r.restrictions → Forbids s rows a b .reverse) ∧
    (.separate ∈ r.restrictions → Forbids s rows a b .joint) := by
  refine ⟨fun h => ?_, fun h => ?_, fun h => ?_⟩
  · exact (forbids_forward_iff s rows a b).mpr (.inl ((selected_iff s rows b a .before).mpr ⟨r, hr, hit, h⟩))
  · exact (forbids_reverse_iff s rows a b).mpr (.inr ((selected_iff s rows b a .after).mpr ⟨r, hr, hit, h⟩))
  · exact (forbids_joint_iff s rows a b).mpr (.inr ((selected_iff s rows b a .separate).mpr ⟨r, hr, hit, h⟩))

private theorem matches_always {H M G : Type} [DecidableEq M] [DecidableEq H]
    {s : Sample H M G} {lhs rhs : List M} {ks : List Restriction} {lo hi : Option Int}
    {a b : H} (ne : a ≠ b) (la : s.live a = true) (lb : s.live b = true)
    (ma : s.method a ∈ lhs) (mb : s.method b ∈ rhs)
    (hlo : ∀ x, lo = some x → x ≤ ((s.accept b).cycle : Int) - (s.accept a).cycle)
    (hhi : ∀ y, hi = some y → ((s.accept b).cycle : Int) - (s.accept a).cycle ≤ y) :
    ({ lhs := lhs, rhs := rhs, restrictions := ks, lag := ⟨lo, hi⟩,
       guard := .always } : Interaction M G).matches s a b = true := by
  simp only [Interaction.matches, Multicycle.Calendar.lag, Span.contains, Span.any,
    CalendarSyntax.Guard.eval, Bool.and_eq_true, decide_eq_true_eq, la, lb, ma, mb, and_true]
  refine ⟨⟨ne, ?_, ?_⟩, rfl, rfl⟩
  · cases lo with
    | none => rfl
    | some x => exact decide_eq_true (hlo x rfl)
  · cases hi with
    | none => rfl
    | some y => exact decide_eq_true (hhi y rfl)

private theorem cut_le_iff (c₁ p₁ c₂ p₂ : Int) :
    (⟨c₁, p₁⟩ : CutTime) ≤ ⟨c₂, p₂⟩ ↔ c₁ < c₂ ∨ (c₁ = c₂ ∧ p₁ ≤ p₂) := Iff.rfl

/-! ### Example 1: Single-writer register (`examples/Reg.sched`) -/

section RegExample

open Contract_Reg (Method)

variable {H : Type} [DecidableEq H]

/-- Store keys: `none` is the shared register cell; `some h` records call `h`'s
    observed read value. -/
abbrev RegKey (H : Type) := Option H

def regR (s : Sample H Method String) (h : H) (k : RegKey H) : Prop :=
  match s.method h with
  | .m_read => k = none
  | .m_write => False

def regW (s : Sample H Method String) (h : H) (k : RegKey H) : Prop :=
  match s.method h with
  | .m_read => k = some h
  | .m_write => k = none

def regStep (s : Sample H Method String) (val : H → Nat) : Step H (RegKey H) Nat :=
  fun h st =>
    match s.method h with
    | .m_read => some (fun k => if k = some h then st none else st k)
    | .m_write => some (fun k => if k = none then val h else st k)

theorem regStep_local (s : Sample H Method String) (val : H → Nat) (h : H) :
    Local (regR s h) (regW s h) (regStep s val h) := by
  cases hm : s.method h with
  | m_read =>
    refine ⟨?_, ?_⟩
    · intro st u hu k hk
      simp only [regStep, hm, Option.some.injEq] at hu
      subst u
      simp only [regW, hm] at hk
      simp [hk]
    · intro st₁ st₂ agree
      refine ⟨by simp [regStep, hm], ?_⟩
      intro u v hu hv k hk
      simp only [regStep, hm, Option.some.injEq] at hu hv
      subst u v
      simp only [regW, hm] at hk
      subst hk
      simpa using agree none (by simp [regR, hm])
  | m_write =>
    refine ⟨?_, ?_⟩
    · intro st u hu k hk
      simp only [regStep, hm, Option.some.injEq] at hu
      subst u
      simp only [regW, hm] at hk
      simp [hk]
    · intro st₁ st₂ _
      refine ⟨by simp [regStep, hm], ?_⟩
      intro u v hu hv k hk
      simp only [regStep, hm, Option.some.injEq] at hu hv
      subst u v
      simp only [regW, hm] at hk
      subst hk
      simp

def regStamp (s : Sample H Method String) (h : H) : CutTime :=
  match s.method h with
  | .m_read => ⟨(s.accept h).cycle, 0⟩
  | .m_write => ⟨(s.accept h).cycle, 1⟩

/-- Bluespec atomic rule semantics inside a single owner: reads observe the
    pre-state before writes; same-kind events follow strict chronological order. -/
def regJointOrder (s : Sample H Method String) (a b : H) : Prop :=
  match s.method a, s.method b with
  | .m_read, .m_write => True
  | .m_write, .m_read => False
  | _, _ => ¬ regStamp s b ≤ regStamp s a

def regModel (s : Sample H Method String) (val : H → Nat)
    (phys : List H) (dp : phys.Nodup)
    (chrono : phys.Pairwise (fun a b => regStamp s a ≤ regStamp s b))
    (inv : ∀ h, h ∈ phys ↔ s.live h = true) :
    FootprintModel H Method String H (RegKey H) Nat CutTime where
  sample := s
  R := regR s
  W := regW s
  step := regStep s val
  locality := regStep_local s val
  phys := phys
  physNodup := dp
  stamp := regStamp s
  chronological := chrono
  callEvents h := [h]
  eventCall h := h
  callOwned _ _ _ he := by simpa using he
  callNodup _ _ := by simp
  inventory h := by
    rw [inv]
    exact ⟨fun hl => ⟨h, hl, by simp⟩, fun ⟨x, lx, hx⟩ => by simp at hx; exact hx ▸ lx⟩
  callPublish := callPublishTime Contract_Reg.contract s (fun _ => 1)
  callDeadline h _ e he := by
    simp only [List.mem_singleton] at he
    subst e
    cases hm : s.method h <;>
      dsimp only [regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock] <;>
      rw [hm] <;> simp only [cut_le_iff] <;> omega
  callInternal _ _ := by simp
  jointOrder := regJointOrder s

omit [DecidableEq H] in
private theorem reg_read_read_indep (s : Sample H Method String) {a b : H}
    (ne : a ≠ b) (ha : s.method a = .m_read) (hb : s.method b = .m_read) :
    ¬ Interferes (regR s) (regW s) a b := by
  rintro (⟨k, wa, h⟩ | ⟨k, wb, h⟩)
  · simp only [regR, regW, ha, hb] at wa h
    subst wa; rcases h with h | h <;> simp_all
  · simp only [regR, regW, ha, hb] at wb h
    subst wb; rcases h with h | h <;> simp_all

private def regRow0 : Interaction Method String :=
  { lhs := [.m_read], rhs := [.m_write], restrictions := [.before],
    lag := ⟨some 0, some 0⟩, guard := .always }
private def regRow1 : Interaction Method String :=
  { lhs := [.m_write], rhs := [.m_write], restrictions := [.before, .after, .separate],
    lag := ⟨some 0, some 0⟩, guard := .always }
private def regRow2 : Interaction Method String :=
  { lhs := [.m_read], rhs := [.m_write], restrictions := [.before],
    lag := ⟨some 1, none⟩, guard := .always }
private def regRow3 : Interaction Method String :=
  { lhs := [.m_write], rhs := [.m_read, .m_write], restrictions := [.before],
    lag := ⟨some 1, none⟩, guard := .always }
private def regRow4 : Interaction Method String :=
  { lhs := [.m_write], rhs := [.m_read], restrictions := [.separate],
    lag := ⟨some 1, none⟩, guard := .always }

/-- **Universal Supplier Soundness for `Reg`.**
    For every sample of live calls and every chronological physical trace,
    `Contract_Reg.contract.rows` directly forbids every placement position
    that the register's footprints and pre-state read semantics cannot support. -/
theorem reg_rows_cover_footprints (s : Sample H Method String) (val : H → Nat)
    (phys : List H) (dp : phys.Nodup)
    (chrono : phys.Pairwise (fun a b => regStamp s a ≤ regStamp s b))
    (inv : ∀ h, h ∈ phys ↔ s.live h = true) :
    (regModel s val phys dp chrono inv).DirectRowsCoverFootprints Contract_Reg.contract.rows := by
  intro ha hb la lb ne p unsup
  change s.live ha = true at la
  change s.live hb = true at lb
  have r0 : regRow0 ∈ Contract_Reg.contract.rows := by simp [regRow0, Contract_Reg.contract]
  have r1 : regRow1 ∈ Contract_Reg.contract.rows := by simp [regRow1, Contract_Reg.contract]
  have r2 : regRow2 ∈ Contract_Reg.contract.rows := by simp [regRow2, Contract_Reg.contract]
  have r3 : regRow3 ∈ Contract_Reg.contract.rows := by simp [regRow3, Contract_Reg.contract]
  have r4 : regRow4 ∈ Contract_Reg.contract.rows := by simp [regRow4, Contract_Reg.contract]
  cases ma : s.method ha <;> cases mb : s.method hb
  · exfalso; apply unsup
    cases p <;> intro a ha' b hb' dep <;> simp [regModel] at ha' hb' <;> subst a b <;>
      exact (reg_read_read_indep s ne ma mb dep).elim
  · -- ha = read, hb = write
    have lagCases : (s.accept ha).cycle = (s.accept hb).cycle ∨
        (s.accept ha).cycle < (s.accept hb).cycle ∨ (s.accept hb).cycle < (s.accept ha).cycle := by
      omega
    rcases lagCases with eq | lt | gt
    · have hit0 : regRow0.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
      cases p with
      | reverse => exact (forbids_of_row r0 hit0).1 (by simp [regRow0])
      | forward =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        refine ⟨.inl (by simp [regModel, regJointOrder, ma, mb]), fun _ => ?_, fun h => by
          simp [regModel, regJointOrder, ma, mb] at h⟩
        simp only [regModel, regStamp, ma, mb, cut_le_iff]; omega
    · have hit2 : regRow2.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | reverse => exact (forbids_of_row r2 hit2).1 (by simp [regRow2])
      | forward =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        refine ⟨.inl (by simp [regModel, regJointOrder, ma, mb]), fun _ => ?_, fun h => by
          simp [regModel, regJointOrder, ma, mb] at h⟩
        simp only [regModel, regStamp, ma, mb, cut_le_iff]; omega
    · have hit3 : regRow3.matches s hb ha = true :=
        matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      have hit4 : regRow4.matches s hb ha = true :=
        matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | forward => exact (forbids_of_row_rev r3 hit3).1 (by simp [regRow3])
      | joint => exact (forbids_of_row_rev r4 hit4).2.2 (by simp [regRow4])
      | reverse =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
  · -- ha = write, hb = read
    have lagCases : (s.accept ha).cycle = (s.accept hb).cycle ∨
        (s.accept ha).cycle < (s.accept hb).cycle ∨ (s.accept hb).cycle < (s.accept ha).cycle := by
      omega
    rcases lagCases with eq | lt | gt
    · have hit0 : regRow0.matches s hb ha = true :=
        matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
      cases p with
      | forward => exact (forbids_of_row_rev r0 hit0).1 (by simp [regRow0])
      | reverse =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        refine ⟨.inr (by simp [regModel, regJointOrder, ma, mb]), fun h => by
          simp [regModel, regJointOrder, ma, mb] at h, fun _ => ?_⟩
        simp only [regModel, regStamp, ma, mb, cut_le_iff]; omega
    · have hit3 : regRow3.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      have hit4 : regRow4.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | reverse => exact (forbids_of_row r3 hit3).1 (by simp [regRow3])
      | joint => exact (forbids_of_row r4 hit4).2.2 (by simp [regRow4])
      | forward =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
    · have hit2 : regRow2.matches s hb ha = true :=
        matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | forward => exact (forbids_of_row_rev r2 hit2).1 (by simp [regRow2])
      | reverse =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        refine ⟨.inr (by simp [regModel, regJointOrder, ma, mb]), fun h => by
          simp [regModel, regJointOrder, ma, mb] at h, fun _ => ?_⟩
        simp only [regModel, regStamp, ma, mb, cut_le_iff]; omega
  · -- ha = write, hb = write
    have lagCases : (s.accept ha).cycle = (s.accept hb).cycle ∨
        (s.accept ha).cycle < (s.accept hb).cycle ∨ (s.accept hb).cycle < (s.accept ha).cycle := by
      omega
    rcases lagCases with eq | lt | gt
    · have hit1 : regRow1.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
      cases p with
      | forward => exact (forbids_of_row r1 hit1).2.1 (by simp [regRow1])
      | reverse => exact (forbids_of_row r1 hit1).1 (by simp [regRow1])
      | joint => exact (forbids_of_row r1 hit1).2.2 (by simp [regRow1])
    · have hit3 : regRow3.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | reverse => exact (forbids_of_row r3 hit3).1 (by simp [regRow3])
      | forward =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        have hlt : ¬ regStamp s hb ≤ regStamp s ha := by
          simp only [regStamp, ma, mb, cut_le_iff]; omega
        refine ⟨.inl (by simpa [regModel, regJointOrder, ma, mb] using hlt),
          fun _ => hlt, fun h => by simpa [regModel, regJointOrder, ma, mb] using h⟩
    · have hit3 : regRow3.matches s hb ha = true :=
        matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | forward => exact (forbids_of_row_rev r3 hit3).1 (by simp [regRow3])
      | reverse =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        simp only [regModel, regStamp, callPublishTime, Contract_Reg.contract, Contract_Reg.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [regModel] at ha' hb'; subst a b
        have hgt : ¬ regStamp s ha ≤ regStamp s hb := by
          simp only [regStamp, ma, mb, cut_le_iff]; omega
        refine ⟨.inr (by simpa [regModel, regJointOrder, ma, mb] using hgt),
          fun h => by simpa [regModel, regJointOrder, ma, mb] using h, fun _ => hgt⟩

/-- **End-to-end Atomicity for `Reg`.**
    Every placement satisfying `Contract_Reg.contract.rows` publishes atomically
    at every physical cut. -/
theorem reg_any_placement_publishes_atomically {P : Type}
    (s : Sample H Method String) (val : H → Nat)
    (phys : List H) (dp : phys.Nodup)
    (chrono : phys.Pairwise (fun a b => regStamp s a ≤ regStamp s b))
    (inv : ∀ h, h ∈ phys ↔ s.live h = true)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies s Contract_Reg.contract.rows owner q)
    (real : (regModel s val phys dp chrono inv).Realization owner q)
    (nativePub : ∀ h, s.live h = true →
      real.publication (owner h) = callPublishTime Contract_Reg.contract s (fun _ => 1) h)
    (cut : CutTime) (st₀ st₁ : Store (RegKey H) Nat)
    (ran : run (regStep s val) (phys.filter (fun e => decide (regStamp s e ≤ cut))) st₀ = some st₁) :
    ∃ atomic, run real.method (q.filter (fun o => decide (real.publication o ≤ cut))) st₀ = some atomic ∧
      Agree (Observed real.recordOwner (q.filter (fun o => decide (real.publication o ≤ cut)))) st₁ atomic :=
  rows_publish_atomically (regModel s val phys dp chrono inv) CutTime.le_refl CutTime.le_trans
    (reg_rows_cover_footprints s val phys dp chrono inv).toRowsCover
    nd sat real nativePub cut st₀ st₁ ran

/-- **Sharpness / Missing-Row Counterexample for `Reg`.**
    Removing `write separate read @1..*` lets `[write@0 read@1]` pass `checkOrder`,
    and physically running `write@0(42)` then `read@1` disagrees with the atomic
    pre-state-read rule (`42 ≠ 0`). -/
def regMissingSeparate : List (Interaction Method String) :=
  Contract_Reg.contract.rows.take 4

theorem reg_missing_separate_breaks_atomicity :
    let groups : List (List (Method × Nat)) := [[(.m_write, 0), (.m_read, 1)]]
    let s : Sample (NamedCalls.Id groups) Method String := NamedCalls.sample groups (fun _ => false)
    let w : NamedCalls.Id groups := ⟨0, by decide⟩
    let r : NamedCalls.Id groups := ⟨1, by decide⟩
    let val : NamedCalls.Id groups → Nat := fun _ => 42
    let init : Store (RegKey (NamedCalls.Id groups)) Nat := fun _ => 0
    checkOrder regMissingSeparate groups (fun _ => false) = true ∧
    ∃ stPhys stAtom,
      run (regStep s val) [w, r] init = some stPhys ∧
      run (regStep s val) [r, w] init = some stAtom ∧
      stPhys (some r) ≠ stAtom (some r) := by
  dsimp only
  refine ⟨by decide, _, _, rfl, rfl, by decide⟩

end RegExample

/-! ### Example 2: Multi-event pipelined accumulator (`examples/Acc.sched`) -/

section AccExample

open Contract_Acc (Method)

variable {H : Type} [DecidableEq H]

/-- Store keys: `.inl false` is the forwarded `front` register (updated at `+0`),
    `.inl true` is the `back` writeback cell (committed at `+4`), and `.inr h`
    records call `h`'s output observation. -/
abbrev AccKey (H : Type) := Bool ⊕ H
abbrev AccEv (H : Type) := H × Bool

def accEvents (s : Sample H Method String) (h : H) : List (AccEv H) :=
  match s.method h with
  | .m_mac => [(h, false), (h, true)]
  | .m_clear => [(h, false)]

def accR (s : Sample H Method String) (e : AccEv H) (k : AccKey H) : Prop :=
  match s.method e.1, e.2 with
  | .m_mac, false => k = .inl false
  | .m_mac, true => k = .inr e.1
  | .m_clear, _ => False

def accW (s : Sample H Method String) (e : AccEv H) (k : AccKey H) : Prop :=
  match s.method e.1, e.2 with
  | .m_mac, false => k = .inl false ∨ k = .inr e.1
  | .m_mac, true => k = .inl true
  | .m_clear, _ => k = .inl false ∨ k = .inl true

def accStep (s : Sample H Method String) (delta : H → Nat) : Step (AccEv H) (AccKey H) Nat :=
  fun e st =>
    match s.method e.1, e.2 with
    | .m_mac, false =>
        let next := st (.inl false) + delta e.1
        some (fun k => if k = .inl false ∨ k = .inr e.1 then next else st k)
    | .m_mac, true =>
        some (fun k => if k = .inl true then st (.inr e.1) else st k)
    | .m_clear, _ =>
        some (fun k => if k = .inl false ∨ k = .inl true then 0 else st k)

theorem accStep_local (s : Sample H Method String) (delta : H → Nat) (e : AccEv H) :
    Local (accR s e) (accW s e) (accStep s delta e) := by
  cases hm : s.method e.1 with
  | m_mac =>
    cases hb : e.2 with
    | false =>
      refine ⟨?_, ?_⟩
      · intro st u hu k hk
        simp only [accStep, hm, hb, Option.some.injEq] at hu
        subst u
        simp only [accW, hm, hb] at hk
        simp [hk]
      · intro st₁ st₂ agree
        refine ⟨by simp [accStep, hm, hb], ?_⟩
        intro u v hu hv k hk
        simp only [accStep, hm, hb, Option.some.injEq] at hu hv
        subst u v
        simp only [accW, hm, hb] at hk
        simp [hk, agree (.inl false) (by simp [accR, hm, hb])]
    | true =>
      refine ⟨?_, ?_⟩
      · intro st u hu k hk
        simp only [accStep, hm, hb, Option.some.injEq] at hu
        subst u
        simp only [accW, hm, hb] at hk
        simp [hk]
      · intro st₁ st₂ agree
        refine ⟨by simp [accStep, hm, hb], ?_⟩
        intro u v hu hv k hk
        simp only [accStep, hm, hb, Option.some.injEq] at hu hv
        subst u v
        simp only [accW, hm, hb] at hk
        subst hk
        simpa using agree (.inr e.1) (by simp [accR, hm, hb])
  | m_clear =>
    refine ⟨?_, ?_⟩
    · intro st u hu k hk
      simp only [accStep, hm, Option.some.injEq] at hu
      subst u
      simp only [accW, hm] at hk
      simp [hk]
    · intro st₁ st₂ _
      refine ⟨by simp [accStep, hm], ?_⟩
      intro u v hu hv k hk
      simp only [accStep, hm, Option.some.injEq] at hu hv
      subst u v
      simp only [accW, hm] at hk
      simp [hk]

def accStamp (s : Sample H Method String) (e : AccEv H) : CutTime :=
  match s.method e.1, e.2 with
  | .m_mac, false => ⟨(s.accept e.1).cycle, 0⟩
  | .m_mac, true => ⟨((s.accept e.1).cycle + 4 : Nat), 0⟩
  | .m_clear, _ => ⟨(s.accept e.1).cycle, 0⟩

def accModel (s : Sample H Method String) (delta : H → Nat)
    (phys : List (AccEv H)) (dp : phys.Nodup)
    (chrono : phys.Pairwise (fun a b => accStamp s a ≤ accStamp s b))
    (inv : ∀ e, e ∈ phys ↔ ∃ h, s.live h = true ∧ e ∈ accEvents s h) :
    FootprintModel H Method String (AccEv H) (AccKey H) Nat CutTime where
  sample := s
  R := accR s
  W := accW s
  step := accStep s delta
  locality := accStep_local s delta
  phys := phys
  physNodup := dp
  stamp := accStamp s
  chronological := chrono
  callEvents := accEvents s
  eventCall := Prod.fst
  callOwned h _ e he := by
    cases hm : s.method h <;> simp [accEvents, hm] at he <;> rcases he with rfl | rfl <;> rfl
  callNodup h _ := by
    cases hm : s.method h <;> simp [accEvents, hm]
  inventory := inv
  callPublish := callPublishTime Contract_Acc.contract s (fun _ => 1)
  callDeadline h _ e he := by
    cases hm : s.method h <;> simp [accEvents, hm] at he
    · rcases he with rfl | rfl
      · simp only [accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock, hm]
        exact .inl (by change ((s.accept h).cycle : Int) < ((s.accept h).cycle + 4 : Nat); omega)
      · simp only [accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock, hm]
        exact .inr ⟨rfl, show (0 : Int) ≤ 1 by decide⟩
    · subst he
      simp only [accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock, hm]
      exact .inr ⟨rfl, show (0 : Int) ≤ 1 by decide⟩
  callInternal h _ := by
    cases hm : s.method h
    · simp only [accEvents, hm]
      refine List.Pairwise.cons (fun e he _ => ?_) (List.Pairwise.cons (fun _ h => nomatch h) .nil)
      simp only [List.mem_singleton] at he
      subst he
      dsimp only [accStamp]; rw [hm]; simp only [cut_le_iff]; omega
    · simp [accEvents, hm]

private def accRowMacConf : Interaction Method String :=
  { lhs := [.m_mac], rhs := [.m_mac], restrictions := [.before, .after, .separate],
    lag := ⟨some 0, some 0⟩, guard := .always }
private def accRowMacMac : Interaction Method String :=
  { lhs := [.m_mac], rhs := [.m_mac], restrictions := [.before],
    lag := ⟨some 1, none⟩, guard := .always }
private def accRowMacClearConf : Interaction Method String :=
  { lhs := [.m_mac], rhs := [.m_clear], restrictions := [.before, .after, .separate],
    lag := ⟨some 0, some 4⟩, guard := .always }
private def accRowMacClearSep : Interaction Method String :=
  { lhs := [.m_mac], rhs := [.m_clear], restrictions := [.separate],
    lag := ⟨none, none⟩, guard := .always }
private def accRowMacClearAfter : Interaction Method String :=
  { lhs := [.m_mac], rhs := [.m_clear], restrictions := [.before],
    lag := ⟨some 5, none⟩, guard := .always }
private def accRowClearMac : Interaction Method String :=
  { lhs := [.m_clear], rhs := [.m_mac], restrictions := [.before],
    lag := ⟨some 1, none⟩, guard := .always }
private def accRowClearConf : Interaction Method String :=
  { lhs := [.m_clear], rhs := [.m_clear], restrictions := [.before, .after, .separate],
    lag := ⟨some 0, some 0⟩, guard := .always }
private def accRowClearClear : Interaction Method String :=
  { lhs := [.m_clear], rhs := [.m_clear], restrictions := [.before],
    lag := ⟨some 1, none⟩, guard := .always }

/-- **Universal Supplier Soundness for Multi-Event `Acc`.**
    For every sample of live calls, `Contract_Acc.contract.rows` directly forbids
    every placement position that the two-cell pipelined accumulator's footprints
    cannot support (including the `@0..4` straddling/writeback conflict window). -/
theorem acc_rows_cover_footprints (s : Sample H Method String) (delta : H → Nat)
    (phys : List (AccEv H)) (dp : phys.Nodup)
    (chrono : phys.Pairwise (fun a b => accStamp s a ≤ accStamp s b))
    (inv : ∀ e, e ∈ phys ↔ ∃ h, s.live h = true ∧ e ∈ accEvents s h) :
    (accModel s delta phys dp chrono inv).DirectRowsCoverFootprints Contract_Acc.contract.rows := by
  intro ha hb la lb ne p unsup
  change s.live ha = true at la
  change s.live hb = true at lb
  have rMacConf : accRowMacConf ∈ Contract_Acc.contract.rows := by simp [accRowMacConf, Contract_Acc.contract]
  have rMacMac : accRowMacMac ∈ Contract_Acc.contract.rows := by simp [accRowMacMac, Contract_Acc.contract]
  have rMacClearConf : accRowMacClearConf ∈ Contract_Acc.contract.rows := by simp [accRowMacClearConf, Contract_Acc.contract]
  have rMacClearSep : accRowMacClearSep ∈ Contract_Acc.contract.rows := by simp [accRowMacClearSep, Contract_Acc.contract]
  have rMacClearAfter : accRowMacClearAfter ∈ Contract_Acc.contract.rows := by simp [accRowMacClearAfter, Contract_Acc.contract]
  have rClearMac : accRowClearMac ∈ Contract_Acc.contract.rows := by simp [accRowClearMac, Contract_Acc.contract]
  have rClearConf : accRowClearConf ∈ Contract_Acc.contract.rows := by simp [accRowClearConf, Contract_Acc.contract]
  have rClearClear : accRowClearClear ∈ Contract_Acc.contract.rows := by simp [accRowClearClear, Contract_Acc.contract]
  have macMacDep (b₁ b₂ : Bool) (ma : s.method ha = .m_mac) (mb : s.method hb = .m_mac)
      (dep : Interferes (accR s) (accW s) (ha, b₁) (hb, b₂)) : b₁ = b₂ := by
    cases b₁ <;> cases b₂
    · rfl
    · exfalso
      rcases dep with ⟨k, wa, h⟩ | ⟨k, wb, h⟩
      · simp only [accR, accW, ma, mb] at wa h
        rcases wa with rfl | rfl <;> rcases h with h | h <;> simp_all
      · simp only [accR, accW, ma, mb] at wb h
        subst wb; rcases h with h | h <;> simp_all
    · exfalso
      rcases dep with ⟨k, wa, h⟩ | ⟨k, wb, h⟩
      · simp only [accR, accW, ma, mb] at wa h
        subst wa; rcases h with h | h <;> simp_all
      · simp only [accR, accW, ma, mb] at wb h
        rcases wb with rfl | rfl <;> rcases h with h | h <;> simp_all
    · rfl
  cases ma : s.method ha <;> cases mb : s.method hb
  · -- mac vs mac
    have lagCases : (s.accept ha).cycle = (s.accept hb).cycle ∨
        (s.accept ha).cycle < (s.accept hb).cycle ∨ (s.accept hb).cycle < (s.accept ha).cycle := by
      omega
    rcases lagCases with eq | lt | gt
    · have hit : accRowMacConf.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
      cases p with
      | forward => exact (forbids_of_row rMacConf hit).2.1 (by simp [accRowMacConf])
      | reverse => exact (forbids_of_row rMacConf hit).1 (by simp [accRowMacConf])
      | joint => exact (forbids_of_row rMacConf hit).2.2 (by simp [accRowMacConf])
    · have hit : accRowMacMac.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | reverse => exact (forbids_of_row rMacMac hit).1 (by simp [accRowMacMac])
      | forward =>
        exfalso; apply unsup; intro a ha' b hb' dep
        simp [accModel, accEvents, ma, mb] at ha' hb'
        rcases ha' with rfl | rfl <;> rcases hb' with rfl | rfl
        · simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff]; omega
        · exact Bool.noConfusion (macMacDep false true ma mb dep)
        · exact Bool.noConfusion (macMacDep true false ma mb dep)
        · simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' dep
        simp [accModel, accEvents, ma, mb] at ha' hb'
        rcases ha' with rfl | rfl <;> rcases hb' with rfl | rfl
        · have hlt : ¬ accStamp s (hb, false) ≤ accStamp s (ha, false) := by
            simp only [accStamp, ma, mb, cut_le_iff]; omega
          exact ⟨.inl hlt, id, id⟩
        · exact Bool.noConfusion (macMacDep false true ma mb dep)
        · exact Bool.noConfusion (macMacDep true false ma mb dep)
        · have hlt : ¬ accStamp s (hb, true) ≤ accStamp s (ha, true) := by
            simp only [accStamp, ma, mb, cut_le_iff]; omega
          exact ⟨.inl hlt, id, id⟩
    · have hit : accRowMacMac.matches s hb ha = true :=
        matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | forward => exact (forbids_of_row_rev rMacMac hit).1 (by simp [accRowMacMac])
      | reverse =>
        exfalso; apply unsup; intro a ha' b hb' dep
        simp [accModel, accEvents, ma, mb] at ha' hb'
        rcases ha' with rfl | rfl <;> rcases hb' with rfl | rfl
        · simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff]; omega
        · exact Bool.noConfusion (macMacDep false true ma mb dep)
        · exact Bool.noConfusion (macMacDep true false ma mb dep)
        · simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' dep
        simp [accModel, accEvents, ma, mb] at ha' hb'
        rcases ha' with rfl | rfl <;> rcases hb' with rfl | rfl
        · have hgt : ¬ accStamp s (ha, false) ≤ accStamp s (hb, false) := by
            simp only [accStamp, ma, mb, cut_le_iff]; omega
          exact ⟨.inr hgt, id, id⟩
        · exact Bool.noConfusion (macMacDep false true ma mb dep)
        · exact Bool.noConfusion (macMacDep true false ma mb dep)
        · have hgt : ¬ accStamp s (ha, true) ≤ accStamp s (hb, true) := by
            simp only [accStamp, ma, mb, cut_le_iff]; omega
          exact ⟨.inr hgt, id, id⟩
  · -- mac vs clear
    have hitSep : accRowMacClearSep.matches s ha hb = true :=
      matches_always ne la lb (by simp [ma]) (by simp [mb]) (by rintro _ ⟨⟩) (by rintro _ ⟨⟩)
    cases p with
    | joint => exact (forbids_of_row rMacClearSep hitSep).2.2 (by simp [accRowMacClearSep])
    | forward =>
      by_cases hgt : (s.accept ha).cycle + 5 ≤ (s.accept hb).cycle
      · exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst b
        rcases ha' with rfl | rfl <;>
          simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff] <;> omega
      · by_cases hge : (s.accept ha).cycle ≤ (s.accept hb).cycle
        · have hitConf : accRowMacClearConf.matches s ha hb = true :=
            matches_always ne la lb (by simp [ma]) (by simp [mb])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
          exact (forbids_of_row rMacClearConf hitConf).2.1 (by simp [accRowMacClearConf])
        · have hitCM : accRowClearMac.matches s hb ha = true :=
            matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
          exact (forbids_of_row_rev rClearMac hitCM).1 (by simp [accRowClearMac])
    | reverse =>
      by_cases hlt : (s.accept hb).cycle < (s.accept ha).cycle
      · exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst b
        rcases ha' with rfl | rfl <;>
          simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff] <;> omega
      · by_cases hle : (s.accept hb).cycle ≤ (s.accept ha).cycle + 4
        · have hitConf : accRowMacClearConf.matches s ha hb = true :=
            matches_always ne la lb (by simp [ma]) (by simp [mb])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
          exact (forbids_of_row rMacClearConf hitConf).1 (by simp [accRowMacClearConf])
        · have hitAfter : accRowMacClearAfter.matches s ha hb = true :=
            matches_always ne la lb (by simp [ma]) (by simp [mb])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
          exact (forbids_of_row rMacClearAfter hitAfter).1 (by simp [accRowMacClearAfter])
  · -- clear vs mac
    have hitSep : accRowMacClearSep.matches s hb ha = true :=
      matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma]) (by rintro _ ⟨⟩) (by rintro _ ⟨⟩)
    cases p with
    | joint => exact (forbids_of_row_rev rMacClearSep hitSep).2.2 (by simp [accRowMacClearSep])
    | forward =>
      by_cases hlt : (s.accept ha).cycle < (s.accept hb).cycle
      · exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst a
        rcases hb' with rfl | rfl <;>
          simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff] <;> omega
      · by_cases hle : (s.accept ha).cycle ≤ (s.accept hb).cycle + 4
        · have hitConf : accRowMacClearConf.matches s hb ha = true :=
            matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
          exact (forbids_of_row_rev rMacClearConf hitConf).1 (by simp [accRowMacClearConf])
        · have hitAfter : accRowMacClearAfter.matches s hb ha = true :=
            matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
          exact (forbids_of_row_rev rMacClearAfter hitAfter).1 (by simp [accRowMacClearAfter])
    | reverse =>
      by_cases hgt : (s.accept hb).cycle + 5 ≤ (s.accept ha).cycle
      · exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst a
        rcases hb' with rfl | rfl <;>
          simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
            ma, mb, cut_le_iff] <;> omega
      · by_cases hge : (s.accept hb).cycle ≤ (s.accept ha).cycle
        · have hitConf : accRowMacClearConf.matches s hb ha = true :=
            matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
          exact (forbids_of_row_rev rMacClearConf hitConf).2.1 (by simp [accRowMacClearConf])
        · have hitCM : accRowClearMac.matches s ha hb = true :=
            matches_always ne la lb (by simp [ma]) (by simp [mb])
              (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
          exact (forbids_of_row rClearMac hitCM).1 (by simp [accRowClearMac])
  · -- clear vs clear
    have lagCases : (s.accept ha).cycle = (s.accept hb).cycle ∨
        (s.accept ha).cycle < (s.accept hb).cycle ∨ (s.accept hb).cycle < (s.accept ha).cycle := by
      omega
    rcases lagCases with eq | lt | gt
    · have hit : accRowClearConf.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩; omega)
      cases p with
      | forward => exact (forbids_of_row rClearConf hit).2.1 (by simp [accRowClearConf])
      | reverse => exact (forbids_of_row rClearConf hit).1 (by simp [accRowClearConf])
      | joint => exact (forbids_of_row rClearConf hit).2.2 (by simp [accRowClearConf])
    · have hit : accRowClearClear.matches s ha hb = true :=
        matches_always ne la lb (by simp [ma]) (by simp [mb])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | reverse => exact (forbids_of_row rClearClear hit).1 (by simp [accRowClearClear])
      | forward =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst a b
        simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst a b
        have hlt : ¬ accStamp s (hb, false) ≤ accStamp s (ha, false) := by
          simp only [accStamp, ma, mb, cut_le_iff]; omega
        exact ⟨.inl hlt, id, id⟩
    · have hit : accRowClearClear.matches s hb ha = true :=
        matches_always (Ne.symm ne) lb la (by simp [mb]) (by simp [ma])
          (by rintro _ ⟨⟩; omega) (by rintro _ ⟨⟩)
      cases p with
      | forward => exact (forbids_of_row_rev rClearClear hit).1 (by simp [accRowClearClear])
      | reverse =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst a b
        simp only [accModel, accStamp, callPublishTime, Contract_Acc.contract, Contract_Acc.clock,
          ma, mb, cut_le_iff]; omega
      | joint =>
        exfalso; apply unsup; intro a ha' b hb' _
        simp [accModel, accEvents, ma, mb] at ha' hb'; subst a b
        have hgt : ¬ accStamp s (ha, false) ≤ accStamp s (hb, false) := by
          simp only [accStamp, ma, mb, cut_le_iff]; omega
        exact ⟨.inr hgt, id, id⟩

/-- **End-to-end Atomicity for Multi-Event `Acc`.**
    Every placement satisfying `Contract_Acc.contract.rows` (including overlapping
    `mac` streams and `clear` at `+5`) publishes atomically at every physical cut,
    using automatic `physBlock` synthesis. -/
theorem acc_any_placement_publishes_atomically {P : Type} [DecidableEq P]
    (s : Sample H Method String) (delta : H → Nat)
    (phys : List (AccEv H)) (dp : phys.Nodup)
    (chrono : phys.Pairwise (fun a b => accStamp s a ≤ accStamp s b))
    (inv : ∀ e, e ∈ phys ↔ ∃ h, s.live h = true ∧ e ∈ accEvents s h)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies s Contract_Acc.contract.rows owner q)
    (publication : P → CutTime)
    (nativePub : ∀ h, s.live h = true →
      publication (owner h) = callPublishTime Contract_Acc.contract s (fun _ => 1) h)
    (cut : CutTime) (st₀ st₁ : Store (AccKey H) Nat)
    (ran : run (accStep s delta) (phys.filter (fun e => decide (accStamp s e ≤ cut))) st₀ = some st₁) :
    let m := accModel s delta phys dp chrono inv
    let recOwn : AccKey H → Option P := fun k => match k with | .inl _ => none | .inr h => some (owner h)
    ∃ atomic, run (fun p st => run (accStep s delta) (m.physBlock owner p) st)
        (q.filter (fun o => decide (publication o ≤ cut))) st₀ = some atomic ∧
      Agree (Observed recOwn (q.filter (fun o => decide (publication o ≤ cut)))) st₁ atomic := by
  let m := accModel s delta phys dp chrono inv
  let recOwn : AccKey H → Option P := fun k => match k with | .inl _ => none | .inr h => some (owner h)
  refine rows_publish_atomically_physical m CutTime.le_refl CutTime.le_trans
    (acc_rows_cover_footprints s delta phys dp chrono inv).toRowsCover
    (fun _ _ => Iff.rfl) nd sat publication nativePub recOwn ?_ cut st₀ st₁ ran
  intro e _ k wk
  cases hm : s.method e.1 <;> cases hb : e.2 <;> simp [m, accModel, accW, hm, hb] at wk
  · rcases wk with rfl | rfl
    · exact .inl rfl
    · exact .inr rfl
  · subst wk; exact .inl rfl
  · rcases wk with rfl | rfl <;> exact .inl rfl
  · rcases wk with rfl | rfl <;> exact .inl rfl

end AccExample

/-! ### Example 3: Opaque supplier with a hidden private operation -/

section OpaqueExample

inductive OpaqueEv where | pubA | priv | pubB deriving DecidableEq

private def opSample : Sample Bool Bool Empty where
  live _ := true
  method b := b
  accept b := if b then ⟨2, 0⟩ else ⟨0, 0⟩
  observe _ _ e := nomatch e

private def opRow : Interaction Bool Empty :=
  { lhs := [false], rhs := [true], restrictions := [.before, .separate], lag := .any }

private def opRows : List (Interaction Bool Empty) := [opRow]

private def opR : OpaqueEv → Option Bool → Prop
  | .pubA, _ => False
  | .priv, k => k = none
  | .pubB, k => k = none

private def opW : OpaqueEv → Option Bool → Prop
  | .pubA, k => k = none
  | .priv, k => k = none
  | .pubB, k => k = some true

private def opStep : Step OpaqueEv (Option Bool) Nat
  | .pubA, st => some (fun k => if k = none then 10 else st k)
  | .priv, st => some (fun k => if k = none then st none + 1 else st k)
  | .pubB, st => some (fun k => if k = some true then st none else st k)

private theorem opStep_local (e : OpaqueEv) : Local (opR e) (opW e) (opStep e) := by
  cases e with
  | pubA =>
    refine ⟨fun hu k hk => ?_, fun _ => ⟨by simp [opStep], fun hu hv k hk => ?_⟩⟩
    · simp only [opStep, Option.some.injEq] at hu; subst hu
      simp only [opW] at hk; simp [hk]
    · simp only [opStep, Option.some.injEq] at hu hv; subst hu hv
      simp only [opW] at hk; subst hk; simp
  | priv =>
    refine ⟨fun hu k hk => ?_, fun ag => ⟨by simp [opStep], fun hu hv k hk => ?_⟩⟩
    · simp only [opStep, Option.some.injEq] at hu; subst hu
      simp only [opW] at hk; simp [hk]
    · simp only [opStep, Option.some.injEq] at hu hv; subst hu hv
      simp only [opW] at hk; subst hk
      simpa using ag none rfl
  | pubB =>
    refine ⟨fun hu k hk => ?_, fun ag => ⟨by simp [opStep], fun hu hv k hk => ?_⟩⟩
    · simp only [opStep, Option.some.injEq] at hu; subst hu
      simp only [opW] at hk; simp [hk]
    · simp only [opStep, Option.some.injEq] at hu hv; subst hu hv
      simp only [opW] at hk; subst hk
      simpa using ag none rfl

private def opStamp : OpaqueEv → CutTime
  | .pubA => ⟨0, 0⟩
  | .priv => ⟨1, 0⟩
  | .pubB => ⟨2, 0⟩

private def opModel : OpaqueFootprintModel Bool Unit Bool Empty OpaqueEv (Option Bool) Nat CutTime where
  sample := opSample
  privates := [()]
  privatesNodup := by simp
  R := opR
  W := opW
  step := opStep
  locality := opStep_local
  phys := [.pubA, .priv, .pubB]
  physNodup := by decide
  stamp := opStamp
  chronological := by decide
  callEvents b := if b then [.pubB] else [.pubA]
  privEvents _ := [.priv]
  eventActor
    | .pubA => .inl false
    | .priv => .inr ()
    | .pubB => .inl true
  callOwned h _ e he := by cases h <;> simp at he <;> subst he <;> rfl
  privOwned u _ e he := by cases u; simp at he; subst he; rfl
  callNodup h _ := by cases h <;> simp
  privNodup _ _ := by simp
  inventory e := by cases e <;> simp [opSample]
  callPublish b := if b then ⟨2, 1⟩ else ⟨0, 1⟩
  privPublish _ := ⟨1, 1⟩
  callDeadline h _ e he := by cases h <;> simp at he <;> subst he <;> decide
  privDeadline u _ e he := by cases u; simp at he; subst he; decide
  callInternal h _ := by cases h <;> simp
  privInternal _ _ := by simp

private theorem op_priv_acyclic : Multicycle.Grouping.Acyclic opModel.privEdge := by
  intro u p
  cases p with
  | one e => exact e.1 rfl
  | snoc _ e => exact e.1 rfl

private theorem op_no_self_straddle (h : Bool) (_ : opSample.live h = true) :
    ¬ opModel.PrivBridge h h := by
  rintro ⟨u, v, hu, _, hv⟩
  cases u; cases v
  cases h
  · obtain ⟨_, _, _, a, ha, b, hb, _, hord⟩ := hv
    simp [opModel, OpaqueFootprintModel.actorEvents] at ha hb
    subst ha hb
    rcases hord with h1 | h2
    · exact (by decide : ¬ (⟨1, 0⟩ : CutTime) ≤ ⟨0, 0⟩) h1
    · exact h2 (by decide)
  · obtain ⟨_, _, _, a, ha, b, hb, _, hord⟩ := hu
    simp [opModel, OpaqueFootprintModel.actorEvents] at ha hb
    subst ha hb
    rcases hord with h1 | h2
    · exact (by decide : ¬ (⟨2, 0⟩ : CutTime) ≤ ⟨1, 0⟩) h1
    · exact h2 (by decide)

private theorem op_covers : opModel.DirectRowsCoverFootprints opRows := by
  intro ha hb _ _ ne p unsup
  have hrow : opRow ∈ opRows := by simp [opRows]
  have hit : opRow.matches opSample false true = true := by decide
  cases ha <;> cases hb
  · exact (ne rfl).elim
  · cases p with
    | reverse => exact (forbids_of_row hrow hit).1 (by simp [opRow])
    | joint => exact (forbids_of_row hrow hit).2.2 (by simp [opRow])
    | forward =>
      exfalso; apply unsup
      refine ⟨?_, ?_⟩
      · rintro ⟨_, _, _, a, ha, b, hb, _, hord⟩
        simp [opModel, OpaqueFootprintModel.actorEvents] at ha hb; subst ha hb
        rcases hord with h1 | h2
        · exact (by decide : ¬ (⟨2, 0⟩ : CutTime) ≤ ⟨0, 0⟩) h1
        · exact h2 (by decide)
      · rintro ⟨u, _, hu, _, _⟩
        cases u
        obtain ⟨_, _, _, a, ha, b, hb, _, hord⟩ := hu
        simp [opModel, OpaqueFootprintModel.actorEvents] at ha hb; subst ha hb
        rcases hord with h1 | h2
        · exact (by decide : ¬ (⟨2, 0⟩ : CutTime) ≤ ⟨1, 0⟩) h1
        · exact h2 (by decide)
  · cases p with
    | forward => exact (forbids_of_row_rev hrow hit).1 (by simp [opRow])
    | joint => exact (forbids_of_row_rev hrow hit).2.2 (by simp [opRow])
    | reverse =>
      exfalso; apply unsup
      refine ⟨?_, ?_⟩
      · rintro ⟨_, _, _, a, ha, b, hb, _, hord⟩
        simp [opModel, OpaqueFootprintModel.actorEvents] at ha hb; subst ha hb
        rcases hord with h1 | h2
        · exact (by decide : ¬ (⟨2, 0⟩ : CutTime) ≤ ⟨0, 0⟩) h1
        · exact h2 (by decide)
      · rintro ⟨u, _, hu, _, _⟩
        cases u
        obtain ⟨_, _, _, a, ha, b, hb, _, hord⟩ := hu
        simp [opModel, OpaqueFootprintModel.actorEvents] at ha hb; subst ha hb
        rcases hord with h1 | h2
        · exact (by decide : ¬ (⟨2, 0⟩ : CutTime) ≤ ⟨1, 0⟩) h1
        · exact h2 (by decide)
  · exact (ne rfl).elim

/-- **Opaque Supplier End-to-End Theorem.**
    The public placement `[false, true]` satisfies `opRows`; the bridge
    synthesizes a mixed atomic schedule `z : List (Bool ⊕ Unit)` interleaving
    the hidden private operation `()` so that every physical cut publishes
    atomically on publicly observed records. -/
theorem opaque_supplier_publishes_atomically :
    let real : opModel.Realization id [false, true] := {
      blocks := fun b => if b then [.pubB] else [.pubA]
      blocksNodup := fun p _ => by cases p <;> simp
      blocksMem := fun p _ e => by cases p <;> cases e <;> simp [opModel, opSample]
      withinCall := fun p _ a b hab _ _ => by cases p <;> simp at hab
      withinOwner := fun p _ a b hab _ _ => by cases p <;> simp at hab
      publication := fun b => if b then ⟨2, 1⟩ else ⟨0, 1⟩
      nativePub := fun h _ => by cases h <;> rfl
      recordOwner := id
      records := fun e _ k wk => by
        cases e <;> simp [opModel, opW] at wk <;> subst wk
        · exact .inl rfl
        · exact .inl rfl
        · exact .inr ⟨true, rfl, rfl⟩
      method := fun p st => run opStep (if p then [.pubB] else [.pubA]) st
      cert := fun _ _ _ => rfl
      privMethod := fun _ st => run opStep [.priv] st
      privCert := fun _ _ _ => rfl
    }
    ∃ z : List (Bool ⊕ Unit), z.Nodup ∧ Multicycle.Grouping.publics z = [false, true] ∧
      ∀ (cut : CutTime) (s t : Store (Option Bool) Nat),
        run opStep (opModel.phys.filter (fun e => decide (opStamp e ≤ cut))) s = some t →
        ∃ atomic,
          run real.mixedMethod (z.filter (fun o => decide (real.mixedPublish o ≤ cut))) s = some atomic ∧
          Agree (Observed real.recordOwner
            ([false, true].filter (fun o => decide (real.publication o ≤ cut)))) t atomic := by
  have sat : Satisfies opSample opRows id [false, true] :=
    ((check_iff opSample opRows [false, true] (fun a _ => by cases a <;> simp) id [false, true]).mp
      (by decide)).2
  exact opaque_rows_publish_atomically opModel CutTime.le_refl CutTime.le_trans
    op_priv_acyclic op_no_self_straddle op_covers.toRowsCover (by decide) sat _

end OpaqueExample

/-! ### Example 4: Enclosing parent with delayed owner publication -/

section EnclosingExample

open Contract_Reg (Method)

private def encSample : Sample Bool Method String where
  live _ := true
  method b := if b then .m_read else .m_write
  accept b := if b then ⟨1, 0⟩ else ⟨0, 0⟩
  observe _ _ _ := false

/-- An enclosing parent delays `write@0`'s owner to publish at cycle 5 and
    places `read@1`'s owner to publish at cycle 6 (respecting public visibility
    `5 ≤ 6`). The bridge proves atomic publication at every cut using only the
    public rows. -/
theorem enclosing_delayed_publishes_atomically (val : Bool → Nat) (cut : CutTime)
    (st₀ st₁ : Store (RegKey Bool) Nat)
    (ran : run (regStep encSample val)
      (([false, true] : List Bool).filter (fun e => decide (regStamp encSample e ≤ cut))) st₀ = some st₁) :
    let pub : Bool → CutTime := fun b => if b then ⟨6, 1⟩ else ⟨5, 1⟩
    ∃ atomic, run (fun b st => run (regStep encSample val) [b] st)
        (([false, true] : List Bool).filter (fun o => decide (pub o ≤ cut))) st₀ = some atomic ∧
      Agree (Observed (fun k => k)
        (([false, true] : List Bool).filter (fun o => decide (pub o ≤ cut)))) st₁ atomic := by
  let m := regModel encSample val [false, true] (by decide) (by decide) (fun h => by cases h <;> simp [encSample])
  let pub : Bool → CutTime := fun b => if b then ⟨6, 1⟩ else ⟨5, 1⟩
  let real : m.Realization id [false, true] := {
    blocks := fun b => [b]
    blocksNodup := fun _ _ => by simp
    blocksMem := fun p _ e => by
      simp [m, regModel, encSample]
    withinCall := fun _ _ _ _ hab _ _ => by simp at hab
    withinOwner := fun _ _ _ _ hab _ _ => by simp at hab
    publication := pub
    recordOwner := id
    records := fun e _ k wk => by
      cases e <;> simp [m, regModel, regW, encSample] at wk <;> subst wk
      · exact .inl rfl
      · exact .inr rfl
    method := fun b st => run (regStep encSample val) [b] st
    cert := fun _ _ _ => rfl
  }
  have sat : Satisfies encSample Contract_Reg.contract.rows id [false, true] :=
    ((check_iff encSample Contract_Reg.contract.rows [false, true]
      (fun a _ => by cases a <;> simp) id [false, true]).mp (by decide)).2
  have enclose : ∀ h, encSample.live h = true → m.callPublish h ≤ real.publication h := by
    intro h _
    cases h
    · exact .inl (show (0 : Int) < 5 by decide)
    · exact .inl (show (1 : Int) < 6 by decide)
  have visible : ∀ ha hb, encSample.live ha = true → encSample.live hb = true →
      ha ≠ hb → ha ≠ hb → ImpliesForbid encSample Contract_Reg.contract.rows ha hb .reverse →
      real.publication ha ≤ real.publication hb := by
    intro ha hb _ _ ne _ forb
    cases ha <;> cases hb
    · exact (ne rfl).elim
    · exact .inl (show (5 : Int) < 6 by decide)
    · exfalso
      have atRev : At (id true) (id false) [false, true] .reverse :=
        (before_cons ..).mpr (.inl ⟨rfl, by simp⟩)
      exact satisfies_not_impliesForbid encSample Contract_Reg.contract.rows (by decide) sat
        atRev forb
    · exact (ne rfl).elim
  exact rows_publish_atomically_enclosing m CutTime.le_refl CutTime.le_trans CutTime.le_total
    (reg_rows_cover_footprints encSample val [false, true] (by decide) (by decide)
      (fun h => by cases h <;> simp [encSample])).toRowsCover
    (by decide) sat real enclose visible cut st₀ st₁ ran

/-- **Visibility Sharpness Counterexample.**
    If `owner false` (`write@0`) delays publication to cycle 5 while interfering
    `owner true` (`read@1`) publishes early at cycle 3, then at cut `⟨3, 1⟩`
    only `owner true` is published yet the physical prefix already executed
    `write@0`, so the observed read value disagrees (`42 ≠ 0`). -/
theorem enclosing_visibility_violation_breaks_atomicity :
    let val : Bool → Nat := fun _ => 42
    let cut : CutTime := ⟨3, 1⟩
    let pub : Bool → CutTime := fun b => if b then ⟨3, 1⟩ else ⟨5, 1⟩
    let init : Store (RegKey Bool) Nat := fun _ => 0
    ∃ stPhys stAtom,
      run (regStep encSample val)
        (([false, true] : List Bool).filter (fun e => decide (regStamp encSample e ≤ cut))) init = some stPhys ∧
      run (fun b st => run (regStep encSample val) [b] st)
        (([false, true] : List Bool).filter (fun o => decide (pub o ≤ cut))) init = some stAtom ∧
      stPhys (some true) ≠ stAtom (some true) := by
  dsimp only
  refine ⟨_, _, rfl, rfl, by decide⟩

end EnclosingExample

end Schedcheck.Multicycle.RowFootprintExamples
