import OrderExport

/-! Executable reference interpreter for the occurrence-order fragment.
    The selected occurrences, guards, cuts and candidate owner order are
    inputs. Production code can use indexed masks and grouped scans. -/
namespace Multicycle.Annotations
open ProtectedCut (Before)

variable {P H M G : Type} [DecidableEq P] [DecidableEq H] [DecidableEq M]

def obeys (a b : P) (q : List P) : Restriction → Bool
  | .separate => decide (a ≠ b)
  | .before => decide (a = b) || decide ((a,b) ∈ PrincipalSource.pairs q)
  | .after => decide (a = b) || decide ((b,a) ∈ PrincipalSource.pairs q)

theorem obeys_iff (a b : P) (q : List P) (k : Restriction) :
    obeys a b q k = true ↔ Holds a b q k := by
  cases k <;> simp [obeys,Holds,Before] <;> grind

def check (s : Sample H M G) (rows : List (Interaction M G)) (ids : List H)
    (owner : H → P) (q : List P) : Bool :=
  decide q.Nodup &&
  (ids.all fun a => !s.live a || decide (owner a ∈ q)) &&
  ids.all fun a => ids.all fun b => (selected s rows a b).all (obeys (owner a) (owner b) q)

theorem check_iff (s : Sample H M G) (rows : List (Interaction M G)) (ids : List H)
    (covered : ∀ a, s.live a = true → a ∈ ids) (owner : H → P) (q : List P) :
    check s rows ids owner q = true ↔ q.Nodup ∧ Satisfies s rows owner q := by
  simp only [check,Bool.and_eq_true,decide_eq_true_eq,List.all_eq_true, Bool.or_eq_true,
    Bool.not_eq_true',obeys_iff]
  constructor
  · rintro ⟨⟨nd,present⟩,pairs⟩
    refine ⟨nd,fun a live => (present a (covered a live)).resolve_left (by simp [live]),?_⟩
    intro a b r hr hit k use
    have active : s.live a = true ∧ s.live b = true := by
      simp only [Interaction.matches,Bool.and_eq_true] at hit
      grind
    exact pairs _ (covered a active.1) _ (covered b active.2) _
      ((selected_iff s rows a b k).mpr ⟨r,hr,hit,use⟩)
  · rintro ⟨nd,live,all⟩
    refine ⟨⟨nd,fun a _ => ?_⟩,?_⟩
    · cases h : s.live a with
      | false => exact .inl rfl
      | true => exact .inr (live _ h)
    · intro a _ b _ k h
      obtain ⟨r,hr,hit,used⟩ := (selected_iff s rows a b k).mp h
      exact all _ _ _ hr hit _ used

namespace Examples

inductive Method where
  | read | write | mac | clear | enq | deq | step | probe
  deriving DecidableEq
open Method

abbrev Rule := Interaction Method Bool

def reg : List Rule := [
  {lhs := [read], rhs := [write], restrictions := [.before]},
  {lhs := [write], rhs := [write], restrictions := [.before,.after,.separate]},
  {lhs := [read], rhs := [write], restrictions := [.before], lag := ⟨some 1,none⟩},
  {lhs := [write], rhs := [read,write], restrictions := [.before], lag := ⟨some 1,none⟩},
  {lhs := [write], rhs := [read], restrictions := [.separate], lag := ⟨some 1,none⟩}]

def fifo (bypass : Bool) : List Rule := [
  {lhs := [enq], rhs := [enq], restrictions := [.before,.after,.separate]},
  {lhs := [deq], rhs := [deq], restrictions := [.before,.after,.separate]},
  {lhs := [if bypass then enq else deq], rhs := [if bypass then deq else enq],
    restrictions := [.before,.separate]}]

def pair (a b : Method) (t u : Nat) (flag := true) : Sample Bool Method Bool :=
  ⟨fun _ => true, fun i => if i then b else a,
    fun i => ⟨if i then u else t,0⟩,fun _ _ _ => flag⟩

def test (rules : List Rule) (s : Sample Bool Method Bool) (same := false)
    (order := [false,true]) : Bool :=
  check s rules [false,true] (fun i => if same then false else i) order

theorem register :
    test reg (pair read write 0 0) true [false] = true ∧
    test reg (pair write read 1 2) true [false] = false ∧
    test reg (pair write read 1 2) = true ∧
    test reg (pair write read 1 2) false [true,false] = false ∧
    test reg (pair write write 0 0) = false ∧
    test reg (pair read read 0 0) false [true,false] = true := by decide

theorem fifo_order :
    test (fifo true) (pair enq deq 0 0) = true ∧
    test (fifo false) (pair enq deq 0 0) = false ∧
    test (fifo false) (pair enq deq 0 0) false [true,false] = true ∧
    test (fifo true) (pair enq deq 0 0) false [true,false] = false ∧
    test (fifo true) (pair enq deq 0 0) true [false] = false := by decide

def hazards : List Rule := [
  {lhs := [mac],rhs := [clear],restrictions := [.before,.after,.separate],
    lag := ⟨some 0,some 4⟩},
  {lhs := [mac],rhs := [clear],restrictions := [.before],lag := ⟨some 5,none⟩},
  {lhs := [step],rhs := [probe],restrictions := [.before,.after,.separate],
    lag := .atCycle (-2), guard := .signal true}]

theorem timing :
    test hazards (pair mac clear 0 4) = false ∧
    test hazards (pair mac clear 0 5) = true ∧
    test hazards (pair mac clear 0 5) false [true,false] = false ∧
    test hazards (pair step probe 2 0) = false ∧
    test hazards (pair step probe 2 0 false) = true ∧
    test hazards (pair step probe 0 2) = true ∧
    test hazards (pair mac clear 0 5) false [false] = false ∧
    test hazards (pair mac clear 0 5) false [false,true,true] = false := by decide

end Examples
end Multicycle.Annotations
#audit_multicycle
