import PairFootprints
import Contract_PairPlan

/-! Infer clocks for the two outer MkPair operations. The child interface
fixes the accesses. The client supplies the bodies and chooses which
order decisions and completion times are observable. -/
open Multicycle.Annotations Multicycle.Annotations.TimingInference Multicycle.ClockSearch
namespace Schedcheck.Multicycle.PairTiming
open GeneratedPair (two)

abbrev family (last : Nat) := GeneratedPair.template Bool last
abbrev Proposal (last : Nat) := TimingProgram.Solution Bool (Fin (last+1))
abbrev g := family 2
abbrev Solution := Proposal 2

def candidates := List.finRange 3

def traffic (d : Nat) := [two d]

/-- Only ask to launch the immediate operation at +d in forward order.
Immediate completes at acceptance. Leave the delayed cut unbounded. -/
def forward (d : Nat) : Requirements Bool where
  publish x := if x then {} else .atClock 0
  requests := [⟨true,false,d,.forward,true⟩]

/-- Ask also for the boundary between forbidden and permitted forward
orders of two delayed operations. No write clock is supplied. -/
def spacing (d : Nat) : Requirements Bool :=
  { forward d with requests := [⟨true,true,(d:Int)-1,.forward,false⟩,
    ⟨true,true,d,.forward,true⟩] ++ (forward d).requests }

def clocks (s : Solution) := (s.1.val, s.2 true, s.2 false)

def choices (r : Requirements Bool) (d : Nat) :=
  (g.alternatives candidates r (traffic d) d).map clocks

def inferred (r : Requirements Bool) (d : Nat) :=
  (g.infer candidates r (traffic d)).map clocks

def choose (k : Fin 3) (p : Nat) : Solution := (k,fun x => if x then p else 0)

theorem clocks_injective (a b : Solution) (h : clocks a = clocks b) : a = b := by
  simp only [clocks,Prod.mk.injEq] at h
  exact Prod.ext (Fin.ext h.1) (funext fun x => by cases x; exact h.2.2; exact h.2.1)

/-- Read the independent public table, failing if it is outside the
unconditional fragment. The method encoding is the same as in the body. -/
def method : Contract_PairPlan.Method → Bool
  | .m_delayed => true
  | .m_immediate => false

def port (x : Bool) : Contract_PairPlan.Method :=
  if x then .m_delayed else .m_immediate

def target : List (Horizon.Line Bool) :=
  let raw := (Contract_PairPlan.contract 0).rows.mapM Horizon.Line.read?
  (raw.get (by decide)).map fun l => ⟨method l.lhs,method l.rhs,l.lag,l.bans⟩

theorem target_eq (d : Nat) :
    (target.map fun l => (⟨port l.lhs,port l.rhs,l.lag,l.bans⟩ :
      Horizon.Line Contract_PairPlan.Method).row) = (Contract_PairPlan.contract d).rows := rfl

/-- Use only the public rows, with neither completion clock pinned. -/
def floating : Requirements Bool where
  exactRows := some target

/-- Keep immediate publication fixed at acceptance. -/
def rowSpec : Requirements Bool where
  publish := (forward 3).publish
  exactRows := some target

/-- An observable completion is binding, even if the same rows would
permit an earlier publication. -/
def contract (d : Nat) : Requirements Bool :=
  { rowSpec with publish := fun x => .atClock ((Contract_PairPlan.contract d).clock (port x)).publish }

section
variable {last : Nat}

private theorem sites (s : Proposal last) (x : Bool) : ((family last).pattern s).sites x = [false,true] := rfl

private theorem time (s : Proposal last) (x j : Bool) :
    ((family last).pattern s).time x j = ⟨if x && j then s.1.val else 0,j.toNat⟩ := by
  cases x <;> cases j <;> rfl

private theorem pub (s : Proposal last) (x : Bool) :
    ((family last).pattern s).publish x = ⟨s.2 x,2⟩ := rfl

private theorem le (a b c e : Int) :
    (⟨a,b⟩ : CutTime) ≤ ⟨c,e⟩ ↔ a < c ∨ (a = c ∧ b ≤ e) := Iff.rfl

/-- The first put must precede the second total. The two publication
offsets cancel, so the spacing identifies the actual write clock. -/
theorem self_forward (s : Proposal last) (d : Nat) :
    ((family last).pattern s).test true true (.lag d) .forward = true ↔ s.1.val < d := by
  have hit (i j : Bool) : ((family last).pattern s).interferes true i true j = (i || j) := by
    change (g.placement 0).interferes true i true j = _
    cases i <;> cases j <;> decide
  simp [Horizon.Pattern.test,Horizon.Pattern.permits,Horizon.Pattern.permitsWith,
    Horizon.Pattern.cutOrder,sites,time,pub,hit,
    Horizon.Bin.flip,Horizon.leAt,Horizon.Offset.atTime,Bool.toNat,le] <;> omega

/-- Across the two operations the order also constrains the cuts.
Publication equality is allowed, a collision at the write clock is not. -/
theorem cross_forward (s : Proposal last) (d : Nat) :
    ((family last).pattern s).test true false (.lag d) .forward = true ↔
      s.1.val < d ∧ s.2 true ≤ d + s.2 false := by
  have hit (i j : Bool) : ((family last).pattern s).interferes true i false j = true := by
    change (g.placement 0).interferes true i false j = _
    cases i <;> cases j <;> decide
  simp [Horizon.Pattern.test,Horizon.Pattern.permits,Horizon.Pattern.permitsWith,
    Horizon.Pattern.cutOrder,sites,time,pub,hit,
    Horizon.Bin.flip,Horizon.leAt,Horizon.Offset.atTime,Bool.toNat,le] <;> omega

theorem determined (d : Nat) (s : Proposal last)
    (ok : (family last).Admits (List.finRange (last+1)) (spacing (d+1)) (traffic (d+1)) s) :
    s.1.val = d ∧ d ≤ s.2 true ∧ s.2 true ≤ d+1 ∧ s.2 false = 0 := by
  have before := ok.2.2.2.2.1
  simp only [spacing,forward,List.cons_append,List.nil_append,List.forall_mem_cons,
    Placement.answers,beq_iff_eq,Int.natCast_add,Int.natCast_one,Int.add_sub_cancel] at before
  have earlier : ¬ ((family last).pattern s).test true true (.lag d) .forward = true :=
    fun eq => Bool.false_ne_true (before.1.symm.trans eq)
  have later := (self_forward s (d+1)).mp before.2.1
  rw [self_forward] at earlier
  have bounds := ok.2.2.2.1
  have due := ((((family last).placement s.1).bounds_iff (spacing (d+1)) s.2 true).mp
    (bounds true)).2 true (by change true ∈ [false,true]; decide)
  change (((family last).pattern s).time true true).atTime 0 ≤
    (((family last).pattern s).publish true).atTime 0 at due
  simp only [time,pub,Horizon.Offset.atTime,Bool.and_true,ite_true,le] at due
  have cross := ok.2.2.2.2.1 ⟨true,false,d+1,.forward,true⟩ (by simp [spacing,forward])
  have hi := (cross_forward s (d+1)).mp (beq_iff_eq.mp cross)
  have zero : s.2 false ≤ 0 := (bounds false).2
  omega

/-- The self rows alone force the write clock, for an arbitrarily
wide implementation and with neither publication clock given. -/
theorem write_clock {r : Requirements Bool} {s : Proposal last}
    (table : r.exactRows = some target) (ok : ((family last).placement s.1).Fits r s.2) :
    s.1.val = 2 := by
  have bit (n : Nat) := congrArg Mask.forward
    (((family last).placement s.1).all_masks r ok table true true (.lag n)).symm
  have later : ((family last).pattern s).test true true (.lag 3) .forward = true :=
    (bit 3).trans (by decide)
  have earlier : ((family last).pattern s).test true true (.lag 2) .forward = false :=
    (bit 2).trans (by decide)
  have lo : ¬ s.1.val < 2 := fun h => Bool.false_ne_true
    (earlier.symm.trans ((self_forward s 2).mpr h))
  have hi := (self_forward s 3).mp later
  omega

/-- Increasing the encoding span without moving a call preserves
every native clock and the complete timing problem. -/
theorem resize {size : Nat} {k : Fin (last+1)} {j : Fin (size+1)} (eq : k.val = j.val)
    (r : Requirements Bool) (xs : List (Launches Bool Bool)) (p : Bool → Nat) :
    (family last).Admits (List.finRange _) r xs (k,p) ↔
      (family size).Admits (List.finRange _) r xs (j,p) := by
  have times : ((family last).placement k).time = ((family size).placement j).time := by
    funext x i
    change ((family last).pattern (k,p)).time x i = ((family size).pattern (j,p)).time x i
    rw [time,time]
    simp only [eq]
  have same : (family last).placement k = (family size).placement j := by
    change {(family size).placement j with time := ((family last).placement k).time} = _
    rw [times]
  have calls (t : Nat) :
      Multicycle.SparseSchedule.actual t ((family last).schedule k).body =
      Multicycle.SparseSchedule.actual t ((family size).schedule j).body := by
    funext l
    rcases l with ⟨m,v,base⟩
    rw [TimingProgram.actual_eq,TimingProgram.actual_eq,times]
    rfl
  simp only [TimingProgram.Admits,List.mem_finRange,PhaseSchedule.groupsAt,calls,same]

end

/-- Neither placement nor publication follows from one passing trace. -/
theorem forward_choices : choices (forward 3) 3 =
    [(0,0,0),(0,1,0),(0,2,0),(0,3,0),(1,1,0),(1,2,0),(1,3,0),(2,2,0),(2,3,0)] := by
  decide

theorem sparse_choices : choices (spacing 3) 3 = [(2,2,0),(2,3,0)] ∧
    inferred (spacing 3) 3 = [(2,2,0)] ∧ inferred (spacing 2) 2 = [(1,1,0)] := by decide

/-- These diagnostics quantify over all feasible publication times.
The canonical answer alone would conceal the optional extra cycle. -/
theorem forced :
    g.forcedPlacement? candidates (spacing 3) (traffic 3) Fin.val = some 2 ∧
    g.forcedPublication? candidates (spacing 3) (traffic 3) true = none ∧
    g.forcedPublication? candidates (spacing 3) (traffic 3) false = some 0 := by decide

theorem exact_choices : choices rowSpec 3 = [(2,2,0),(2,3,0)] ∧
    inferred rowSpec 3 = [(2,2,0)] := by decide

theorem pinned : inferred (contract 2) 3 = [(2,2,0)] ∧
    inferred (contract 3) 3 = [(2,3,0)] ∧ inferred (contract 1) 3 = [] := by decide

/-- The order of the placement candidates is a policy decision. It
has no effect on the earliest publication for any given placement. -/
theorem priority :
    inferred (forward 3) 3 = [(0,0,0),(1,1,0),(2,2,0)] ∧
    (g.select candidates.reverse (forward 3) (traffic 3)).map clocks = some (2,2,0) ∧
    g.forcedPlacement? candidates (forward 3) (traffic 3) Fin.val = none := by decide

/-- The specified spacing constrains the masks, while the supplied
traffic is checked separately against the real native child. -/
theorem collision : g.native (traffic 2) 2 = false ∧
    inferred (spacing 3) 2 = [] := by decide

/-- The list printed for inspection represents the complete solution
set, including the immediate clock. -/
theorem recovered (s : Solution) :
    g.Admits candidates rowSpec (traffic 3) s ↔ s = choose 2 2 ∨ s = choose 2 3 := by
  have cap (ok : g.Admits candidates rowSpec (traffic 3) s) : ∀ x, s.2 x ≤ 3 := by
    have all := (g.placement s.1).all_masks rowSpec ok.2.2 rfl true false (.lag 3)
    have test : (g.pattern s).test true false (.lag 3) .forward = true :=
      (congrArg Mask.forward all.symm).trans (by decide)
    have hi := (cross_forward s 3).mp test
    have zero : s.2 false ≤ 0 := (ok.2.2.2.1 false).2
    intro x; cases x <;> omega
  have mem : clocks s ∈ choices rowSpec 3 ↔ g.Admits candidates rowSpec (traffic 3) s := by
    rw [← and_iff_left_of_imp cap,← g.alternatives_iff candidates rowSpec (traffic 3) 3 s.1 s.2]
    exact ⟨fun h => by
      obtain ⟨a,ha,eq⟩ := List.mem_map.mp h
      exact clocks_injective a s eq ▸ ha, List.mem_map_of_mem⟩
  rw [← mem,exact_choices.1]
  simp only [List.mem_cons,List.not_mem_nil,or_false]
  exact or_congr ⟨clocks_injective s (choose 2 2),congrArg clocks⟩
    ⟨clocks_injective s (choose 2 3),congrArg clocks⟩

/-- The three-cycle search is complete for *any* implementation span.
Here only the immediate publication is pinned. The rows determine the
delayed write and leave exactly one optional cycle of publication slack. -/
theorem complete {last : Nat} (s : Proposal last) :
    (family last).Admits (List.finRange _) rowSpec (traffic 3) s ↔
      s.1.val = 2 ∧ (s.2 true = 2 ∨ s.2 true = 3) ∧ s.2 false = 0 := by
  by_cases small : s.1.val < 3
  · let k : Fin 3 := ⟨s.1.val,small⟩
    have code (p : Nat) : (k,s.2) = choose 2 p ↔
        s.1.val = 2 ∧ s.2 true = p ∧ s.2 false = 0 := by
      have eq : (k,s.2) = choose 2 p ↔ clocks (k,s.2) = clocks (choose 2 p) :=
        ⟨congrArg clocks,clocks_injective _ _⟩
      rw [eq]
      simp [clocks,choose,k]
    rw [resize (size := 2) (k := s.1) (j := k) rfl rowSpec (traffic 3) s.2]
    change g.Admits candidates rowSpec (traffic 3) (k,s.2) ↔ _
    rw [recovered,code,code]
    grind
  · exact iff_of_false (fun ok => small (by
      have := write_clock (s := s) (r := rowSpec) rfl ok.2.2
      omega)) (fun h => small (by omega))

def Found (r : Requirements Bool) (d : Nat) (s : Solution) :=
  g.select candidates r (traffic d) = some s

private theorem singleton {r : Requirements Bool} {d : Nat} {s : Solution}
    (one : inferred r d = [clocks s]) : Found r d s := by
  obtain ⟨a,tail,eq,first,_⟩ := List.map_eq_cons_iff.mp one
  rw [Found,TimingProgram.select,eq,clocks_injective a s first]
  rfl

theorem standard : Found (spacing 3) 3 (choose 2 2) := singleton sparse_choices.2.1
theorem faster : Found (spacing 2) 2 (choose 1 1) := singleton sparse_choices.2.2
theorem from_rows : Found rowSpec 3 (choose 2 2) := singleton exact_choices.2
theorem held : Found (contract 3) 3 (choose 2 3) := singleton pinned.2.1

theorem unanchored : Found floating 3 (choose 2 2) := singleton (by decide)

/-- There are infinitely many answers when neither cut is fixed.
The earliest one still gives a deterministic concrete schedule. -/
theorem all_delays (n : Nat) :
    g.Admits candidates floating (traffic 3) (2,fun x => (choose 2 2).2 x + n) :=
  g.delay candidates floating (traffic 3)
    (g.selected candidates floating (traffic 3) unanchored).1 (fun _ => rfl) n

theorem neither_forced (x : Bool) :
    g.forcedPublication? candidates floating (traffic 3) x = none :=
  g.unpinned candidates floating (traffic 3) (fun _ => rfl) x

variable {r : Requirements Bool} {d : Nat} {s : Solution}

/-- A timing with no user-supplied proof of the site deadlines. -/
def timing (h : Found r d s) : PairFootprints.Timing :=
  PairFootprints.Timing.ofFits (sol := s) (g.selected candidates r (traffic d) h).1.2.2

/-- Each clock choice independently regenerates the input table.
The two depths differ and the signed comparisons cover both tails. -/
theorem regenerated :
    PairFootprints.rows (timing from_rows) = target.map Horizon.Line.row ∧
    PairFootprints.rows (timing held) = target.map Horizon.Line.row := by
  have same (τ : PairFootprints.Timing)
      (lines : (PairFootprints.pattern τ).compact g.names (PairFootprints.depth τ) = target)
      (ok : (PairFootprints.pattern τ).check g.names (PairFootprints.depth τ) target = true) :
      PairFootprints.rows τ = target.map Horizon.Line.row := by
    change (PairFootprints.pattern τ).generate g.names (PairFootprints.depth τ) = _
    simp only [Horizon.Pattern.generate,lines,ok,ite_true]
  exact ⟨same _ (by decide) (by decide), same _ (by decide) (by decide)⟩

/-- A matching table is exact on arbitrary live calls, including
traffic never used to select a placement. -/
theorem exact_rows {H V : Type} [DecidableEq H] {a : Sample H Bool Empty}
    (arg : H → V) (ops : MkPair.Ops V) (E : Modular.EqC V) (u : MkPair.St → Nat → V)
    (i : Inventory a) (h : Found rowSpec d s) {x y : H}
    (lx : a.live x = true) (ly : a.live y = true) (ne : x ≠ y) (pos : Position) :
    Forbids a (target.map Horizon.Line.row) x y pos ↔
      ¬ (PairFootprints.model (timing h) arg ops E u i).Supports x y pos :=
  (g.placement s.1).matched rowSpec (g.selected candidates _ _ h).1.2.2 rfl
    (PairFootprints.describes (timing h) arg ops E u i) lx ly ne pos

end Schedcheck.Multicycle.PairTiming
