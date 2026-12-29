import CallInventory
import RowFootprintBridge
import HorizonRows
import Initiation
import RowGate

/-! The supplier describes one method at a time. Its emitted register
    program runs on a snapshot at issue. A private result and buffered
    writes survive until observation and writeback. The caller presents
    at most one request per clock. No pair table is an input. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.ValueFlow
open Multicycle.ValueFlow.Composition

namespace Schedcheck.Multicycle.MethodBody

variable {M K V : Type}

/-- Physical offsets come from the selected implementation. A rigid
    supplier may additionally fix its logical publication point. -/
structure Timing where
  writeback : Nat := 0
  latency : Nat := 0
  fixedPublish : Option Nat := none
  deriving Repr

structure Request where
  publish : Option Nat := none
  latency : Option Nat := none
  ii : Option Nat := none
  deriving Repr

structure Contract (M K : Type) where
  names : List M
  full : ∀ m, m ∈ names
  idle : M
  access : M → Horizon.Access K
  timing : M → Timing
  ask : M → Request := fun _ => {}

abbrev File (K V : Type) := Option K → V

def reads (a : Horizon.Access K) : Option K → Prop
  | none => False
  | some k => k ∈ a.reads

def writes (a : Horizon.Access K) : Option K → Prop
  | none => True
  | some k => k ∈ a.writes

/-- An invocation must be total on this fragment. The read set covers
    every returned value and write, including implicit dependencies. -/
structure Method (a : Horizon.Access K) (V : Type) where
  exec : V → File K V → Option (File K V)
  total : ∀ x s, ∃ out, exec x s = some out
  locality : ∀ x, Local (reads a) (writes a) (exec x)

namespace Contract
variable (c : Contract M K)

abbrev Bodies (V : Type) := (m : M) → Method (c.access m) V

def publication (m : M) : Nat :=
  let t := c.timing m
  (c.ask m).publish.getD (t.fixedPublish.getD t.writeback)

inductive Stage where
  | issue
  | writeback
  deriving Repr, DecidableEq
open Stage

def atStage (m : M) : Stage → Horizon.Offset
  | issue => ⟨0,0⟩
  | writeback => ⟨(c.timing m).writeback,1⟩

def shared (m : M) : Stage → Horizon.Access K
  | issue => ⟨(c.access m).reads, []⟩
  | writeback => ⟨[], (c.access m).writes⟩

def pattern [DecidableEq K] : Horizon.Pattern M Stage where
  sites _ := [issue, writeback]
  time := c.atStage
  publish m := ⟨c.publication m, 2⟩
  interferes m i n j := (c.shared m i).conflicts (c.shared n j)

def rows [DecidableEq M] [DecidableEq K] : List (Interaction M Empty) :=
  c.pattern.generate c.names (c.pattern.depth c.names)

def gate [DecidableEq M] [DecidableEq K] := RowGate.infer c.rows (fun _ => false)

abbrev Event := Nat × Stage
abbrev Key (K : Type) := K ⊕ (Nat × Option K)
abbrev State (K V : Type) := Store (Key K) V

variable (b : c.Bodies V) (arg : Nat → V) (xs : Delay.Stream M)

def methodAt (h : Nat) : M := (xs h).getD c.idle

def active (h : Nat) : Horizon.Access K := c.access (c.methodAt xs h)

def R (e : Event) : Key K → Prop
  | .inl k => k ∈ (c.shared (c.methodAt xs e.1) e.2).reads
  | .inr (h,j) => h = e.1 ∧ e.2 = writeback ∧ writes (c.active xs h) j

def W (e : Event) : Key K → Prop
  | .inl k => k ∈ (c.shared (c.methodAt xs e.1) e.2).writes
  | .inr (h,j) => h = e.1 ∧ e.2 = issue ∧ writes (c.active xs h) j

def focus (h : Nat) (s : State K V) : File K V
  | none => s (.inr (h,none))
  | some k => s (.inl k)

variable [DecidableEq K]

def capture (h : Nat) (s : State K V) (out : File K V) : State K V
  | .inl k => s (.inl k)
  | .inr (i,j) => if i = h ∧ (j.all fun k => decide (k ∈ (c.active xs h).writes)) then out j
                  else s (.inr (i,j))

def commit (h : Nat) (s : State K V) : State K V
  | .inl k => if k ∈ (c.active xs h).writes then s (.inr (h,some k)) else s (.inl k)
  | .inr v => s (.inr v)

def step : Step Event (Key K) V
  | (h,issue), s =>
    ((b (c.methodAt xs h)).exec (arg h) (focus h s)).map (c.capture xs h s)
  | (h,writeback), s => some (c.commit xs h s)

theorem step_total (e : Event) (s : State K V) : ∃ t, c.step b arg xs e s = some t := by
  rcases e with ⟨h,_|_⟩
  · obtain ⟨out, eq⟩ := (b (c.methodAt xs h)).total (arg h) (focus h s)
    exact ⟨_, by rw [step, eq]; rfl⟩
  · exact ⟨_, rfl⟩

theorem step_local (e : Event) :
    Local (c.R xs e) (c.W xs e) (c.step b arg xs e) := by
  rcases e with ⟨h,_|_⟩
  · constructor
    · intro s u eq k untouched
      obtain ⟨out,_,rfl⟩ := Option.map_eq_some_iff.mp eq
      rcases k with k | ⟨i,_|k⟩
      · rfl
      · simp [W, writes] at untouched
        simp [capture, untouched]
      · simp [W, writes] at untouched
        simp [capture, Option.all]
        intro e hit
        subst i
        exact (untouched rfl hit).elim
    · intro s t agree
      have same : Agree (reads (c.active xs h)) (focus h s) (focus h t) := by
        rintro (_|k) hit
        · contradiction
        · exact agree (.inl k) hit
      obtain ⟨fail,values⟩ := ((b (c.methodAt xs h)).locality (arg h)).reads same
      refine ⟨by simp only [step, Option.map_eq_none_iff, fail], ?_⟩
      intro u v left right k written
      obtain ⟨a,ha,rfl⟩ := Option.map_eq_some_iff.mp left
      obtain ⟨d,hd,rfl⟩ := Option.map_eq_some_iff.mp right
      rcases k with k | ⟨i,j⟩
      · simp [W,shared] at written
      · obtain ⟨rfl,_,hit⟩ := written
        have eq := values ha hd j hit
        cases j with
        | none => simpa [capture] using eq
        | some k =>
          change k ∈ (c.active xs _).writes at hit
          simpa [capture, Option.all, hit] using eq
  · constructor
    · intro s u eq k untouched
      cases Option.some.inj eq
      cases k with
      | inl k =>
        change k ∉ (c.active xs h).writes at untouched
        simp [commit, untouched]
      | inr => rfl
    · intro s t agree
      refine ⟨by simp [step], ?_⟩
      intro u v left right k written
      cases Option.some.inj left
      cases Option.some.inj right
      cases k with
      | inl k =>
        change k ∈ (c.active xs h).writes at written
        simpa [commit, written] using agree (.inr (h,some k)) ⟨rfl,rfl,written⟩
      | inr v => simp [W] at written

def events (h : Nat) : List Event := [(h,issue), (h,writeback)]

/-- Install the atomic program's entire shared post-state. The proof
    uses the frame condition even on registers that were never read. -/
def install (h : Nat) (s : State K V) (out : File K V) : State K V
  | .inl k => out (some k)
  | .inr v => c.capture xs h s out (.inr v)

def invoke (h : Nat) (s : State K V) :=
  ((b (c.methodAt xs h)).exec (arg h) (focus h s)).map (c.install xs h s)

theorem one_method (h : Nat) (s : State K V) :
    run (c.step b arg xs) (events h) s = c.invoke b arg xs h s := by
  obtain ⟨out, eq⟩ := (b (c.methodAt xs h)).total (arg h) (focus h s)
  simp only [events, run, step, invoke, eq, Option.map_some, Option.bind_some, Option.some.injEq]
  funext key
  cases key with
  | inr => rfl
  | inl k =>
    by_cases hit : k ∈ (c.active xs h).writes
    · simp [commit, capture, install, hit, Option.all]
    · have frame := ((b (c.methodAt xs h)).locality (arg h)).frame eq (some k) hit
      simpa [commit, capture, install, hit, focus] using frame.symm

theorem progress (es : List Event) (s : State K V) :
    ∃ t, run (c.step b arg xs) es s = some t := by
  induction es generalizing s with
  | nil => exact ⟨s,rfl⟩
  | cons e es ih =>
    obtain ⟨mid, first⟩ := c.step_total b arg xs e s
    rw [run, first]
    exact ih mid

end Contract
end Schedcheck.Multicycle.MethodBody
