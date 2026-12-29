import Modular
import Multicycle.Compliance
import Multicycle.Typed
import Multicycle.ProofAudit

namespace Multicycle.Schedcheck
open Modular

inductive PairClass where | cf | sb | sbr | conflict deriving DecidableEq

/-- Two distinct methods; false is the declared predecessor when order is required. -/
def pairAnn (r : PairClass) : Ann Bool where
  prec a b := (!a && b) && decide (r = .sb ∨ r = .sbr)
  sbr a b := (!a && b) && decide (r = .sbr)
  conf a b := decide (a ≠ b ∧ r = .conflict)
  share _ := false
  hasEn _ := true
  alwaysEn _ := false
  alwaysRdy _ := false

def cell (r : PairClass) (forward grouped : Bool) := match r with
  | .cf => true | .conflict => false | .sb => forward | .sbr => forward && !grouped

def upstreamCell (r : PairClass) (forward grouped : Bool) (x y : V) : Prop :=
  let a := (!forward, x)
  let b := (forward, y)
  if grouped then (pairAnn r).Group a b else (pairAnn r).Follow a b

/-- Directed call order and grouping remain separately testable, including for SB. -/
theorem placement_cells (r : PairClass) (forward grouped : Bool) (x y : V) :
    upstreamCell r forward grouped x y ↔ cell r forward grouped = true := by
  cases r <;> cases forward <;> cases grouped <;>
    simp [upstreamCell,cell,pairAnn,Ann.Group,Ann.Follow]

/-- One physical cycle, including the caller grouping used by the compiler theorem. -/
structure Input (X : Iface) (V : Type) where
  groups : List (List (X.M × V))
  wires : Wires X.M V

structure Output {X : Iface} {V : Type} (M : Module V X) where
  ports : Outs X.M V
  tasks : M.L → List (TaskCall V)

/-- Every premise from schedcheck's single-cycle guarantee is retained. -/
def hardware {X : Iface} (M : Module V X) : Compliance.Step (Input X V) (Output M) M.S :=
  fun i s o t => ∃ g, M.clean s = s ∧ Legal X.ann i.groups ∧ Drives X.ann i.wires i.groups ∧
    M.hw s i.wires o.ports t g ∧ M.ok g ∧
    (∀ c ∈ i.groups.flatten, X.ann.alwaysRdy c.1 = false → o.ports.rdy c.1 = true) ∧
    (∀ l, o.tasks l = M.trc g l)

def serialCycle {X : Iface} (M : Module V X) : Compliance.Step (Input X V) (Output M) M.S :=
  fun i s o t => ∃ τ fin, groups τ = i.groups ∧ Exec M o.ports s τ fin ∧
    t = M.clean fin ∧ ∀ l, o.tasks l = M.log fin l

theorem realizes_simulates {X : Iface} (M : Module V X) (realizes : Realizes M) :
    Compliance.Simulates Eq (hardware M) (serialCycle M) := by
  rintro i s o t a rfl ⟨g,hcl,hl,hd,hh,hok,hready,ht⟩
  obtain ⟨τ,fin,hg,he,hf,htasks⟩ := realizes s i.groups i.wires o.ports t g hcl hl hd hh hok hready
  exact ⟨t,⟨τ,fin,hg,he,hf,fun l => (ht l).trans (htasks l)⟩,rfl⟩

theorem realizes_all_cycles {X : Iface} (M : Module V X) (realizes : Realizes M)
    {ins : List (Input X V)} {outs : List (Output M)} {s t : M.S}
    (run : Compliance.Run (hardware M) ins s outs t) :
    Compliance.Run (serialCycle M) ins s outs t := by
  obtain ⟨b,h,rfl⟩ := Compliance.simulation_run (realizes_simulates M realizes) run rfl
  exact h

/-- One grouping is a witness for every skipped-value assignment on this clock. -/
def serialFamily {X : Iface} (m : ModuleU V X) :
    Compliance.Step (Input X V) (Output m.hwm) m.S := fun i s o t =>
  ∃ τ : List (List (X.M × V) ⊕ m.R), groups τ = i.groups ∧ ∀ u : m.U, ∃ fin : m.S,
    Exec (m.at u) o.ports s τ fin ∧ t = m.clean fin ∧ ∀ l, o.tasks l = m.log fin l

theorem family_simulates {X : Iface} (m : ModuleU V X) (law : RealizesU m) :
    Compliance.Simulates Eq (hardware m.hwm) (serialFamily m) := by
  rintro i s o t _ rfl ⟨g,hcl,hl,hd,hh,hok,hready,ht⟩
  obtain ⟨τ,grp,all⟩ := law s i.groups i.wires o.ports t g hcl hl hd hh hok hready
  refine ⟨t,⟨τ,grp,?_⟩,rfl⟩
  intro u
  obtain ⟨fin,he,hf,logs⟩ := all u
  exact ⟨fin,he,hf,fun l => (ht l).trans (logs l)⟩

theorem built_all_cycles {X : Iface} (m : ModuleU V X) (built : Built X m)
    {ins : List (Input X V)} {outs : List (Output m.hwm)} {s t : m.S}
    (h : Compliance.Run (hardware m.hwm) ins s outs t) :
    Compliance.Run (serialFamily m) ins s outs t := by
  obtain ⟨_,result,rfl⟩ := Compliance.simulation_run (family_simulates m built.realizes) h rfl
  exact result

/-- An actual upstream primitive discharges the bridge premise. -/
theorem register_cycles {V : Type} [Inhabited V]
    {ins : List (Input Reg.X V)} {outs : List (Output (Reg (V := V)))} {s t : (Reg (V := V)).S}
    (h : Compliance.Run (hardware (Reg (V := V))) ins s outs t) :
    Compliance.Run (serialCycle (Reg (V := V))) ins s outs t :=
  realizes_all_cycles _ reg_realizes h

/-- Expose the additional per-method representation law at the interface to a common wire value. -/
structure Codec (i : Typed.Interface) (V : Type) where
  packArg : (m : i.Method) → i.Arg m → V
  unpackArg : (m : i.Method) → V → Option (i.Arg m)
  argRoundtrip : ∀ m x, unpackArg m (packArg m x) = some x
  packResult : (m : i.Method) → i.Result m → V
  unpackResult : (m : i.Method) → V → Option (i.Result m)
  roundtrip : ∀ m r, unpackResult m (packResult m r) = some r

theorem codec_injective (c : Codec i V) (m : i.Method) :
    Function.Injective (c.packResult m) := by
  intro r s h
  have eq := congrArg (c.unpackResult m) h
  simpa only [c.roundtrip, Option.some.injEq] using eq

structure WireReceipt (M V : Type) where
  owner : Nat
  method : M
  argument : V
  answer : V

def pack (c : Codec i V) (r : Typed.Receipt i) : WireReceipt i.Method V :=
  ⟨r.call.owner,r.call.method,c.packArg r.call.method r.call.arg,c.packResult r.call.method r.answer⟩

def unpack (c : Codec i V) (r : WireReceipt i.Method V) : Option (Typed.Receipt i) := do
  let a ← c.unpackArg r.method r.argument
  let v ← c.unpackResult r.method r.answer
  return ⟨⟨r.owner,r.method,a⟩,v⟩

theorem receipt_roundtrip (c : Codec i V) (r : Typed.Receipt i) : unpack c (pack c r) = some r := by
  obtain ⟨⟨o,m,a⟩,v⟩ := r
  simp [pack,unpack,c.argRoundtrip,c.roundtrip]

end Multicycle.Schedcheck

#audit_multicycle
