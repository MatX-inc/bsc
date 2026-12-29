import Contract_Acc
import Contract_Scale
import Contract_Pipe
import Contract_Pair
import Contract_Reg
import Contract_Ports
import PublicInteractionCheck
import Timing
import GeneratedPair

open Multicycle.ValueFlow.Composition Multicycle.PublicInteractions
namespace Schedcheck.Multicycle.SurfaceChecks

/-- The three public names are resolved once, in the supplied interface order. -/
def port : Contract_Pair.Method → MkPair.X.M
  | .m_total => GeneratedPair.total
  | .m_copy => GeneratedPair.copy
  | .m_put => GeneratedPair.put

def native (gs : List (List Contract_Pair.Method)) : Bool :=
  (nativeTable (V := Unit) MkPair.X.ann (GeneratedPair.plan Unit).methods).check
    (gs.map (fun g => g.map (fun m => (port m,()))))

def named (gs : List (List Contract_Pair.Method)) : Bool :=
  checkOrder Contract_Pair.contract.rows (gs.map (fun g => g.map (fun m => (m,0)))) (fun _ => false)

/-- Pair-level placement on the actual emitted interface. For a joint
owner ask whether there is a legal internal order. A separate realization
must still supply that order, arguments, drive and admission evidence. -/
theorem emitted_pairs (a b : Contract_Pair.Method) :
    named [[a],[b]] = native [[a],[b]] ∧
    named [[a,b]] = (native [[a,b]] || native [[b,a]]) := by
  cases a <;> cases b <;> decide

def offsets (t : MethodClock) : Timing := ⟨t.result.getD t.publish,t.publish⟩

def serialAt (start : Nat) : Bool :=
  checkSerial (offsets (Contract_Acc.clock .m_mac)) (offsets (Contract_Scale.clock .m_apply))
    ⟨0,start,offsets (Contract_Pipe.clock .m_step)⟩

/-- The cycle bounds alone allow handoff at +3 and require it for +5.
Same-clock paths, retention and future admission need their own evidence. -/
theorem tight (start : Nat) : serialAt start = true ↔ start = 3 := by
  change checkSerial ⟨3,4⟩ ⟨2,2⟩ ⟨0,start,⟨5,5⟩⟩ = true ↔ start = 3
  simp [checkSerial]
  omega

section OrderSearch
open Multicycle.Annotations (Sample)
open Multicycle.Annotations.RowOrder (infer common CommonOrder common_iff)

private def two {M : Type} (a b : M) (t : Nat := 0) (shared : Bool := false) :
    Sample Bool M String where
  live _ := true
  method i := if i then b else a
  accept i := ⟨if i then t else 0, 0⟩
  observe _ _ g := shared && g == "shared"

/-- Changing a preference can reorder independent reads. Requiring
the reverse of read-before-write rules out the schedule altogether. -/
theorem order_choices :
    let solve := fun (a b : Contract_Reg.Method) (req : List (Nat × Nat)) =>
      inferOrder Contract_Reg.contract.rows [[(a,0)],[(b,0)]] (fun _ => false) req
    solve .m_read .m_read [] = some [0,1] ∧
    solve .m_read .m_read [(1,0)] = some [1,0] ∧
    solve .m_write .m_read [] = some [1,0] ∧
    solve .m_write .m_read [(0,1)] = none ∧
    solve .m_write .m_write [] = none := by decide

/-- Either mode admits both owners, but a fixed priority cannot be
used if the scheduler cannot tell which one is reading this clock. -/
theorem hidden_direction :
    let a := two Contract_Reg.Method.m_read .m_write
    let b := two Contract_Reg.Method.m_write .m_read
    let rows := Contract_Reg.contract.rows
    let ids := [false,true]
    infer a rows ids id ids [] = some [false,true] ∧
    infer b rows ids id ids [] = some [true,false] ∧
    ¬ ∃ q, CommonOrder a rows ids id ids [] [b] q := by
  dsimp only
  refine ⟨by decide, by decide, ?_⟩
  rw [← common_iff]
  decide

/-- Hidden sharing can prevent a grant. A together requirement can
be met only when the two sites already have a common source owner. -/
theorem guarded_orders :
    let port := fun shared => two Contract_Ports.Method.m_later .m_now 2 shared
    let joint := two Contract_Ports.Method.m_sampleA .m_sampleB
    let rows := (Contract_Ports.contract 2).rows
    let ids := [false,true]
    common (port false) rows ids id ids [] [] = some ids ∧
    common (port false) rows ids id ids [] [port true] = none ∧
    infer joint rows ids id ids [] = none ∧
    infer joint rows ids (fun _ => false) [false] [] = some [false] := by decide

end OrderSearch

section Admission
open Multicycle.Annotations

/-- The same signed row costs two cycles of history when the port
is shared, and none when private. The order of the two methods matters. -/
theorem gate_choices :
    let solve := fun shared => RowGate.infer (Contract_Ports.contract 2).rows
      (fun g => shared && g == "shared")
    (solve false).map (·.depth) = some 0 ∧
    (solve true).map (fun g =>
      (g.depth, g.block 2 .m_later .m_now, g.block 2 .m_now .m_later)) = some (2,true,false) := by
  decide

/-- "Never grant true after false" needs persistent information, even
though a single bit would do. No fixed window of recent grants suffices. -/
theorem permanent_exclusion :
    let rows : List (Interaction Bool Unit) :=
      [{lhs := [false], rhs := [true], restrictions := [.after], lag := ⟨some 1, none⟩}]
    ¬ ∃ g, RowGate.Exact rows (fun _ => false) false g := by
  dsimp only
  rw [← RowGate.infer_iff]
  decide

end Admission

section HorizonChecks
open Multicycle.Annotations

private def single (delay : Nat) : Horizon.Pattern Bool Unit where
  sites _ := [()]
  time x _ := ⟨0,if x then 0 else 1⟩
  publish x := ⟨if x then delay else 0,2⟩
  interferes _ _ _ _ := true

/-- Even a zero-cycle window keeps the equal-clock phases and both
strict tails. Independent calls retain all three choices. -/
theorem zero_horizon :
    let f := single 0
    let free := {f with interferes := fun _ _ _ _ => false}
    f.depth [true,false] = 0 ∧
    Horizon.window 0 = [.early,.lag 0,.late] ∧
    (Horizon.probes [true,false] 0).length = 4 ∧
    f.mask true false (.lag 0) = ⟨true,true,false⟩ ∧
    f.mask true false .early = ⟨true,false,true⟩ ∧
    f.mask true false .late = ⟨true,true,false⟩ ∧
    free.check [true,false] 0 [] = true ∧
    free.check [true,false] 0 [⟨true,false,.atCycle 100,[.before]⟩] = false := by decide

/-- All events have offset zero. The later publication of the first
method still changes support between positive lags one and three.
The compact joint-only row uses the reader's order for together. -/
theorem publication_horizon :
    let f := single 3
    f.depth [true,false] = 3 ∧
    f.test true false (.lag 1) .forward = false ∧
    f.test true false (.lag 3) .forward = true ∧
    f.test true false .late .forward = true ∧
    Horizon.lookup (f.compact [true,false] 3) true false (.lag 1) = [.before,.after] := by decide

end HorizonChecks

end Schedcheck.Multicycle.SurfaceChecks
