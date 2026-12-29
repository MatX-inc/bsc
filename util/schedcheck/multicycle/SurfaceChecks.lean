import Contract_Acc
import Contract_Scale
import Contract_Pipe
import Contract_Pair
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

end Schedcheck.Multicycle.SurfaceChecks
