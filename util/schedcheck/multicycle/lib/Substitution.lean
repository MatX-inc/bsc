import Boundary

/-!
For this deterministic controller, the language of admitted streams is
the entire observable meaning of a gate. Equivalent representations need
not have the same depth, predicate code, or response on unreachable pairs.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B S : Type} {f : Spec A B S}

private theorem transfer (g h : Gate A) (xs : Stream A) (t : Nat) (a : A)
    (legal : Legal h (grant g xs)) (past : ∀ i, i < t → grant g xs i = grant h xs i)
    (hit : grant g xs t = some a) : grant h xs t = some a := by
  apply (grant_iff ..).mpr
  refine ⟨grant_fidelity _ _ _ _ hit, legal.1 _ _ hit, ?_⟩
  intro i x lt prev bound
  exact legal.2 i t x a lt ((past i lt).trans prev) hit bound

theorem same_grants_iff (g h : Gate A) :
    grant g = grant h ↔ ∀ xs, Legal g xs ↔ Legal h xs := by
  constructor
  · intro eq xs
    rw [← grant_fixed_iff, ← grant_fixed_iff, eq]
  · intro same
    funext xs t
    induction t using Nat.strongRecOn with
    | ind t past =>
      apply Option.ext
      intro a
      exact ⟨transfer g h xs t a ((same _).mp (grant_legal _ _)) past,
             transfer h g xs t a ((same _).mpr (grant_legal _ _))
               (fun i lt => (past i lt).symm)⟩

theorem substitute (c d : Certified f) (timing : c.ann.time = d.ann.time)
    (traffic : ∀ xs, Legal c.ann.gate xs ↔ Legal d.ann.gate xs) :
    (controller c).run = (controller d).run := by
  funext xs
  rw [(execute c xs).2.2, (execute d xs).2.2, timing, (same_grants_iff _ _).mpr traffic]

end Multicycle.ValueFlow.Composition
#audit_multicycle
