import Elaborate

/-!
A final early word may feed another private stage. At the atomic boundary
the consumer can retain that exact observation through the publication cut.
All results are indexed by accepted clock, including coincident payloads.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B S : Type} {f : Spec A B S} {u : Gate A}

/-- Hardware for an observer who uses only the final publication cut. -/
def observer (B : Type) (tm : Timing) : Circuit (Pins B) (Option B) :=
  let words := (Circuit.arr Pins.value).thenC (Circuit.line B (tm.publish-tm.result))
  ((Circuit.arr Pins.done).both words).thenC
    (Circuit.arr fun x => if x.1 then x.2 else none)

theorem retained (f : Spec A B S) (tm : Timing) (valid : tm.Valid) (xs : Stream A) :
    (observer B tm).run (trace tm xs (f.run xs)) = f.run (line tm.publish xs) := by
  rw [run_delay]
  simp only [observer,Circuit.run_thenC,Circuit.run_both,Circuit.run_arr,Circuit.run_line,trace]
  rw [Delay.split,Nat.add_sub_of_le valid]
  funext t
  simp only [exact_delay]
  split
  · rw [run_at]
    cases xs (t-tm.publish) <;> rfl
  · rfl

/-- Equality to an independent run of the original atomic specification
    at publication ticks, including every empty tick before startup. -/
theorem retirement (d : Design f u) (s : Schedule d.shape) (ok : d.shape.check s = true)
    (xs : Stream A) :
    let tm := d.shape.time s
    let hardware := (controller (lower d s ok).hide).thenC (observer B tm)
    hardware.run xs = f.run (line tm.publish (grant u xs)) := by
  dsimp only
  rw [Circuit.run_thenC,(end_to_end d s ok xs).2.2.1]
  exact retained _ _ (lower d s ok).valid _

theorem launch_iff (c : Certified f) (xs : Stream A) (t : Nat) :
    ((controller c).run xs t).accepted = true ↔ ∃ a, grant c.ann.gate xs t = some a := by
  rw [(execute c xs).2.2]
  exact Option.isSome_iff_exists

theorem published_iff (c : Certified f) (xs : Stream A) (t : Nat) :
    ((controller c).run xs t).done = true ↔
      ∃ n a, grant c.ann.gate xs n = some a ∧ t = n + c.ann.time.publish := by
  rw [(execute c xs).2.2,trace,Option.isSome_iff_exists]
  constructor
  · rintro ⟨x,h⟩
    rw [exact_delay] at h
    split at h
    · exact ⟨_,x,h,by omega⟩
    · contradiction
  · rintro ⟨n,a,h,rfl⟩
    exact ⟨a,by rw [Delay.due,h]⟩

/-- Every accepted launch has one due slot. Distinct launches on this
    port cannot claim that same slot even when their values coincide. -/
theorem exact_owner (c : Certified f) (xs : Stream A) (n : Nat) (a : A)
    (fire : grant c.ann.gate xs n = some a) :
    let tm := c.ann.time
    let pins := (controller c).run xs
    let result := (f.step (f.state (grant c.ann.gate xs) n) a).1
    (pins (n + tm.result)).value = some result ∧
    (pins (n + tm.publish)).done = true ∧
    (observer B tm).run pins (n + tm.publish) = some result ∧
    ∀ k, k + tm.publish = n + tm.publish → k = n := by
  dsimp only
  rw [(execute c xs).2.2,retained f _ c.valid,run_delay]
  simp only [trace,due,run_at,fire,Option.map_some,Option.isSome_some,true_and]
  intro k h
  exact Nat.add_right_cancel h

/-- An externally visible state projection, when required, can be part
    of the source's returned tuple and hence of the delayed observation. -/
def Spec.observe (f : Spec A B S) : Spec A (B × S) S where
  init := f.init
  step s a := let y := f.step s a; (y,y.2)

theorem observed_state (f : Spec A B S) (xs : Stream A) (t : Nat) :
    f.observe.state xs t = f.state xs t := by
  induction t with
  | zero => rfl
  | succ t ih => rw [Spec.state,ih,Spec.state]; cases xs t <;> rfl

end Multicycle.ValueFlow.Composition
#audit_multicycle
