import ExchangeFamily
import MethodTable

/-! The first active clock reserves a slot for the initializer. Its
    contents are already the initial state of the emitted atomic method.
    Erase this reservation before interpreting any client results. -/

open Multicycle.ProtectedCut Multicycle.ValueFlow Multicycle.ValueFlow.Composition
open Schedcheck.Multicycle.MethodBody
namespace Schedcheck.Multicycle.Exchange

variable {M K V : Type}

def prime (m : M) (offers : Delay.Stream M) : Delay.Stream M
  | 0 => some m
  | t+1 => offers (t+1)

def client (xs : Delay.Stream M) : Delay.Stream M
  | 0 => none
  | t+1 => xs (t+1)

def externalGrants (g : Gate M) (m : M) (xs : Delay.Stream M) :=
  client (grant g (prime m xs))

theorem erase (g : Gate M) (m : M) (xs : Delay.Stream M) :
    grant g (externalGrants g m xs) = externalGrants g m xs := by
  have ok := grant_legal g (prime m xs)
  have kept (t : Nat) (x : M) (h : externalGrants g m xs t = some x) :
      grant g (prime m xs) t = some x := by
    cases t
    · contradiction
    · exact h
  apply (grant_fixed_iff _ _).mpr
  exact ⟨fun t x hx => ok.1 t x (kept t x hx),
    fun i j x y lt hx hy => ok.2 i j x y lt (kept i x hx) (kept j y hy)⟩

variable [DecidableEq M] [DecidableEq K] (c : Contract M K)
  (b : c.Bodies V) (arg : Nat → V) {g : Gate M}

include b arg in
theorem grants_iff (due : c.Due) (found : c.gate = some g)
    (m : M) (xs : Delay.Stream M) (only : Only xs m) :
    externalGrants g m xs = client xs ↔ Spaced (prime m xs) (c.pattern.minII m) := by
  have single : Only (prime m xs) m := by
    intro t ht
    cases t with
    | zero => rfl
    | succ t => exact only (t+1) ht
  rw [← c.grants_iff b arg due found m _ single]
  have first : grant g (prime m xs) 0 = some m := by
    obtain ⟨_,_,rfl⟩ := Option.map_eq_some_iff.mp found
    simp [grant,history,allows,prime]
  constructor
  · intro ok
    funext t
    cases t with
    | zero => exact first
    | succ t => exact congrFun ok (t+1)
  · intro ok
    unfold externalGrants
    rw [ok]
    funext t
    cases t <;> rfl

/-- One certificate covers all traffic after reset. The priming tick
    only changes admission, never the state or responses of the client's
    reference run. In particular there is no phantom first result. -/
structure Started (g : Gate M) : Prop where
  exactGap : ∀ m xs, Only xs m →
    (externalGrants g m xs = client xs ↔ Spaced (prime m xs) (c.pattern.minII m))
  service : ∀ m xs, Only xs m → Spaced (prime m xs) (c.interval m) →
    externalGrants g m xs = client xs
  publications : ∀ m xs n, c.Published b arg (externalGrants g m xs) n
  replies : ∀ m xs n s, ∃ ref,
    run (c.atomic b arg (externalGrants g m xs) n) (List.range n) s = some ref ∧
    ∀ y t, c.response b arg (externalGrants g m xs) n s y t =
      if c.latency y ≤ t then
        Contract.pulses (externalGrants g m xs) n y (fun h => some (ref (.inr (h,none))))
          (t - c.latency y)
      else none

theorem start (found : c.gate = some g) (checked : c.Verified b arg g) :
    Started c b arg g := by
  have exactGap := grants_iff c b arg (fun m => (checked.meets m).1) found
  refine ⟨exactGap,?_,?_,?_⟩
  · intro m xs only spaced
    apply (exactGap m xs only).mpr
    exact fun i j lt x y => Nat.le_trans (Nat.add_le_add_left (checked.meets m).2.2.2 i)
      (spaced i j lt x y)
  · intro m xs n
    have h := checked.published (externalGrants g m xs) n
    rwa [erase] at h
  · intro m xs n s
    have h := checked.replies (externalGrants g m xs) n s
    rwa [erase] at h

theorem selected (order : Nat → Bool) (seed : Bool) (r : Request) (p : Binding)
    (chosen : p ∈ solutions c order seed r)
    (body : (p.bindTo c seed r).Bodies V) (found : (p.bindTo c seed r).gate = some g) :
    Started (p.bindTo c seed r) body arg g :=
  start _ body arg found (build c order seed r chosen body arg found)

end Schedcheck.Multicycle.Exchange
