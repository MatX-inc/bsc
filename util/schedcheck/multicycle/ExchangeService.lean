import ExchangeFamily

/-! The caller uses an abstract FIFO law. No provider implementation is imported.
    Normalize the two orientations by naming the seeded slot first. -/
namespace Schedcheck.Multicycle.Exchange

variable {α β ι σ τ : Type}

/-- A head and the number of further clocks for which it is ineligible. -/
abbrev Contents (α : Type) := Option (α × Nat)
abbrev Reply (α : Type) := Bool × Option α

def store (d : Nat) (put : Option α) : Contents α := put.map (·, d - 1)

/-- One offer at each port. The Boolean in a reply denotes an accepted
    enqueue. A returned value denotes an accepted dequeue. -/
def service (d : Nat) (s : Contents α) (put : Option α) (take : Bool) :
    Reply α × Contents α :=
  match s with
  | none =>
    if d == 0 && take then ((put.isSome, put), none)
    else ((put.isSome, none), store d put)
  | some (x, 0) =>
    if !take then ((false, none), s)
    else if d == 0 then ((false, some x), none)
    else ((put.isSome, some x), store d put)
  | some (x, n + 1) => ((false, none), some (x, n))

/-- The representation relation belongs to the child certificate. -/
structure Provider (α σ : Type) where
  reset : σ
  tick : σ → Option α → Bool → Reply α × σ

structure Conforms (d : Nat) (p : Provider α σ) (decode : σ → Contents α) : Prop where
  reset : decode p.reset = none
  reply : ∀ s w r, (p.tick s w r).1 = (service d (decode s) w r).1
  next : ∀ s w r, decode (p.tick s w r).2 = (service d (decode s) w r).2

variable (p : Provider α σ) (q : Provider β τ)
variable (forward : ι → α → β) (back : ι → β → α)

/-- Inspect the first slot's ready/result projection with no replacement
    offered. Only the final two transitions commit. The first slot must
    support dequeue before enqueue, so its head is independent of the put. -/
def linked (s : σ × τ) (offer : Option ι) : (Reply α × Reply β) × σ × τ :=
  let head := (p.tick s.1 none true).1.2
  let sent := offer.bind fun i => head.map (forward i)
  let relay := q.tick s.2 sent sent.isSome
  let returned := offer.bind fun i => relay.1.2.map (back i)
  let first := p.tick s.1 returned sent.isSome
  ((first.1, relay.1), first.2, relay.2)

/-- A single atomic transfer of an unaged token. -/
def move (f : α → β) : Option α × Option β → Option (α × Option α × Option β)
  | (some x, none) => some (x, none, some (f x))
  | _ => none

def atomicPair (i : ι) (x : α) : Option ((Reply α × Reply β) × α) := do
  let (a, empty, full) ← move (forward i) (some x, none)
  let (b, _, some z) ← move (back i) (full, empty) | none
  return (((true, some a), (true, some b)), z)

/-- With minimum age n+1, a successful pair loads n idle clocks. -/
def reference (n : Nat) (s : α × Nat) (offer : Option ι) :
    (Reply α × Reply β) × α × Nat :=
  match s, offer with
  | (x, 0), some i =>
    let y := forward i x
    (((true, some x), (true, some y)), back i y, n)
  | (x, w), _ => (((false, none), (false, none)), x, w - 1)

theorem published (n : Nat) (x : α) (i : ι) :
    let output := reference forward back n (x, 0) (some i)
    atomicPair forward back i x = some (output.1, output.2.1) := by rfl

variable {p q} {decode : σ → Contents α} {read : τ → Contents β} {n : Nat}

def Related (decode : σ → Contents α) (read : τ → Contents β)
    (s : σ × τ) (token : α × Nat) : Prop :=
  decode s.1 = some token ∧ read s.2 = none

theorem prime (hp : Conforms (n + 1) p decode) (hq : Conforms 0 q read) (x : α) :
    (p.tick p.reset (some x) false).1 = (true, none) ∧
    Related decode read ((p.tick p.reset (some x) false).2, q.reset) (x, n) := by
  simp [Related, hp.reply, hp.next, hp.reset, hq.reset, service, store]

theorem transfer (hp : Conforms (n + 1) p decode) (hq : Conforms 0 q read)
    (s : σ × τ) (token : α × Nat) (inv : Related decode read s token) (offer : Option ι) :
    let l := linked p q forward back s offer
    let r := reference forward back n token offer
    l.1 = r.1 ∧ Related decode read l.2 r.2 := by
  rcases inv with ⟨h, k⟩
  rcases token with ⟨x, w⟩
  cases w <;> cases offer <;>
    simp [Related, linked, reference, hp.reply, hp.next, hq.reply, hq.next,
          h, k, service, store]

def trace (step : σ → ι → α × σ) (s : σ) : List ι → List α × σ
  | [] => ([], s)
  | i :: is =>
    let (a, t) := step s i
    let (as, u) := trace step t is
    (a :: as, u)

/-- Count the clocks since the last offer, starting with the prime. -/
def Spaced (gap idle : Nat) : List (Option ι) → Prop
  | [] => True
  | none :: is => Spaced gap (idle + 1) is
  | some _ :: is => gap ≤ idle + 1 ∧ Spaced gap 0 is

def granted (pair : Reply α × Reply β) : Bool :=
  pair.1.1 && pair.2.1 && pair.1.2.isSome && pair.2.2.isSome

theorem serves {gap : Nat} (enough : Supports (n + 1) gap)
    (x : α) (idle : Nat) (offers : List (Option ι)) (spaced : Spaced gap idle offers) :
    (trace (reference forward back n) (x, remaining (n + 1) idle) offers).1.map granted =
      offers.map Option.isSome := by
  induction offers generalizing x idle with
  | nil => rfl
  | cons i is ih =>
    cases i with
    | none =>
      have rest := ih x (idle + 1) spaced
      rw [remaining] at rest
      cases h : remaining (n + 1) idle <;> rw [h] at rest <;>
        exact congrArg (List.cons false) rest
    | some i =>
      rw [enough.2 idle spaced.1]
      exact congrArg (List.cons true) (ih (back i (forward i x)) 0 spaced.2)

/-- A serial explanation includes the two replies and the new token for
    every accepted pair. A refused or absent offer can only age the token. -/
def Serial (n : Nat) (s : α × Nat) :
    List (Option ι) → List (Reply α × Reply β) → α × Nat → Prop
  | [], [], final => final = s
  | offer :: offers, reply :: replies, final =>
    ∃ t, (match s.2, offer with
          | 0, some i => atomicPair forward back i s.1 = some (reply, t.1) ∧ t.2 = n
          | _, _ => reply = ((false, none), (false, none)) ∧ t = (s.1, s.2 - 1)) ∧
      Serial n t offers replies final
  | _, _, _ => False

theorem serial (n : Nat) (s : α × Nat) (offers : List (Option ι)) :
    let r := trace (reference forward back n) s offers
    Serial forward back n s offers r.1 r.2 := by
  induction offers generalizing s with
  | nil => rfl
  | cons i is ih =>
    let t := (reference forward back n s i).2
    refine ⟨t, ?_, ih t⟩
    rcases s with ⟨x, w⟩
    cases w <;> cases i
    · exact ⟨rfl, rfl⟩
    · exact ⟨published forward back n x _, rfl⟩
    · exact ⟨rfl, rfl⟩
    · exact ⟨rfl, rfl⟩

/-- All replies, including refusals, and the final state after any prefix. -/
theorem compose (hp : Conforms (n + 1) p decode) (hq : Conforms 0 q read)
    (s : σ × τ) (token : α × Nat) (inv : Related decode read s token)
    (offers : List (Option ι)) :
    let l := trace (linked p q forward back) s offers
    let r := trace (reference forward back n) token offers
    l.1 = r.1 ∧ Related decode read l.2 r.2 := by
  induction offers generalizing s token with
  | nil => exact ⟨rfl, inv⟩
  | cons i is ih =>
    obtain ⟨h, k⟩ := transfer forward back hp hq s token inv i
    obtain ⟨equal, related⟩ := ih _ _ k
    exact ⟨congr (congrArg List.cons h) equal, related⟩

/-- The binding is outside the traffic quantifier. A different pair of
    providers can instantiate this theorem using the same two contracts. -/
theorem specialize (hp : Conforms (n + 1) p decode) (hq : Conforms 0 q read)
    (x : α) (offers : List (Option ι)) :
    let start := ((p.tick p.reset (some x) false).2, q.reset)
    let l := trace (linked p q forward back) start offers
    let r := trace (reference forward back n) (x, n) offers
    l.1 = r.1 ∧ Related decode read l.2 r.2 :=
  compose forward back hp hq _ _ (prime hp hq x).2 offers

/-- A single request exactly one clock after the last idle clock probes
    the minimum gap. It observes a refusal even with the same method order. -/
theorem first_offer (n : Nat) (x : α) (i : ι) (idle : Nat) :
    let offers := List.replicate idle none ++ [some i]
    Spaced (idle + 1) 0 offers ∧
    ((trace (reference forward back n) (x, n) offers).1.map granted =
      offers.map Option.isSome ↔ n ≤ idle) := by
  have probe (k w prior gap : Nat) :
      let offers := List.replicate k none ++ [some i]
      (Spaced gap prior offers ↔ gap ≤ prior + k + 1) ∧
      ((trace (reference forward back n) (x, w) offers).1.map granted =
        offers.map Option.isSome ↔ w ≤ k) := by
    induction k generalizing w prior with
    | zero => cases w <;> simp [Spaced, trace, reference, granted]
    | succ k ih =>
      have step := ih (w - 1) (prior + 1)
      simp only [List.replicate_succ, List.cons_append, Spaced, trace, List.map_cons,
        List.cons.injEq, reference]
      rw [step.1, step.2]
      refine ⟨by omega, ?_⟩
      constructor
      · rintro ⟨_, h⟩
        omega
      · intro h
        exact ⟨rfl, by omega⟩
  simpa using probe idle n 0 (idle + 1)

/-- For a payload and request that actually exist, the public gap bound
    is necessary as well as sufficient for every conforming realization. -/
theorem grants_iff (hp : Conforms (n + 1) p decode) (hq : Conforms 0 q read)
    (x : α) (i : ι) {gap : Nat} (pos : 0 < gap) :
    let start := ((p.tick p.reset (some x) false).2, q.reset)
    (∀ offers, Spaced gap 0 offers →
      (trace (linked p q forward back) start offers).1.map granted =
        offers.map Option.isSome) ↔ Supports (n + 1) gap := by
  constructor
  · intro h
    have test := first_offer forward back n x i (gap - 1)
    rw [Nat.sub_add_cancel pos] at test
    have witness := h _ test.1
    rw [(specialize forward back hp hq x _).1] at witness
    have := test.2.mp witness
    rw [supports_iff]
    omega
  · intro enough offers spaced
    rw [(specialize forward back hp hq x _).1]
    exact serves forward back enough x 0 offers spaced

/-- Private states can even have different types. The two instantiations
    use the same parent proof and agree on the complete reply history. -/
theorem replacement {σ' τ' : Type} {p' : Provider α σ'} {q' : Provider β τ'}
    {decode' : σ' → Contents α} {read' : τ' → Contents β}
    (hp : Conforms (n + 1) p decode) (hq : Conforms 0 q read)
    (hp' : Conforms (n + 1) p' decode') (hq' : Conforms 0 q' read')
    (x : α) (offers : List (Option ι)) :
    (trace (linked p q forward back) ((p.tick p.reset (some x) false).2, q.reset) offers).1 =
    (trace (linked p' q' forward back) ((p'.tick p'.reset (some x) false).2, q'.reset) offers).1 :=
  (specialize forward back hp hq x offers).1.trans (specialize forward back hp' hq' x offers).1.symm

end Schedcheck.Multicycle.Exchange
