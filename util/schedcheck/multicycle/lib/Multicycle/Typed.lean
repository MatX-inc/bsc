import Std

namespace Multicycle.Typed

inductive Kind where | value | action | actionValue deriving DecidableEq, Repr

structure Interface where
  Method : Type
  kind : Method → Kind
  Arg : Method → Type
  Data : Method → Type

def Kind.Result (k : Kind) (α : Type) : Type :=
  match k with | .action => Unit | .value | .actionValue => α

def Kind.Update (k : Kind) (δ : Type) : Type :=
  match k with | .value => Unit | .action | .actionValue => δ

def Kind.writes {δ : Type} : (k : Kind) → k.Update δ → List δ
  | .value, _ => []
  | .action, d | .actionValue, d => [d]

abbrev Interface.Result (i : Interface) (m : i.Method) := (i.kind m).Result (i.Data m)

structure Invocation (i : Interface) where
  owner : Nat
  method : i.Method
  arg : i.Arg method

structure Receipt (i : Interface) where
  call : Invocation i
  answer : i.Result call.method

structure Meaning (i : Interface) (State Update : Type) where
  method : (m : i.Method) → i.Arg m → State →
    Option (i.Result m × (i.kind m).Update Update)
  applyWrite : State → Update → State

/-- The continuation can use a typed final answer, including in a later guard. -/
inductive Body (i : Interface) (α : Type) : Type 1 where
  | ret : α → Body i α
  | guard : Bool → Body i α → Body i α
  | call : (m : i.Method) → i.Arg m → (i.Result m → Body i α) → Body i α

variable {i : Interface} {S D α : Type}

def eval (sem : Meaning i S D) (before : S) : Body i α → Option (α × List D)
  | .ret r => some (r, [])
  | .guard b p => if b then eval sem before p else none
  | .call m x k => do
    let (r, d) ← sem.method m x before
    let (v, writes) ← eval sem before (k r)
    pure (v, (i.kind m).writes d ++ writes)

def atomic (sem : Meaning i S D) (body : Body i α) (before : S) : Option (α × S) := do
  let (r, writes) ← eval sem before body
  pure (r, writes.foldl sem.applyWrite before)

/-- Clock and within-clock rank of an actual sample. A primitive's validity and
    interference conditions constrain these separately from atomic evaluation. -/
structure Cut where
  clock : Int
  rank : Nat
  deriving DecidableEq, Repr

def Cut.before (a b : Cut) : Prop :=
  a.clock < b.clock ∨ (a.clock = b.clock ∧ a.rank ≤ b.rank)

/-- A typed call has actually sampled the promised value from this invocation's
    snapshot. The physical sampling relation can be restrictive or nondeterministic. -/
abbrev Sample (i : Interface) (D : Type) :=
  (m : i.Method) → i.Arg m → Cut → i.Result m → (i.kind m).Update D → Prop

inductive Placed (sample : Sample i D) : Body i α → List Cut → α → List D → Prop where
  | ret (v) : Placed sample (.ret v) [] v []
  | guard {p ts v ds} : Placed sample p ts v ds → Placed sample (.guard true p) ts v ds
  | call {m x k t ts v ds r d} :
    sample m x t r d → Placed sample (k r) ts v ds →
    Placed sample (.call m x k) (t :: ts) v ((i.kind m).writes d ++ ds)

theorem placed_eval {sem : Meaning i S D} {before : S} {sample : Sample i D}
    (faithful : ∀ m x t r d, sample m x t r d → sem.method m x before = some (r, d))
    {p : Body i α} {ts v ds} (h : Placed sample p ts v ds) :
    eval sem before p = some (v, ds) := by
  induction h with
  | ret => rfl
  | guard _ ih => simpa [eval] using ih
  | call hs _ ih => simp [eval, faithful _ _ _ _ _ hs, ih]

theorem placed_atomic {sem : Meaning i S D} {before : S} {sample : Sample i D}
    (faithful : ∀ m x t r d, sample m x t r d → sem.method m x before = some (r, d))
    {p : Body i α} {ts v ds} (h : Placed sample p ts v ds) :
    atomic sem p before = some (v, ds.foldl sem.applyWrite before) := by
  simp [atomic, placed_eval faithful h]

theorem retime {a b : Sample i D} (f : Cut → Cut)
    (permitted : ∀ m x t r d, a m x t r d → b m x (f t) r d)
    {p : Body i α} {ts v ds} (h : Placed a p ts v ds) :
    Placed b p (ts.map f) v ds := by
  induction h with
  | ret => exact .ret _
  | guard _ ih => exact .guard ih
  | call hs _ ih => exact .call (permitted _ _ _ _ _ hs) ih

/-- The receipt must carry the result of its own typed call. -/
def Replies (sem : Meaning i S D) (s : S) (receipt : Receipt i) (after : S) : Prop :=
  ∃ d, sem.method receipt.call.method receipt.call.arg s = some (receipt.answer, d) ∧
    after = ((i.kind receipt.call.method).writes d).foldl sem.applyWrite s

inductive Trace (sem : Meaning i S D) : S → List (Receipt i) → S → Prop where
  | nil : Trace sem s [] s
  | cons : Replies sem s e u → Trace sem u es v → Trace sem s (e :: es) v

theorem trace_append {sem : Meaning i S D} {a c : S} {xs ys : List (Receipt i)} :
    Trace sem a (xs ++ ys) c ↔ ∃ b, Trace sem a xs b ∧ Trace sem b ys c := by
  induction xs generalizing a with
  | nil =>
    constructor
    · intro h; exact ⟨a, .nil, h⟩
    · rintro ⟨b, hb, h⟩; cases hb; exact h
  | cons x xs ih =>
    constructor
    · intro h; cases h with
      | cons hstep htail =>
        obtain ⟨b, h₁, h₂⟩ := ih.mp htail
        exact ⟨b, .cons hstep h₁, h₂⟩
    · rintro ⟨b, h, h₂⟩; cases h with
      | cons hstep htail => exact .cons hstep (ih.mpr ⟨_, htail, h₂⟩)

theorem reply_unique {sem : Meaning i S D} {s a b : S} {e : Receipt i}
    (ha : Replies sem s e a) (hb : Replies sem s e b) : a = b := by
  obtain ⟨d,hd,rfl⟩ := ha
  obtain ⟨k,hk,rfl⟩ := hb
  rw [hd] at hk
  cases hk
  rfl

theorem trace_unique {sem : Meaning i S D} {s a b : S} {es : List (Receipt i)}
    (ha : Trace sem s es a) (hb : Trace sem s es b) : a = b := by
  induction ha generalizing b with
  | nil => cases hb; rfl
  | cons first _ ih =>
    cases hb with
    | cons other tail =>
      cases reply_unique first other
      exact ih tail

namespace RegisterExample
inductive Port where | read | write deriving DecidableEq
def interface : Interface where
  Method := Port
  kind | .read => .value | .write => .action
  Arg | .read => Unit | .write => Nat
  Data | .read => Nat | .write => Unit

def meaning : Meaning interface Nat Nat where
  method
    | .read, (), s => some (s, ())
    | .write, v, _ => some ((), v)
  applyWrite _ v := v

def writeRead (v : Nat) : Body interface Nat :=
  .call .write v fun _ => .call .read () fun x => .ret x

theorem old_value (old newValue : Nat) :
    atomic meaning (writeRead newValue) old = some (old, newValue) := rfl

theorem fresh_value_forbidden {old newValue : Nat} (hne : old ≠ newValue) :
    atomic meaning (writeRead newValue) old ≠ some (newValue, newValue) := by
  simpa [old_value] using hne

def sampleOld (old : Nat) : Sample interface Nat :=
  fun m x _ r d => meaning.method m x old = some (r,d)

theorem across_clocks (old newValue : Nat) (writeCut readCut : Cut) :
    Placed (sampleOld old) (writeRead newValue) [writeCut,readCut] old [newValue] := by
  exact .call (rfl : meaning.method .write newValue old = some ((),newValue))
    (.call (rfl : meaning.method .read () old = some (old,())) (.ret old))
end RegisterExample

end Multicycle.Typed
