import Join

/-!
The typed design contains ordinary register bodies, opaque fixed suppliers
and structural serial and parallel composition. Layout decisions are data
over the public shape. They cannot replace an operation, invent a port or
supply their own proof of a child's timing. One arbitrary finite design
can be specialized repeatedly. Different nodes can select different
offsets. Every selection produces either a checked clocked machine or a
rejection at the timing boundary.
-/
namespace Multicycle.ValueFlow.Composition

inductive Shape
  | reg
  | fixed (time : Timing)
  | series (l r : Shape)
  | fork (l r : Shape)
  deriving Repr

/-- Each constructor fixes its own source semantics and admission gate.
    A future argument promise is proved separately from layout arithmetic.
    An opaque subtree can appear as a single fixed leaf. -/
inductive Design : {A B S : Type} → Spec A B S → Gate A → Type 1
  | reg {A B S : Type} (f : Spec A B S) : Design f Gate.free
  | fixed {A B S : Type} {f : Spec A B S} (p : Certified f) : Design f p.ann.gate
  | series {A B C S T : Type} {f : Spec A B S} {g : Spec B C T} {u : Gate A} {v : Gate B}
      (left : Design f u) (right : Design g v) (link : Promise f u v) :
      Design (f.seq g) (u.meet link.require)
  | fork {A B C S T : Type} {f : Spec A B S} {g : Spec A C T} {u v : Gate A}
      (left : Design f u) (right : Design g v) :
      Design (f.fork g) (u.meet v)

variable {A B S : Type} {f : Spec A B S} {u : Gate A}

def Design.shape {A B S : Type} {f : Spec A B S} {u : Gate A} : Design f u → Shape
  | .reg _ => .reg
  | .fixed child => .fixed child.ann.time
  | .series l r _ => .series l.shape r.shape
  | .fork l r => .fork l.shape r.shape

/-- A shape-indexed schedule. Its type rules out omitted or extra sites.
    Even a claimed clock for a fixed leaf must be checked. -/
def Schedule : Shape → Type
  | .reg => Nat × Timing
  | .fixed _ => Timing
  | .series l r | .fork l r => Layout × Schedule l × Schedule r

def Shape.time : (s : Shape) → Schedule s → Timing
  | .reg, x => x.2
  | .fixed _, t => t
  | .series _ _, x => x.1.out
  | .fork _ _, x => x.1.out

def Shape.check : (s : Shape) → Schedule s → Bool
  | .reg, x => decide (x.1 ≤ x.2.result ∧ x.2.result ≤ x.2.publish)
  | .fixed tm, claim => decide ((show Timing from claim) = tm)
  | .series l r, x => l.check x.2.1 && r.check x.2.2 &&
      checkSerial (l.time x.2.1) (r.time x.2.2) x.1
  | .fork l r, x => l.check x.2.1 && r.check x.2.2 &&
      checkFork (l.time x.2.1) (r.time x.2.2) x.1

/-- A constructive default. Repeating the elaboration with another
    checked schedule can put registers on different sides of each call. -/
def Shape.eager : (s : Shape) → Schedule s
  | .reg => (0,⟨0,0⟩)
  | .fixed t => t
  | .series l r => (earliestSerial (l.time l.eager) (r.time r.eager), l.eager, r.eager)
  | .fork l r => (earliestFork (l.time l.eager) (r.time r.eager), l.eager, r.eager)

theorem Shape.eager_ok (s : Shape) : s.check s.eager = true := by
  induction s with
  | reg => decide
  | fixed t => simp [eager,check]
  | series a b l r => simp [eager,check,l,r,check_earliestSerial]
  | fork a b l r => simp [eager,check,l,r,check_earliestFork]

/-- Type indices bind the returned supplier to the original design,
    its exact promised traffic and the selected boundary time. -/
structure Built (f : Spec A B S) (gate : Gate A) (tm : Timing) where
  hw : Realization A B
  valid : tm.Valid
  safe : Safe ⟨gate,tm⟩ hw
  correct : Compliant ⟨gate,tm⟩ hw f.run

def Built.hide {tm : Timing} (b : Built f u tm) : Certified f :=
  ⟨⟨u,tm⟩,b.hw,b.valid,b.safe,b.correct⟩

def packageChild (c : Certified f) : Built f c.ann.gate c.ann.time :=
  ⟨c.hw,c.valid,c.safe,c.correct⟩

def lower {A B S : Type} {f : Spec A B S} {u : Gate A} : (d : Design f u) → (s : Schedule d.shape) →
    d.shape.check s = true → Built f u (d.shape.time s)
  | .reg body, x, ok => by
    change Nat × Timing at x
    change decide (x.1 ≤ x.2.result ∧ x.2.result ≤ x.2.publish) = true at ok
    have h := of_decide_eq_true ok
    exact packageChild (registers body x.2 x.1 h.1 h.2)
  | .fixed child, t, ok => by
    change Timing at t
    change decide (t = child.ann.time) = true at ok
    have h := of_decide_eq_true ok
    subst t
    exact packageChild child
  | .series a b link, x, ok => by
    simp only [Design.shape,Shape.check,Bool.and_eq_true,checkSerial_iff] at ok
    exact packageChild (serial (lower a x.2.1 ok.1.1).hide (lower b x.2.2 ok.1.2).hide x.1 link ok.2)
  | .fork a b, x, ok => by
    simp only [Design.shape,Shape.check,Bool.and_eq_true,checkFork_iff] at ok
    exact packageChild (parallel (lower a x.2.1 ok.1.1).hide x.1 (lower b x.2.2 ok.1.2).hide ok.2)

def elaborate (d : Design f u) (s : Schedule d.shape) : Option (Built f u (d.shape.time s)) :=
  if ok : d.shape.check s = true then some (lower d s ok) else none

theorem accepted_iff (d : Design f u) (s : Schedule d.shape) :
    (elaborate d s).isSome = true ↔ d.shape.check s = true := by
  unfold elaborate
  split <;> simp_all

theorem constructive (d : Design f u) :
    (elaborate d d.shape.eager).isSome = true :=
  (accepted_iff d _).mpr d.shape.eager_ok

/-- Generic end-to-end theorem. All actual child calls satisfy their
    obligations. Rejected offers stutter. The only state observations
    available at this boundary are the original typed replies. -/
theorem end_to_end (d : Design f u) (s : Schedule d.shape) (ok : d.shape.check s = true)
    (xs : Delay.Stream A) :
    let built := lower d s ok
    let accepted := grant u xs
    Legal u accepted ∧ built.hw.obligations accepted ∧
      (controller built.hide).run xs = trace (d.shape.time s) accepted (f.run accepted) ∧
      (accepted = xs ↔ Legal u xs) := by
  obtain ⟨a,b,c⟩ := execute (lower d s ok).hide xs
  exact ⟨a,b,c,grant_fixed_iff _ _⟩

end Multicycle.ValueFlow.Composition
#audit_multicycle
