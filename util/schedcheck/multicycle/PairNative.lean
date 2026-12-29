import PairAtomic

/-! Carry a checked native run into the footprint bridge. Each tick
has its own output wires. Erase the inert internal rule and retain
the exact method result returned by those wires at every site. -/

open Modular Emit Multicycle.ProtectedCut Multicycle.Annotations
namespace Schedcheck.Multicycle.PairFootprints
open InferPair

variable (τ : Timing) {V H P : Type} {n : Nat} (ops : MkPair.Ops V) (E : EqC V)
  (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)

/-- This particular fixture has an empty disjointness table. -/
theorem built [Inhabited V] : Built MkPair.X (MkPair.modU ops E lv sub) := by
  apply MkPair.built
  constructor
  intro _ d bad
  change Nat.blt d 0 = true at bad
  cases d <;> contradiction

private theorem append_group {X : Iface} {child : Modular.Module V X} {o : Outs X.M V}
    {a b c : child.S} {xs ys : List (X.M × V)}
    (left : ExecG child o a xs b) (right : ExecG child o b ys c) :
    ExecG child o a (xs ++ ys) c := by
  induction left with
  | nil => exact right
  | cons m _ ih => exact .cons m (ih right)

variable (u : MkPair.St → Nat → V) (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U)

private theorem flatten_clock {X : Iface} {child : Modular.Module V X} {o : Outs X.M V}
    {a b : child.S} {order : List (List (X.M × V) ⊕ child.R)}
    (inert : ∀ r st out, child.rule r st out → out = st)
    (ran : Exec child o a order b) : ExecG child o a (groups order).flatten b := by
  induction ran with
  | nil => exact .nil _
  | grp group _ ih => exact append_group group ih
  | rule rule _ ih =>
    rw [inert _ _ _ rule] at ih
    exact ih

private theorem group_nil {X : Iface} {child : Modular.Module V X} {o : Outs X.M V}
    {a b : child.S} (ran : ExecG child o a [] b) : b = a := by cases ran; rfl

private theorem group_cons {X : Iface} {child : Modular.Module V X} {o : Outs X.M V}
    {a b : child.S} {c : X.M × V} {es : List (X.M × V)} (ran : ExecG child o a (c :: es) b) :
    ∃ mid, child.meth c.1 c.2 a (o.ret c.1) mid ∧ ExecG child o mid es b := by
  cases ran with
  | cons call tail => exact ⟨_,call,tail⟩

def store (regs : Registers ops lv sub) (log : Event H → V) : Store (Key H) V
  | .inl i => regs ⟨.reg,i⟩
  | .inr e => log e

private theorem pack_store (regs : Registers ops lv sub) (log : Event H → V) (e : Event H) :
    pack ops lv sub (focus e (store ops lv sub regs log)) = regs := by
  funext j
  rcases j with ⟨κ,i⟩
  cases κ
  rfl

variable (s : Sample H Bool Empty) (arg : H → V)

def portCall (e : Event H) := (methodAt s e,arg e.1)

variable [DecidableEq H]

def remember (o : Outs MkPair.X.M V) (es : List (Event H)) (log : Event H → V) (e : Event H) :=
  if e ∈ es then o.ret (methodAt s e) else log e

theorem group_executes (o : Outs MkPair.X.M V) (es : List (Event H))
    (a b : Registers ops lv sub) (log : Event H → V)
    (ran : ExecG ((MkPair.modU ops E lv sub).at (u,sk)) o a (es.map (portCall s arg)) b) :
    Executes s arg ops E u lv sub sk es (store ops lv sub a log)
      (store ops lv sub b (remember s o es log)) := by
  induction es generalizing a log with
  | nil =>
    have equal : b = a := group_nil ran
    subst b
    rw [show remember s o [] log = log by funext e; simp [remember]]
    rfl
  | cons e es ih =>
    obtain ⟨_,call,tail⟩ := group_cons ran
    have split : remember s o (e :: es) log = remember s o es (remember s o [e] log) := by
      funext i
      simp [remember]
      grind
    rw [split]
    refine ⟨_,⟨?_,?_⟩,ih _ _ tail⟩
    · rw [pack_store,pack_store]
      simpa [store,remember,portCall] using call
    · intro f ne
      simp [store,remember,ne]

variable {s} (i : Inventory s)

/-- A hardware clock can be consumed when its flattened method names
and operands agree with the modeled sites in physical order. -/
def atClock (t : Nat) :=
  (i.trace events (stamp τ s)).filter fun e => decide ((stamp τ s e).cycle = t)

def aligned [DecidableEq V] (owners : Launches Bool V) (n : Nat) : Bool :=
  (List.range n).all fun t =>
    decide (((τ.schedule V).groupsAt owners t).flatten = (atClock τ i t).map (portCall s arg))

variable {owners : Launches Bool V}
  (hw : (τ.schedule V).Run (MkPair.modU ops E lv sub) owners n)

theorem tick [Inhabited V] [DecidableEq V]
    (ok : checkTimedCalls (τ.schedule V).rows owners n = true) (matchSites : aligned τ arg i owners n = true)
    (t : Fin n) (log : Event H → V) :
    Executes s arg ops E u lv sub sk (atClock τ i t.val) (store ops lv sub (hw.state t.castSucc) log)
      (store ops lv sub (hw.state t.succ) (remember s (hw.outputs t) (atClock τ i t.val) log)) := by
  obtain ⟨orders,run⟩ := (τ.schedule V).built_serial (built ops E lv sub) hw ok
  obtain ⟨groupsEq,exec⟩ := run t
  obtain ⟨final,ran,last,_⟩ := exec (u,sk)
  have flat := flatten_clock (child := (MkPair.modU ops E lv sub).at (u,sk))
    (rule_unchanged ops E u lv sub sk) ran
  rw [groupsEq, of_decide_eq_true (List.all_eq_true.mp matchSites _ (List.mem_range.mpr t.isLt))] at flat
  rw [last,clean_eq]
  exact group_executes ops E lv sub u sk s arg _ _ _ _ _ flat

/-- The cut just before clock k. All event phases are nonnegative. -/
def boundary (k : Nat) : CutTime := ⟨k,-1⟩

omit [DecidableEq H] in
private theorem before {s : Sample H Bool Empty} (k : Nat) (e : Event H) :
    decide (stamp τ s e ≤ boundary k) = decide ((stamp τ s e).cycle < k) := by
  apply Bool.eq_iff_iff.mpr
  simp only [decide_eq_true_eq]
  change ((stamp τ s e).cycle < k ∨ ((stamp τ s e).cycle = k ∧ (e.2.toNat : Int) ≤ -1)) ↔ _
  omega

omit [DecidableEq H] in
private theorem start : physical τ i (boundary 0) = [] := by
  simp only [physical, before]
  apply List.filter_eq_nil_iff.mpr
  intro e _ hit
  have neg := of_decide_eq_true hit
  change ((s.accept e.1).cycle : Int) + (offset τ (s.method e.1) e.2).cycle < (0 : Nat) at neg
  omega

omit [DecidableEq H] in
private theorem next (k : Nat) :
    physical τ i (boundary (k+1)) = physical τ i (boundary k) ++ atClock τ i k := by
  have sorted : (i.trace events (stamp τ s)).Pairwise
      (fun a b => (stamp τ s a).cycle ≤ (stamp τ s b).cycle) :=
    (i.chronological _ _).imp fun le => le.elim Int.le_of_lt (fun h => Int.le_of_eq h.1)
  simp only [physical, atClock, before]
  generalize i.trace events (stamp τ s) = xs at sorted ⊢
  induction xs with
  | nil => rfl
  | cons e es ih =>
    obtain ⟨le,tail⟩ := List.pairwise_cons.mp sorted
    simp only [List.filter_cons, decide_eq_true_eq, ih tail]
    by_cases early : (stamp τ s e).cycle < k
    · simp [early, show (stamp τ s e).cycle ≠ k by omega]
      omega
    · have empty : es.filter (fun a => decide ((stamp τ s a).cycle < k)) = [] := by
        apply List.filter_eq_nil_iff.mpr
        intro a ha hit
        exact early (Int.lt_of_le_of_lt (le a ha) (of_decide_eq_true hit))
      simp only [empty, List.nil_append, early, ite_false]
      split <;> split <;> first | rfl | omega

/-- Remember the actual return of each method at its own clock.
There is no need for an output on an idle tick to remain stable. -/
theorem prefix_executes [Inhabited V] [DecidableEq V]
    (ok : checkTimedCalls (τ.schedule V).rows owners n = true) (matchSites : aligned τ arg i owners n = true)
    (log : Event H → V) (k : Nat) (hk : k ≤ n) :
    ∃ saved, Executes s arg ops E u lv sub sk (physical τ i (boundary k))
        (store ops lv sub (hw.state 0) log) (store ops lv sub (hw.state ⟨k,Nat.lt_succ_of_le hk⟩) saved) ∧
      ∀ e ∈ physical τ i (boundary k), ∃ t : Fin n, t.val < k ∧
        (stamp τ s e).cycle = t.val ∧ (hw.outputs t).ret (methodAt s e) = saved e := by
  induction k with
  | zero =>
    rw [start]
    exact ⟨log,rfl,by simp⟩
  | succ k ih =>
    let t : Fin n := ⟨k,hk⟩
    obtain ⟨prev,ran,older⟩ := ih (Nat.le_of_succ_le hk)
    have now := tick τ ops E lv sub u sk arg i hw ok matchSites t prev
    rw [next]
    refine ⟨remember s (hw.outputs t) (atClock τ i k) prev,?_,?_⟩
    · rw [executes_iff,run_append, (executes_iff _ _ _ _ _ _ _ _ _ _ _).mp ran]
      exact (executes_iff _ _ _ _ _ _ _ _ _ _ _).mp now
    · intro e he
      by_cases current : e ∈ atClock τ i k
      · exact ⟨t,Nat.lt_succ_self _,of_decide_eq_true (List.mem_filter.mp current).2,
          by simp [remember,current]⟩
      · obtain ⟨j,prior,time,ret⟩ := older e ((List.mem_append.mp he).resolve_right current)
        exact ⟨j,Nat.lt_succ_of_lt prior,time,by simpa [remember,current] using ret⟩

variable [DecidableEq P] (owner : H → P) (q : List P) (pub : P → CutTime)

/-- A serial explanation of the actual return wires of all published
sites at the boundary after k clocks. -/
def Explains (log : Event H → V) (k : Nat) : Prop :=
  let done := completed q pub (boundary k)
  ∃ ref, Executes s arg ops E u lv sub sk (serial τ i owner done) (store ops lv sub (hw.state 0) log) ref ∧
    ∀ h, s.live h = true → owner h ∈ done → ∀ e ∈ events h,
      ∃ t : Fin n, t.val < k ∧ (stamp τ s e).cycle = t.val ∧
        (hw.outputs t).ret (methodAt s e) = ref (.inr e)

/-- Native legality justifies each tick. The generated footprint
rows justify the different ordering by published owners. -/
theorem hardware [Inhabited V] [DecidableEq V]
    (ok : checkTimedCalls (τ.schedule V).rows owners n = true) (matchSites : aligned τ arg i owners n = true)
    (accepted : check s (rows τ) i.ids owner q = true)
    (native : ∀ h, s.live h = true → pub (owner h) = publish τ s h)
    (log : Event H → V) (k : Nat) (hk : k ≤ n) :
    Explains τ ops E lv sub u sk arg i hw owner q pub log k := by
  obtain ⟨saved,ran,seen⟩ := prefix_executes τ ops E lv sub u sk arg i hw ok matchSites log k hk
  have cert := publishes τ arg ops E u lv sub sk i owner q pub accepted native
  obtain ⟨ref,serialRun,agree⟩ := cert.atomic _ _ _ ran
  refine ⟨ref,serialRun,?_⟩
  intro h live done e mem
  have due : publish τ s h ≤ boundary k := by
    rw [← native h live]
    exact of_decide_eq_true (List.mem_filter.mp done).2
  have deadline : stamp τ s e ≤ publish τ s h := (model τ arg ops E u i).callDeadline h live e mem
  have fired : e ∈ physical τ i (boundary k) := List.mem_filter.mpr
    ⟨(i.mem_trace _ _ e).mpr ⟨h,live,mem⟩,decide_eq_true (CutTime.le_trans deadline due)⟩
  obtain ⟨t,prior,time,ret⟩ := seen e fired
  exact ⟨t,prior,time,ret.trans (agree e (by rw [owned h e mem]; exact done))⟩

/-- A single serial execution reproduces both final registers and
every site's return at its own hardware clock. -/
def Drained (log : Event H → V) : Prop :=
  ∃ saved, Executes s arg ops E u lv sub sk (serial τ i owner q)
      (store ops lv sub (hw.state 0) log) (store ops lv sub (hw.state (Fin.last n)) saved) ∧
    ∀ e ∈ i.trace events (stamp τ s), ∃ t : Fin n,
      (stamp τ s e).cycle = t.val ∧ (hw.outputs t).ret (methodAt s e) = saved e

/-- Once all calls are due, the observed registers also have a
serial explanation. A successful check on a shorter prefix alone
would leave pending writes out of this comparison. -/
theorem hardware_drained [Inhabited V] [DecidableEq V]
    (ok : checkTimedCalls (τ.schedule V).rows owners n = true) (matchSites : aligned τ arg i owners n = true)
    (accepted : check s (rows τ) i.ids owner q = true)
    (native : ∀ h, s.live h = true → pub (owner h) = publish τ s h)
    (due : ∀ h, s.live h = true → publish τ s h ≤ boundary n) (log : Event H → V) :
    Drained τ ops E lv sub u sk arg i hw owner q log := by
  have all : physical τ i (boundary n) = i.trace events (stamp τ s) := by
    apply List.filter_eq_self.mpr
    intro e he
    obtain ⟨h,live,mem⟩ := (i.mem_trace _ _ e).mp he
    exact decide_eq_true (CutTime.le_trans
      ((model τ arg ops E u i).callDeadline h live e mem) (due h live))
  obtain ⟨saved,ran,seen⟩ := prefix_executes τ ops E lv sub u sk arg i hw ok matchSites log n (Nat.le_refl n)
  rw [all] at ran seen
  have cert := publishes τ arg ops E u lv sub sk i owner q pub accepted native
  refine ⟨saved,cert.drained _ _ ran,?_⟩
  intro e mem
  obtain ⟨t,_,time,wire⟩ := seen e mem
  exact ⟨t,time,wire⟩

/-! Construct a hardware witness from the emitted combinational logic.
Each register returns its pre-state on its single read port. This
construction does not assume that arbitrary requests pass either
the per-clock legality check or the atomic placement check. -/

namespace Circuit

variable {V : Type} (ops : MkPair.Ops V) (E : EqC V)
    (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)

def wires (calls : List (List (MkPair.X.M × V))) : Wires MkPair.X.M V where
  en m := calls.flatten.any fun c => decide (c.1 = m)
  arg m := (lastArg m calls.flatten).getD ops.z

theorem drives (calls : List (List (MkPair.X.M × V))) :
    Drives MkPair.X.ann (wires ops calls) calls := by
  constructor
  · intro m _
    simp only [wires,List.any_eq_true,decide_eq_true_eq]
    constructor
    · rintro ⟨⟨j,x⟩,mem,eq⟩
      exact ⟨x, by rwa [← eq]⟩
    · rintro ⟨x,mem⟩
      exact ⟨_,mem,rfl⟩
  · intro m x last
    simp [wires,last]

def outputs (st : Registers ops lv sub) : MkPair.OC V
  | ⟨.reg,i⟩ => ⟨fun _ => true,fun _ => st ⟨.reg,i⟩⟩

noncomputable def signals (st : Registers ops lv sub) (w : Wires MkPair.X.M V) :
    (MkPair.modU ops E lv sub).Sig :=
  ⟨w, outputs ops lv sub st, (MkPair.comb ops E (outputs ops lv sub st) w).1,
    fun ⟨.reg,_⟩ => ()⟩

noncomputable def advance (st : Registers ops lv sub) (w : Wires MkPair.X.M V) :
    Registers ops lv sub
  | ⟨.reg,i⟩ => cval (st ⟨.reg,i⟩) ((signals ops E lv sub st w).wc ⟨.reg,i⟩) 1

theorem step (st : Registers ops lv sub) (w : Wires MkPair.X.M V) :
    (MkPair.modU ops E lv sub).hw st w (MkPair.comb ops E (outputs ops lv sub st) w).2
      (advance ops E lv sub st w) (signals ops E lv sub st w) := by
  refine ⟨rfl,?_,fun _ => rfl,rfl,fun _ _ => rfl,fun _ => ⟨rfl,rfl⟩⟩
  rintro ⟨κ,i⟩
  cases κ
  refine ⟨?_,rfl⟩
  intro j
  rw [MkPair.fin1 j]
  rfl

theorem assertions (st : Registers ops lv sub) (w : Wires MkPair.X.M V) :
    (MkPair.modU ops E lv sub).ok (signals ops E lv sub st w) := by
  refine ⟨⟨?_,?_⟩,?_⟩
  · intro g h; change Nat.blt g 0 = true at h; cases g <;> contradiction
  · intro c h; change Nat.blt c 0 = true at h; cases c <;> contradiction
  · rintro ⟨κ,i⟩; cases κ; trivial

theorem ready (oc : MkPair.OC V) (w : Wires MkPair.X.M V) (m : MkPair.X.M) :
    (MkPair.comb ops E oc w).2.rdy m = true := by
  have all : m = 0 ∨ m = 1 ∨ m = 2 := by revert m; decide
  change MkPair.CF ops E oc (MkPair.nR + m.val) = true
  unfold MkPair.CF MkPair.RD
  rcases all with rfl | rfl | rfl <;> rfl

-- Only the issued calls reach the physical circuit.
variable (issued : PhaseSchedule MkPair.X Bool V V 3) (owners : Launches Bool V) (init : Registers ops lv sub)

noncomputable def states : Nat → Registers ops lv sub
  | 0 => init
  | k+1 => advance ops E lv sub (states k) (wires ops (issued.groupsAt owners k))

noncomputable def realize (n : Nat) :
    issued.Run (MkPair.modU ops E lv sub) owners n where
  state t := states ops E lv sub issued owners init t.val
  wires t := wires ops (issued.groupsAt owners t.val)
  outputs t := (MkPair.comb ops E (outputs ops lv sub (states ops E lv sub issued owners init t.val))
    (wires ops (issued.groupsAt owners t.val))).2
  signals t := signals ops E lv sub (states ops E lv sub issued owners init t.val)
    (wires ops (issued.groupsAt owners t.val))
  clean _ := clean_eq ops E lv sub _
  drives _ := drives ops _
  step _ := step ops E lv sub _ _
  ok _ := assertions ops E lv sub _ _
  ready _ c _ _ := ready ops E _ _ c.1

noncomputable def witness (n : Nat) :=
  realize ops E lv sub (τ.schedule V) owners init n

end Circuit

end Schedcheck.Multicycle.PairFootprints
