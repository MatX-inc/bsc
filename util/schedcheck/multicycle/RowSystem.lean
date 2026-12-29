import PipePrefix
import RowPipeline

/-! The two public methods of Pipe. An accepted clear publishes now.
It may coincide with an older step's publication. Read that result
before resetting the private pipeline for the following clock. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.RowSystem
open Contract_Pipe (Method)
open RowPipeline (source stepTime)

inductive Request (w : Nat) where
  | step (x : Fin w)
  | clear
  deriving DecidableEq, Repr

variable {w factor : Nat}

def tag : Request w → Method
  | .step _ => .m_step
  | .clear => .m_clear

def argument : Request w → Option (Fin w)
  | .step x => some x
  | .clear => none

def tags (xs : Delay.Stream (Request w)) (t : Nat) := (xs t).map tag
def inputs (xs : Delay.Stream (Request w)) (t : Nat) := (xs t).bind argument
def operand (xs : Delay.Stream (Request w)) (t : Nat) := ((inputs xs t).map Fin.val).getD 0

/-- The source reads the entire prefix. Every step is accepted. A
refused clear has no effect and must be offered again to be serviced. -/
def clearAt (xs : Delay.Stream (Request w)) (t : Nat) : Bool :=
  decide (tags xs t = some .m_clear) &&
    (List.range t).all fun i => (inputs xs i).isNone || decide (i+5 ≤ t)

def total (xs : Delay.Stream (Request w)) : Nat → Nat
  | 0 => 0
  | t+1 => if clearAt xs t then 0 else total xs t + ((inputs xs t).map Fin.val).getD 0

def answer (factor : Nat) (xs : Delay.Stream (Request w)) (t : Nat) :=
  (inputs xs t).map fun x => factor * (total xs t + x.val)

/-- Separate pins allow a step result and a clear acknowledgment on
the same clock. The Boolean is both acceptance and completion of clear. -/
def expected (factor : Nat) (xs : Delay.Stream (Request w)) (t : Nat) : Pins Nat × Bool :=
  (trace stepTime (inputs xs) (answer factor xs) t, clearAt xs t)

/-- The atomic observer sees only publications. First execute the
step due now. Then, if clear is granted, replace the new sum by zero. -/
def retired (xs : Delay.Stream (Request w)) : Nat → Nat
  | 0 => 0
  | t+1 => if clearAt xs t then 0
    else retired xs t + ((Delay.line 5 (inputs xs) t).map Fin.val).getD 0

def publications (factor : Nat) (xs : Delay.Stream (Request w)) (t : Nat) : Pins Nat × Bool :=
  let due := Delay.line 5 (inputs xs) t
  let result := due.map fun x => factor * (retired xs t + x.val)
  (⟨(inputs xs t).isSome, result, due.isSome⟩, clearAt xs t)

private theorem input_iff (xs : Delay.Stream (Request w)) (i : Nat) :
    tags xs i = some .m_step ↔ (inputs xs i).isSome = true := by
  cases h : xs i with
  | none => simp [tags, inputs, h]
  | some req => cases req <;> simp [tags, inputs, h, tag, argument]

private theorem clear_iff (xs : Delay.Stream (Request w)) (t : Nat) :
    clearAt xs t = true ↔ tags xs t = some .m_clear ∧
      ∀ i, i < t → (inputs xs i).isSome = true → i+5 ≤ t := by
  simp only [clearAt, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true,
    List.mem_range, Bool.or_eq_true, Option.isNone_iff_eq_none]
  apply and_congr_right
  intro _
  exact forall_congr' fun i => forall_congr' fun _ => by cases inputs xs i <;> simp

private def Quiet (xs : Delay.Stream (Request w)) (t : Nat) : Prop :=
  ∀ i, t ≤ i → i < t+5 → clearAt xs i = false

private theorem quiet_step {xs : Delay.Stream (Request w)} {t : Nat}
    (step : (inputs xs t).isSome = true) : Quiet xs t := by
  intro i lo hi
  apply Bool.eq_false_iff.mpr
  intro clear
  obtain ⟨offered, safe⟩ := (clear_iff xs i).mp clear
  rcases Nat.lt_or_eq_of_le lo with lt | rfl
  · exact Nat.not_le_of_gt hi (safe t lt step)
  · rw [← input_iff, offered] at step
    contradiction

/-- Before t's result is due, the published sum agrees with the
launch-time sum unless a clear has intervened. In that case there
cannot be an outstanding step from t and the published sum is zero. -/
private theorem frontier (xs : Delay.Stream (Request w)) (t : Nat) :
    (Quiet xs t → retired xs (t+5) = total xs t) ∧
    (¬ Quiet xs t → retired xs (t+5) = 0) := by
  induction t with
  | zero =>
    have fill (k : Nat) (h : k ≤ 5) : retired xs k = 0 := by
      induction k with
      | zero => rfl
      | succ k ih =>
        rw [retired, Delay.early _ _ _ (by omega), ih (by omega)]
        simp
    exact ⟨fun _ => fill _ (by decide), fun _ => fill _ (by decide)⟩
  | succ t ih =>
    rw [show t.succ+5 = (t+5)+1 by omega, retired, Delay.due, total]
    cases last : clearAt xs (t+5) with
    | true =>
      exact ⟨fun quiet => False.elim (Bool.noConfusion
        ((quiet (t+5) (by omega) (by omega)).symm.trans last)), fun _ => rfl⟩
    | false =>
      have slide (q : Quiet xs t) : Quiet xs (t+1) := by
        intro i lo hi
        rcases Nat.lt_or_eq_of_le (by omega : i ≤ t+5) with lt | rfl
        · exact q i (by omega) lt
        · exact last
      by_cases q : Quiet xs t
      · rw [ih.1 q, q t (by omega) (by omega)]
        exact ⟨fun _ => rfl, fun no => (no (slide q)).elim⟩
      · have bubble : inputs xs t = none := by
          cases eq : inputs xs t with
          | none => rfl
          | some _ => exact False.elim (q (quiet_step (by simp [eq])))
        rw [ih.2 q, bubble]
        refine ⟨fun quiet => ?_, fun _ => rfl⟩
        cases first : clearAt xs t with
        | true => rfl
        | false =>
          apply False.elim
          apply q
          intro i lo hi
          rcases Nat.lt_or_eq_of_le lo with lt | rfl
          · exact quiet i (by omega) (by omega)
          · exact first

theorem retirement (factor : Nat) (xs : Delay.Stream (Request w)) :
    expected factor xs = publications factor xs := by
  funext t
  suffices Delay.line 5 (answer factor xs) t = (Delay.line 5 (inputs xs) t).map
      (fun x => factor * (retired xs t + x.val)) by
    simp only [expected, trace, show stepTime = ⟨5,5⟩ from rfl, publications, this]
  by_cases early : t < 5
  · rw [Delay.early _ _ _ early, Delay.early _ _ _ early]
    rfl
  obtain ⟨n, rfl⟩ : ∃ n, t = n+5 := ⟨t-5, by omega⟩
  rw [Delay.due, Delay.due, answer]
  cases a : inputs xs n with
  | none => rfl
  | some x => rw [(frontier xs n).1 (quiet_step (by simp [a]))]

/-- Hardware uses only the inferred history and the current offer. -/
def route (w : Nat) : Circuit (Option (Request w)) (Option (Fin w) × Bool) :=
  (Circuit.arr (fun x => x.bind argument)).both
    (((Circuit.arr (fun x => x.map tag)).thenC RowAdmission.policy).thenC
      (Circuit.arr (fun m => decide (m = some .m_clear))))

private theorem clear_grant (xs : Delay.Stream (Request w)) (t : Nat) :
    decide (RowAdmission.policy.run (tags xs) t = some .m_clear) = clearAt xs t := by
  have grants := RowAdmission.grants (tags xs)
  apply Bool.eq_iff_iff.mpr
  rw [decide_eq_true_iff, grants.2.2.2, clear_iff]
  simp only [grants.2.2.1, input_iff]

theorem route_correct (xs : Delay.Stream (Request w)) :
    (route w).run xs = fun t => (inputs xs t, clearAt xs t) := by
  funext t
  simp only [route, Circuit.run_both, Circuit.run_thenC, Circuit.run_arr]
  exact Prod.ext rfl (clear_grant xs t)

def accepted (out : Pins Nat × Bool) : Option Method :=
  if out.2 then some .m_clear else if out.1.accepted then some .m_step else none

/-- Reading the actual grants recovers a passing stream, with no
refusal at all exactly when the offered stream already passes. -/
theorem traffic (factor : Nat) (xs : Delay.Stream (Request w)) :
    let ys := accepted ∘ publications factor xs
    (∀ len, RowAdmission.passes ys len = true) ∧
      (ys = tags xs ↔ ∀ len, RowAdmission.passes (tags xs) len = true) := by
  have ok := RowAdmission.grants (tags xs)
  have same : accepted ∘ publications factor xs = RowAdmission.policy.run (tags xs) := by
    funext t
    have step := (ok.2.2.1 t).trans (input_iff xs t)
    simp only [Function.comp_apply, accepted, publications, ← clear_grant]
    cases h : RowAdmission.policy.run (tags xs) t with
    | none => simp [h] at step ⊢; simp [step]
    | some m => cases m <;> cases a : (inputs xs t).isSome <;> simp [h, a] at step ⊢
  rw [same]
  exact ⟨ok.1, ok.2.1⟩

def restart (c : Circuit (Option (Fin w)) (Pins Nat)) :
    Circuit (Option (Fin w) × Bool) (Pins Nat × Bool) where
  State := c.State
  init := c.init
  tick s req :=
    let (pins, next) := c.tick s req.1
    ((pins, req.2), if req.2 then c.init else next)

def machine (c : Circuit (Option (Fin w)) (Pins Nat)) := (route w).thenC (restart c)

private def chunk (xs : Delay.Stream (Request w)) (start i : Nat) := inputs xs (start+i)

/-- At clock start+k the pipeline is running exactly the k ticks
since the last accepted clear. All earlier results have retired. -/
private theorem segment (c : Circuit (Option (Fin w)) (Pins Nat))
    (xs : Delay.Stream (Request w)) (t : Nat) :
    ∃ start k, t = start+k ∧ total xs start = 0 ∧
      (∀ i < k, clearAt xs (start+i) = false) ∧
      (∀ i < start, start ≤ i+5 → inputs xs i = none) ∧
      (restart c).state (fun j => (inputs xs j, clearAt xs j)) t =
        c.state (chunk xs start) k := by
  induction t with
  | zero => exact ⟨0, 0, rfl, rfl, by simp, by simp, rfl⟩
  | succ t ih =>
    rw [Circuit.state]
    cases h : clearAt xs t with
    | true =>
      refine ⟨t+1, 0, rfl, by simp [total, h], by simp, ?_, ?_⟩
      · intro i lt due
        have safe := (clear_iff xs t).mp h
        rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ lt) with earlier | rfl
        · have := safe.2 i earlier
          cases a : inputs xs i <;> simp [a] at this ⊢
          omega
        · cases a : xs i with
          | none => simp [inputs, a]
          | some req => cases req <;> simp [inputs, argument, tags, tag, a] at safe ⊢
      · simp [restart, Circuit.state]
    | false =>
      obtain ⟨start, k, rfl, zero, same, past, state⟩ := ih
      refine ⟨start, k+1, rfl, zero, ?_, past, ?_⟩
      · intro i lt
        rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ lt) with earlier | rfl
        · exact same i earlier
        · exact h
      · rw [state, Circuit.state]
        simp [restart, chunk]

private theorem chunk_total (xs : Delay.Stream (Request w)) (start k : Nat)
    (zero : total xs start = 0) (same : ∀ i < k, clearAt xs (start+i) = false) :
    (RowAccumulator.source w).state (chunk xs start) k = total xs (start+k) := by
  induction k with
  | zero => exact zero.symm
  | succ k ih =>
    rw [show start+k.succ = (start+k)+1 from rfl, total, same k (by omega), Spec.state,
      ih (fun i lt => same i (by omega))]
    cases h : inputs xs (start+k) <;> simp [chunk, h, RowAccumulator.source]

private theorem delay_chunk {A : Type} (start k : Nat) (xs ys : Delay.Stream A)
    (past : ∀ i < start, start ≤ i+5 → xs i = none)
    (same : ∀ i ≤ k, ys i = xs (start+i)) :
    Delay.line 5 ys k = Delay.line 5 xs (start+k) := by
  rw [Delay.exact_delay, Delay.exact_delay]
  split
  · rw [ite_eq_left (by omega), same _ (by omega), show start+(k-5) = start+k-5 by omega]
  · split
    · exact (past _ (by omega) (by omega)).symm
    · rfl

private theorem pins (xs : Delay.Stream (Request w)) (start k : Nat)
    (zero : total xs start = 0) (same : ∀ i < k, clearAt xs (start+i) = false)
    (past : ∀ i < start, start ≤ i+5 → inputs xs i = none) :
    trace stepTime (chunk xs start) ((source w factor).run (chunk xs start)) k =
      trace stepTime (inputs xs) (answer factor xs) (start+k) := by
  have result := delay_chunk start k (answer factor xs) ((source w factor).run (chunk xs start))
    (fun i hi due => by simp [answer, past i hi due]) (by
      intro i le
      rw [source, run_at, state_seq, chunk_total xs start i zero (fun j lt => same j (by omega))]
      rfl)
  have done := delay_chunk start k (inputs xs) (chunk xs start) past (fun _ _ => rfl)
  simp only [trace, show stepTime = ⟨5,5⟩ from rfl, result, done]
  rfl

/-- The scheduled component and the admission logic are fixed before
seeing the offers. Every stream has a physical run, and every run has
exactly the source behavior, including startup, retries and ties. -/
theorem mixed (w factor : Nat) :
    ∃ c, build? (RowPipeline.design w factor) (RowPipeline.layout w factor ⟨0,3,stepTime⟩)
        (RowPipeline.target w stepTime) (List.finRange w) List.mem_finRange = some c ∧
      ∀ xs ys, (∃ states, (RegisterMachine.binding (machine (controller c))).Run xs ys states) ↔
        ys = publications factor xs := by
  obtain ⟨c, installed, works⟩ := RowPipeline.scheduled w factor {} _ RowPipeline.alternatives.1
  refine ⟨c, installed, fun xs ys => ?_⟩
  rw [RegisterMachine.exact_run, machine, Circuit.run_thenC, route_correct, ← retirement]
  suffices (restart (controller c)).run (fun j => (inputs xs j, clearAt xs j)) = expected factor xs by
    rw [this]
  funext t
  obtain ⟨start, k, rfl, zero, same, past, state⟩ := segment (controller c) xs t
  rw [Circuit.run, state]
  change ((controller c).run (chunk xs start) k, clearAt xs (start+k)) = _
  obtain ⟨runState, run⟩ := (RegisterMachine.exact_run (controller c) (chunk xs start) _).mpr rfl
  rw [((works _).2 _ runState run).1, pins xs start k zero same past]
  rfl

/-- The reference data paths sample on acceptance and drive each
result for its due clock. A longer validity guarantee needs storage. -/
def Pulse (clk : MethodClock) (t : Timing) : Prop :=
  clk.sample.getD 0 = 0 ∧ clk.result = some t.result ∧
  clk.throughEnd.getD t.result = t.result ∧ clk.publish = t.publish

/-- The exported interface, the stage clocks, and both views of every
physical execution. The caller supplies only the argument alphabet and
the scale factor. -/
structure Implements (w factor : Nat) (c : Circuit (Option (Request w)) (Pins Nat × Bool)) : Prop where
  accumulator : Pulse (Contract_Acc.clock .m_mac) RowAccumulator.timing
  scaler : Pulse (Contract_Scale.clock .m_apply) RowPipeline.scaleTime
  step : Pulse (Contract_Pipe.clock .m_step) stepTime
  clear : Contract_Pipe.clock .m_clear = ⟨none, none, none, 0⟩
  progress : ∀ xs, ∃ ys states, (RegisterMachine.binding c).Run xs ys states
  correct : ∀ xs ys states, (RegisterMachine.binding c).Run xs ys states →
    (∀ n, RowAdmission.passes (accepted ∘ ys) n = true) ∧
    (accepted ∘ ys = tags xs ↔ ∀ n, RowAdmission.passes (tags xs) n = true) ∧
    ys = expected factor xs ∧ ys = publications factor xs
  enclosed : ∀ xs ys states, (RegisterMachine.binding c).Run xs ys states → ∀ n,
    PipeRows.Enclosed (PipeRows.inventory (accepted ∘ ys) n) (operand xs) factor (List.range n)

/-- Infer the earliest layout with both private launch offsets open.
Check it against the public timing before producing the machine. -/
def build (w factor : Nat) : Option (Circuit (Option (Request w)) (Pins Nat × Bool)) :=
  match ({} : SerialRecipe).infer RowAccumulator.timing RowPipeline.scaleTime with
  | none => none
  | some layout =>
    (build? (RowPipeline.design w factor) (RowPipeline.layout w factor layout)
      (RowPipeline.target w stepTime) (List.finRange w) List.mem_finRange).map
        (fun c => machine (controller c))

theorem pipe (w factor : Nat) :
    ∃ c, build w factor = some c ∧ Implements w factor c := by
  obtain ⟨c, installed, runs⟩ := mixed w factor
  refine ⟨machine (controller c), ?_, ⟨rfl,rfl,rfl,rfl⟩, ⟨rfl,rfl,rfl,rfl⟩, ⟨rfl,rfl,rfl,rfl⟩, rfl,
    fun xs => ⟨_, (runs xs _).mpr rfl⟩, ?_, ?_⟩
  · simp [build, RowPipeline.alternatives.1, installed]
  · intro xs ys states run
    have eq := (runs xs ys).mp ⟨states, run⟩
    rw [eq]
    exact ⟨(traffic factor xs).1, (traffic factor xs).2, (retirement factor xs).symm, rfl⟩
  · intro xs ys states run n
    rw [(runs xs ys).mp ⟨states, run⟩]
    exact PipeRows.checked_prefix factor _ n _ ((traffic factor xs).1 n)

section Records
open Multicycle.Annotations Multicycle.ProtectedCut PipeRows

/-- The front of the serial execution after k accepted-stream slots
is the source prefix sum. A refused clear contributes an empty block. -/
private theorem serial_total (factor : Nat) (xs : Delay.Stream (Request w)) (n k : Nat)
    (le : k ≤ n) :
    let s := snapshot (accepted ∘ expected factor xs) n
    ∃ st, run (action (operand xs) factor s) (List.range k) (fun _ => 0) = some st ∧
      st (.inl (.inl false)) = total xs k := by
  intro s
  induction k with
  | zero => exact ⟨_,rfl,rfl⟩
  | succ k ih =>
    obtain ⟨st,ran,front⟩ := ih (by omega)
    have lt : k < n := le
    rw [List.range_succ,run_append,ran,Option.bind_some,total]
    have ⟨live,name⟩ : s.live k = (clearAt xs k || (inputs xs k).isSome) ∧
        s.method k = (if clearAt xs k then .m_clear else .m_step) := by
      cases c : clearAt xs k <;> cases a : inputs xs k <;>
        simp [s,snapshot,RowGate.sample,accepted,expected,trace,lt,c,a]
    cases c : clearAt xs k with
    | true =>
      simp only [c,Bool.true_or,ite_true] at live name ⊢
      obtain ⟨u,one,reset,_⟩ := clear_value (operand xs) factor name st
      exact ⟨u,by simp [run, action, live, one], reset⟩
    | false =>
      simp only [c,Bool.false_or,Bool.false_eq_true,ite_false] at live name ⊢
      cases a : inputs xs k with
      | none => exact ⟨st,by simp [run,action,live,a], by simpa using front⟩
      | some x =>
        obtain ⟨u,one,_,sum,_⟩ := step_value (operand xs) factor name st
        exact ⟨u,by simp [run,action,live,a,one], by rw [sum, front, operand, a]⟩

/-- For any accepted prefix containing this step, the physical event
record from its due cut onward equals the machine's one-clock pulse.
This includes a simultaneous clear and any later reset. -/
theorem result_at {c : Circuit (Option (Request w)) (Pins Nat × Bool)}
    (built : build w factor = some c) {xs ys states}
    (running : (RegisterMachine.binding c).Run xs ys states) {n h : Nat} (lt : h < n)
    {x : Fin w} (input : inputs xs h = some x) {cut : CutTime}
    (due : (⟨(h+5 : Nat),1⟩ : CutTime) ≤ cut) :
    let calls := accepted ∘ ys
    ∃ out, run (step (snapshot calls n) (operand xs) factor)
      (through (inventory calls n) (operand xs) factor cut) (fun _ => 0) = some out ∧
      (ys (h+5)).1.value = some (out (result h)) ∧
      out (result h) = factor * (total xs h + x.val) := by
  obtain ⟨installed,found,ok⟩ := pipe w factor
  rw [built] at found
  cases Option.some.inj found
  have enclosed := ok.enclosed xs ys states running n
  have correct := (ok.correct xs ys states running).2.2.1
  subst ys
  have taken : (accepted ∘ expected factor xs) h = some .m_step := by
    have no := quiet_step (xs := xs) (t := h) (by simp [input]) h (by omega) (by omega)
    simp [accepted,expected,trace,no,input]
  obtain ⟨pre,before,front⟩ := serial_total factor xs n h (Nat.le_of_lt lt)
  obtain ⟨out,ran,value⟩ := recorded factor _ n _ enclosed lt taken due before
  rw [front,operand,input] at value
  refine ⟨out,ran,?_,value⟩
  change Delay.line 5 (answer factor xs) (h+5) = _
  rw [Delay.due,answer,input,value]
  rfl

end Records

def offers : Delay.Stream (Request 4)
  | 0 => some (.step 3)
  | 4 | 5 => some .clear
  | 6 => some (.step 2)
  | _ => none

def examplePins := (build 4 7).map fun c => [4,5,11].map (c.run offers)

/-- Clear at +4 is refused. The retry at +5 coincides with the first
result. The next step starts from zero and produces 7*2. -/
theorem retry : examplePins = some
    [(⟨false,none,false⟩,false), (⟨false,some 21,true⟩,true), (⟨false,some 14,true⟩,false)] := by
  obtain ⟨c, found, ok⟩ := pipe 4 7
  obtain ⟨state, run⟩ := (RegisterMachine.exact_run c offers _).mpr rfl
  have published := (ok.correct offers _ state run).2.2.2
  simp only [examplePins, found, Option.map_some, published]
  decide

end Schedcheck.Multicycle.RowSystem
