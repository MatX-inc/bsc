import InferPair

/-! A footprint model for the two operations of GeneratedPair.program.
An occurrence has two sites. Clock offsets come from the placement,
and the site index breaks ties within a tick. Publish after both sites.
The model reads each actual emitted program. Only the executable row
generator uses the static port table in place of that program. -/

open Modular Emit Multicycle.ProtectedCut Multicycle.SparseSchedule
open Multicycle.Annotations Multicycle.PrincipalSource
namespace Schedcheck.Multicycle.PairFootprints
open Multicycle.Annotations.TimingInference
open InferPair

variable {H V : Type}

abbrev Event (H : Type) := H × Bool
abbrev Key (H : Type) := Cell ⊕ Event H

/-- A placement and a cut for each operation, with every emitted
site due by that cut. The solver discharges this for every solution. -/
structure Timing where
  choice : TimingProgram.Solution Bool (Fin 3)
  due : ∀ x j, (((GeneratedPair.program Bool).placement choice.1).time x j).atTime 0 ≤
    (((GeneratedPair.program Bool).pattern choice).publish x).atTime 0

def Timing.ofFits {r : Requirements Bool} {sol : TimingProgram.Solution Bool (Fin 3)}
    (ok : ((GeneratedPair.program Bool).placement sol.1).Fits r sol.2) : Timing where
  choice := sol
  due x j := ((((GeneratedPair.program Bool).placement sol.1).bounds_iff r sol.2 x).mp
    (ok.2.1 x)).2 j (by change j ∈ [false,true]; cases j <;> simp)

/-- The original example for comparison with inferred schedules. -/
def reference : Timing := ⟨(2,fun x => if x then 2 else 0),by decide⟩

variable (τ : Timing)

def Timing.schedule (V : Type) := (GeneratedPair.program V).schedule τ.choice.1

def name := (GeneratedPair.program Bool).child

def offset := ((GeneratedPair.program Bool).placement τ.choice.1).time

def pattern := (GeneratedPair.program Bool).pattern τ.choice

def publication := (pattern τ).publish

/-- The order and payload of the events are exactly those of the plan,
including both calls in the same clock of the immediate operation. -/
theorem placement (x : Bool) (v : V) (base t : Nat) :
    actual t (τ.schedule V).body ⟨x,v,base⟩ =
      (([false,true].filter fun i => decide (base + (offset τ x i).cycle = t)).map
        fun i => (name x i,v)) :=
  (GeneratedPair.program V).actual_eq τ.choice.1 x v base t

def access (x i : Bool) := (GeneratedPair.program Bool).access (name x i)

def methods := (GeneratedPair.program Bool).names
def depth := (pattern τ).depth methods

theorem full (x : Bool) : x ∈ methods := (GeneratedPair.program Bool).full x

theorem depth_eq : depth reference = 2 := by decide

theorem bounded : (pattern τ).Bounded (depth τ) := Horizon.Pattern.bounded_depth full

def rows : List (Interaction Bool Empty) := (GeneratedPair.program Bool).rows τ.choice

theorem checked : (pattern reference).check methods (depth reference)
    ((pattern reference).compact methods (depth reference)) = true := by decide

def render : Option String :=
  (pattern reference).render? methods (depth reference)
    (fun x => if x then "delayed" else "immediate")

def events (h : H) : List (Event H) := [(h,false),(h,true)]

theorem owned (h : H) (e : Event H) (mem : e ∈ events h) : e.1 = h := by
  simp [events] at mem
  rcases mem with rfl | rfl <;> rfl

variable (s : Sample H Bool Empty) (arg : H → V)

def methodAt (e : Event H) := name (s.method e.1) e.2

def stamp (e : Event H) : CutTime :=
  (offset τ (s.method e.1) e.2).atTime (s.accept e.1).cycle

def publish (h : H) : CutTime :=
  (publication τ (s.method h)).atTime (s.accept h).cycle

def launch (h : H) : Launch Bool V := ⟨s.method h,arg h,(s.accept h).cycle⟩

def atTick (h : H) (t : Nat) :=
  ((events h).filter fun e => decide ((stamp τ s e).cycle.toNat = t)).map
    fun e => (methodAt s e,arg e.1)

theorem scheduled (h : H) (t : Nat) :
    actual t (τ.schedule V).body (launch s arg h) = atTick τ s arg h t := by
  rw [launch,placement]
  simp [atTick,events,methodAt,stamp,Horizon.Offset.atTime,← Int.natCast_add]
  grind

variable (ops : MkPair.Ops V) (E : EqC V) (u : MkPair.St → Nat → V)

noncomputable def program (e : Event H) :=
  (MkPair.P ops E u).body (methodAt s e) (arg e.1)

/-- Any reply sequence produces the same accesses for these bodies. -/
noncomputable def touches (e : Event H) :=
  walk (u (.inl (methodAt s e))) 0 (program s arg ops E u e)

theorem touches_eq (e : Event H) :
    touches s arg ops E u e = accesses (.inl (methodAt s e)) :=
  program_accesses ops E u _ _ _

theorem timed (h : H) :
    (events h).flatMap (fun e => (touches s arg ops E u e).map
      fun a => ((stamp τ s e).cycle.toNat,a)) =
    atOwner (τ.schedule V) [launch s arg h] := by
  simp only [events, List.flatMap_cons, List.flatMap_nil, List.append_nil, touches_eq,
    atOwner, launch, methodAt, stamp, Horizon.Offset.atTime, ← Int.natCast_add, Int.toNat_natCast]
  cases m : s.method h <;> rfl

/-- Every actual child call is in the model at the issued clock. -/
theorem issued (h : H) (oc : MkPair.OC V) (w : Wires MkPair.X.M V) (t : Nat)
    (c : MkPair.X.M × V) (hc : c ∈ actual t (τ.schedule V).body (launch s arg h)) :
    ∀ d ∈ trS (MkPair.P ops E u) oc w (.inl c.1), ∃ e ∈ events h,
      (stamp τ s e).cycle.toNat = t ∧ decode ⟨d.1,d.2.1⟩ ∈ touches s arg ops E u e := by
  intro d hd
  have mem := covers (τ.schedule V) [launch s arg h] ops E u oc w t c (by simpa using hc) d hd
  rw [← timed τ s arg ops E u h] at mem
  obtain ⟨e,he,entry⟩ := List.mem_flatMap.mp mem
  obtain ⟨a,ha,eq⟩ := List.mem_map.mp entry
  obtain ⟨time,rfl⟩ := Prod.mk.inj eq
  exact ⟨e,he,time,ha⟩

def R (e : Event H) : Key H → Prop
  | .inl i => .read i ∈ touches s arg ops E u e
  | .inr _ => False

def W (e : Event H) : Key H → Prop
  | .inl i => .write i ∈ touches s arg ops E u e
  | .inr f => f = e

theorem access_exact (e : Event H) :
    (access (s.method e.1) e.2).Describes (R s arg ops E u e) (W s arg ops E u e) Prod.fst e.1 := by
  have ports : ∀ (x j : Bool) (i : Cell),
      (Touch.read i ∈ accesses (.inl (name x j)) ↔ i ∈ (access x j).reads) ∧
      (Touch.write i ∈ accesses (.inl (name x j)) ↔ i ∈ (access x j).writes) := by decide
  constructor
  · intro i
    rw [R, touches_eq]
    exact (ports _ _ i).1
  · intro i
    rw [W, touches_eq]
    exact (ports _ _ i).2
  · rintro t (no | eq)
    · exact False.elim no
    · exact congrArg Prod.fst eq

variable [DecidableEq H]

def focus (e : Event H) (st : Store (Key H) V) : File V
  | none => st (.inr e)
  | some i => st (.inl i)

def save (e : Event H) (st : Store (Key H) V) (t : File V) : Store (Key H) V
  | .inl i => t (some i)
  | .inr f => if f = e then t none else st (.inr f)

noncomputable def step (e : Event H) (st : Store (Key H) V) :=
  (execute (program s arg ops E u e) (focus e st)).map (save e st)

theorem locality (e : Event H) :
    Local (R s arg ops E u e) (W s arg ops E u e) (step s arg ops E u e) := by
  have h := inferred_local ops E u (methodAt s e) (arg e.1)
  constructor
  · intro st t ran k untouched
    obtain ⟨out,eq,rfl⟩ := Option.map_eq_some_iff.mp ran
    cases k with
    | inl i => exact h.frame eq (some i) (by simpa [W,touches_eq,output,writes] using untouched)
    | inr a => exact ite_eq_right (show a ≠ e from untouched)
  · intro st t same
    have agree : Agree (input (reads (methodAt s e))) (focus e st) (focus e t) := by
      intro k rd
      cases k with
      | none => exact False.elim rd
      | some i => exact same (.inl i) (by simpa [R,touches_eq,input,reads] using rd)
    obtain ⟨guard,values⟩ := h.reads agree
    refine ⟨by simpa only [step,program,Option.map_eq_none_iff] using guard, ?_⟩
    intro a b ha hb k wr
    obtain ⟨l,hl,rfl⟩ := Option.map_eq_some_iff.mp ha
    obtain ⟨r,hr,rfl⟩ := Option.map_eq_some_iff.mp hb
    cases k with
    | inl i => exact values hl hr (some i) (by simpa [W,touches_eq,output,writes] using wr)
    | inr a =>
      change a = e at wr
      subst a
      simpa [save] using values hl hr none trivial

private theorem translated (a b : Horizon.Offset) (t : Int) :
    a.atTime t ≤ b.atTime t ↔ a.atTime 0 ≤ b.atTime 0 := by
  change (t + a.cycle < t + b.cycle ∨ (t + a.cycle = t + b.cycle ∧ a.phase ≤ b.phase)) ↔
    (0 + (a.cycle : Int) < 0 + b.cycle ∨ (0 + (a.cycle : Int) = 0 + b.cycle ∧ a.phase ≤ b.phase))
  omega

variable {s} (i : Inventory s)

noncomputable def model :
    FootprintModel H Bool Empty (Event H) (Key H) V CutTime where
  sample := s
  R := R s arg ops E u
  W := W s arg ops E u
  step := step s arg ops E u
  locality := locality s arg ops E u
  phys := i.trace events (stamp τ s)
  physNodup := i.nodup _ _ Prod.fst (by intro h; simp [events]) owned
  stamp := stamp τ s
  chronological := i.chronological _ _
  callEvents := events
  eventCall := Prod.fst
  callOwned h _ := owned h
  callNodup _ _ := by simp [events]
  inventory := i.mem_trace _ _
  callPublish := publish τ s
  callDeadline h _ e mem := by
    unfold stamp publish
    rw [owned h e mem, translated]
    exact τ.due _ _
  callInternal h _ := by
    have strict (x : Bool) : ¬ (offset τ x true).atTime 0 ≤ (offset τ x false).atTime 0 := by
      have read : (offset τ x false).atTime 0 = ⟨0,0⟩ := by cases x <;> rfl
      rw [read]
      change ¬ (0 + ((offset τ x true).cycle : Int) < 0 ∨
        (0 + ((offset τ x true).cycle : Int) = 0 ∧ (1 : Int) ≤ 0))
      omega
    simp [events, stamp, translated]
    exact fun _ => strict _

theorem describes : (pattern τ).Describes (model τ arg ops E u i) Prod.mk := by
  constructor
  · intros; rfl
  · intros; rfl
  · intros; rfl
  · intro h k _ _ ne a _ b _
    exact Horizon.Access.conflicts_iff (R := R s arg ops E u) (W := W s arg ops E u)
      (access_exact s arg ops E u (h,a)) (access_exact s arg ops E u (k,b)) ne
  · intros; exact ⟨fun ord => ⟨rfl,ord⟩,And.right⟩

theorem exact_rows {h k : H} (lh : s.live h = true) (lk : s.live k = true)
    (ne : h ≠ k) (p : Position) :
    Forbids s (rows τ) h k p ↔ ¬ (model τ arg ops E u i).Supports h k p :=
  Horizon.Pattern.generate_exact full (bounded τ) (describes τ arg ops E u i) lh lk ne p

theorem cover : (model τ arg ops E u i).RowsCoverFootprints (rows τ) :=
  (GeneratedPair.program Bool).coverage (s := τ.choice) (describes τ arg ops E u i)

end Schedcheck.Multicycle.PairFootprints
