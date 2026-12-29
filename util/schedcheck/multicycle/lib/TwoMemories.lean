import Join
import RigidMemory
import Export

/-!
A mutable index memory feeds a second memory with a bank restriction.
The first memory returns its old entry, and a private toggling register
selects the final word within that bank. The register and both memories
participate in one enclosing atomic step. Admission knows the bank before
the index memory returns, but need not know the word.
-/
namespace Multicycle.ValueFlow.Composition.TwoMemories
open Delay RigidMemory

abbrev Address := Bool × Bool
abbrev Input := Request Address Address
abbrev Lookup := Request Address Bool

def tagged (x : Input) : Bool :=
  match x.2 with
  | none => true
  | some (target,value) => decide (target.1 = value.1)

def sourceGate : Gate Input := ⟨tagged,0,fun _ _ _ => false⟩

def indexSpec := spec (id : Address → Address)

def index : Certified indexSpec :=
  let ram := certify (id : Address → Address) (fun _ _ => false)
    ⟨3,4⟩ (by decide) (by unfold Timing.Valid; decide)
  ram.restrictGate sourceGate (fun _ _ => ⟨fun _ _ _ => rfl,fun _ _ _ _ _ _ _ _ => rfl⟩)

/-- The phase input is the old register version of this firing. -/
def choose : Spec Address Lookup Bool where
  init := false
  step phase a := (((a.1,if phase then !a.2 else a.2),none),!phase)

def selector := registers choose ⟨0,0⟩ 0 (by decide) (by unfold Timing.Valid; decide)

def producer : Certified (indexSpec.seq choose) :=
  serial index selector ⟨0,3,⟨3,4⟩⟩ (unguarded index selector rfl)
    (by constructor <;> first | decide | unfold Timing.Valid; decide)

def dataSpec := spec (Prod.snd : Address → Bool)

def dataRAM : Certified dataSpec :=
  certify (Prod.snd : Address → Bool) (sameBank Prod.fst)
    ⟨2,2⟩ (by decide) (by unfold Timing.Valid; decide)

def entries (a : Address) : List Address := [(a.1,false),(a.1,true)]

theorem entries_iff (a v : Address) : v ∈ entries a ↔ v.1 = a.1 := by
  rcases v with ⟨b,w⟩
  cases w <;> simp [entries]

def possible (x : Input) : List Lookup :=
  [((x.1.1,false),none),((x.1.1,true),none)]

/-- The index data is mutable. The preserved tag follows from the seed
    and the public restriction on writes, regardless of the word bit. -/
theorem covers (xs : Stream Input) (ok : Legal producer.ann.gate xs) :
    Covered possible xs ((indexSpec.seq choose).run xs) := by
  have writes : ∀ t x q v, xs t = some x → x.2 = some (q,v) → v ∈ entries q := by
    intro t x q v fire upd
    have accepted : (tagged x && true) = true := ok.1 t x fire
    simp [tagged,upd] at accepted
    exact (entries_iff q v).mpr accepted.symm
  intro t b hb
  rw [run_at,state_seq] at hb
  obtain ⟨x,hx,eq⟩ := Option.map_eq_some_iff.mp hb
  refine ⟨x,hx,?_⟩
  let a := (indexSpec.step (indexSpec.state xs t) x).1
  have tag : a.1 = x.1.1 := (entries_iff x.1 a).mp
    (RigidMemory.range id xs entries (fun q => (entries_iff q q).mpr rfl) writes t x hx)
  let phase := choose.state (indexSpec.run xs) t
  change ((a.1,if phase then !a.2 else a.2),none) = b at eq
  rw [← eq,tag]
  cases (if phase then !a.2 else a.2) <;> simp [possible]

def layout : Layout := ⟨0,3,⟨5,5⟩⟩

def pipeline : Certified ((indexSpec.seq choose).seq dataSpec) :=
  serial producer dataRAM layout (predict producer dataRAM possible covers)
    (by constructor <;> first | decide | unfold Timing.Valid; decide)

theorem accept_eq (x : Input) : pipeline.ann.gate.accept x = tagged x := by
  change ((tagged x && true) && true) = tagged x
  simp

theorem block_eq (x y : Input) :
    pipeline.ann.gate.block 1 x y = decide (x.1.1 = y.1.1) := by
  rcases x with ⟨⟨a,i⟩,w⟩
  rcases y with ⟨⟨b,j⟩,v⟩
  cases a <;> cases b <;> rfl

/-- Characterize all accepted histories, including arbitrary updates,
    changed indices and bubbles. Only adjacent bank reuse is excluded. -/
theorem legal_iff (xs : Stream Input) :
    Legal pipeline.ann.gate xs ↔
      (∀ t x, xs t = some x → tagged x = true) ∧
      ∀ t x y, xs t = some x → xs (t+1) = some y → x.1.1 ≠ y.1.1 := by
  constructor
  · intro ok
    refine ⟨fun t x h => (accept_eq x) ▸ ok.1 t x h,?_⟩
    intro t x y hx hy
    have safe := ok.2 _ _ x y (Nat.lt_succ_self t) hx hy (by change t+1-t ≤ 1; omega)
    rw [show t+1-t = 1 by omega,block_eq,decide_eq_false_iff_not] at safe
    exact safe
  · rintro ⟨one,two⟩
    refine ⟨fun t x h => (accept_eq x).trans (one t x h),?_⟩
    intro i j x y lt hx hy bound
    change j-i ≤ 1 at bound
    have next : j = i+1 := by omega
    subst j
    rw [show i+1-i = 1 by omega,block_eq,decide_eq_false_iff_not]
    exact two i x y hx hy

def update (t : Nat) : Input :=
  let b := decide (t%2 = 1)
  ((b,false),some ((b,false),(b,true)))

def wave : Stream Input := fun t => some (update t)

theorem alternating : Legal pipeline.ann.gate wave := by
  rw [legal_iff]
  constructor
  · intro t x h
    cases Option.some.inj h
    simp [tagged,update]
  · intro t x y hx hy
    cases Option.some.inj hx
    cases Option.some.inj hy
    simp only [update,ne_eq,decide_eq_decide]
    omega

theorem every_cycle (n : Nat) :
    ((controller pipeline).run wave n).accepted = true ∧
    ((controller pipeline).run wave (n+5)).done = true ∧
    ((controller pipeline).run wave (n+5)).value =
      ((indexSpec.seq choose).seq dataSpec).run wave n := by
  rw [preserves pipeline wave alternating]
  rw [show pipeline.ann.time = ⟨5,5⟩ by rfl]
  simp only [trace,Delay.due]
  exact ⟨rfl,rfl,True.intro⟩

/-- The deferred call consumes this firing's final result before the
    producer completes. Both children finish by parent publication. -/
theorem early_call (n : Nat) :
    let actual := (reach producer 0 3).run wave
    actual (n+3) = (indexSpec.seq choose).run wave n ∧
    (dataRAM.hw.machine.run actual (n+3)).accepted = true ∧
    (producer.hw.machine.run wave (n+4)).done = true ∧
    (dataRAM.hw.machine.run actual (n+5)).done = true := by
  have ok : Legal (producer.ann.gate.meet (dataRAM.ann.gate.predict possible)) wave := alternating
  have left := ((legal_meet _ _ _).mp ok).1
  have first := (invoked producer wave left).2.2 (n+4)
  have done : (producer.hw.machine.run wave (n+4)).done = true := by
    rw [first.2,show producer.ann.time.publish = 4 by rfl,Delay.due]
    rfl
  have proof := downstream producer dataRAM layout (predict producer dataRAM possible covers)
    (by constructor <;> first | decide | unfold Timing.Valid; decide) wave ok n (update n) rfl
  exact ⟨proof.1,proof.2.1,done,proof.2.2.1⟩

/-- No phase change between the two visits to bank zero. The first
    write changes the second memory's selected word on the next visit. -/
theorem mutation_visible :
    ((controller pipeline).run wave 5).value = some false ∧
    ((controller pipeline).run wave 7).value = some true := by
  exact ⟨(every_cycle 0).2.2.trans (by rfl),(every_cycle 2).2.2.trans (by rfl)⟩

theorem adjacent_refused :
    let offers := fun _ : Nat => some (update 0)
    ((controller pipeline).run offers 0).accepted = true ∧
    ((controller pipeline).run offers 1).accepted = false := by
  intro offers
  rw [(execute pipeline offers).2.2]
  exact ⟨rfl,rfl⟩

end Multicycle.ValueFlow.Composition.TwoMemories
#audit_multicycle
