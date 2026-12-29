import MethodRows

/-! A finite inventory for fixed relative event footprints. The
interference test describes distinct occurrences, so call-private
cells may be omitted. Both event and publication offsets are bounded.
No clock, rank or guard may silently change the interference test or
the allowed joint order. -/

namespace Multicycle.Annotations.Horizon
open PrincipalSource (Interferes)

structure Offset where
  cycle : Nat
  phase : Int := 0
  deriving DecidableEq, Repr

def Offset.atTime (o : Offset) (start : Int) : CutTime := ⟨start + o.cycle, o.phase⟩

/-- A site identifier is local to its method. A joint owner may order
a dependent pair chronologically if the supplier allows that direction. -/
structure Pattern (M D : Type) where
  sites : M → List D
  time : M → D → Offset
  publish : M → Offset
  interferes : M → D → M → D → Bool
  allows : M → D → M → D → Bool := fun _ _ _ _ => true

variable {M D H G E K V : Type}

/-- A site's shared cells. Private records can be projected away only
after checking their ownership in the concrete implementation. -/
structure Access (K : Type) where
  reads : List K
  writes : List K
  deriving Repr

namespace Access
variable {T : Type}

structure Describes (a : Access K) (R W : K ⊕ T → Prop) (owner : T → H) (h : H) : Prop where
  reads : ∀ k, R (.inl k) ↔ k ∈ a.reads
  writes : ∀ k, W (.inl k) ↔ k ∈ a.writes
  privateKey : ∀ t, R (.inr t) ∨ W (.inr t) → owner t = h

variable [DecidableEq K]

def hits (a b : Access K) : Bool :=
  a.writes.any fun k => decide (k ∈ b.reads ∨ k ∈ b.writes)

def conflicts (a b : Access K) : Bool := a.hits b || b.hits a

private theorem hits_iff {x y : Access K} {R W R' W' : K ⊕ T → Prop} {owner : T → H}
    {h k : H} (left : x.Describes R W owner h) (right : y.Describes R' W' owner k)
    (ne : h ≠ k) :
    (∃ c, W c ∧ (R' c ∨ W' c)) ↔ x.hits y = true := by
  simp only [hits, List.any_eq_true, decide_eq_true_eq]
  constructor
  · rintro ⟨c,w,r⟩
    cases c with
    | inl i => exact ⟨i, (left.writes i).mp w, r.imp (right.reads i).mp (right.writes i).mp⟩
    | inr t => exact False.elim (ne ((left.privateKey t (.inr w)).symm.trans (right.privateKey t r)))
  · rintro ⟨i,w,r⟩
    exact ⟨.inl i, (left.writes i).mpr w, r.imp (right.reads i).mpr (right.writes i).mpr⟩

theorem conflicts_iff {x y : Access K} {R W : E → K ⊕ T → Prop} {owner : T → H}
    {h k : H} {a b : E} (left : x.Describes (R a) (W a) owner h)
    (right : y.Describes (R b) (W b) owner k) (ne : h ≠ k) :
    Interferes R W a b ↔ x.conflicts y = true := by
  rw [Interferes, conflicts, Bool.or_eq_true, hits_iff left right ne, hits_iff right left ne.symm]

end Access

def Pattern.Bounded (f : Pattern M D) (L : Nat) : Prop :=
  ∀ x, (f.publish x).cycle ≤ L ∧ ∀ i ∈ f.sites x, (f.time x i).cycle ≤ L

/-- Compute a sufficient horizon from the descriptors alone. -/
def Pattern.depth (f : Pattern M D) (names : List M) : Nat :=
  (names.flatMap fun x => (f.publish x).cycle ::
    (f.sites x).map (fun i => (f.time x i).cycle)).foldr max 0

theorem Pattern.bounded_depth {f : Pattern M D} {names : List M} (full : ∀ x, x ∈ names) :
    f.Bounded (f.depth names) := by
  have bound (n : Nat) (ns : List Nat) (mem : n ∈ ns) : n ≤ ns.foldr max 0 := by
    induction ns with
    | nil => cases mem
    | cons i is ih =>
      simp only [List.mem_cons] at mem
      rcases mem with rfl | h
      · exact Nat.le_max_left _ _
      · exact Nat.le_trans (ih h) (Nat.le_max_right _ _)
  intro x
  exact ⟨bound _ _ (List.mem_flatMap.mpr ⟨x,full x,List.mem_cons_self⟩),
    fun i hi => bound _ _ (List.mem_flatMap.mpr
      ⟨x,full x,List.mem_cons_of_mem _ (List.mem_map_of_mem hi)⟩)⟩

/-- The tails are order facts, not extra sampled lags. -/
inductive Bin where
  | early
  | lag (d : Int)
  | late
  deriving DecidableEq, Repr

def bin (L : Nat) (d : Int) :=
  if d < -(L : Int) then Bin.early else if (L : Int) < d then .late else .lag d

def Bin.flip : Bin → Bin
  | .early => .late
  | .late => .early
  | .lag d => .lag (-d)

def window (L : Nat) : List Bin :=
  .early :: ((List.range (2*L+1)).map (fun i : Nat => Bin.lag ((i : Int) - L)) ++ [.late])

theorem bin_mem (L : Nat) (d : Int) : bin L d ∈ window L := by
  unfold bin
  split
  · exact List.mem_cons_self
  split
  · simp [window]
  · simp only [window, List.mem_cons, List.mem_append, List.mem_map, List.mem_range]
    exact .inr (.inl ⟨(d + L).toNat, by omega, by congr 1; omega⟩)

theorem flip_bin (L : Nat) (d : Int) : (bin L d).flip = bin L (-d) := by
  unfold bin
  grind [Bin.flip]

/-- Whether the first event is at or before the second, with the
second acceptance displaced by the signed lag. -/
def leAt (a b : Offset) : Bin → Bool
  | .early => false
  | .late => true
  | .lag d => decide (a.atTime 0 ≤ b.atTime d)

theorem leAt_eq {a b : Offset} {L : Nat} (ha : a.cycle ≤ L) (hb : b.cycle ≤ L)
    (x y : Int) :
    leAt a b (bin L (y-x)) = decide (a.atTime x ≤ b.atTime y) := by
  apply Bool.eq_iff_iff.mpr
  have le (i j : Int) : a.atTime i ≤ b.atTime j ↔
      i + a.cycle < j + b.cycle ∨ (i + a.cycle = j + b.cycle ∧ a.phase ≤ b.phase) := Iff.rfl
  unfold bin
  split
  · simp [leAt, le]; omega
  split <;> simp [leAt, le] <;> omega

theorem leAt_flip {a b : Offset} {L : Nat} (ha : a.cycle ≤ L) (hb : b.cycle ≤ L)
    (x y : Int) :
    leAt b a (bin L (y-x)).flip = decide (b.atTime y ≤ a.atTime x) := by
  rw [flip_bin, show -(y-x) = x-y by omega, leAt_eq hb ha]

namespace Pattern

variable (f : Pattern M D)

/-- Only a strict order compares the publication cuts. -/
def cutOrder (x y : M) (d : Bin) : Position → Bool
  | .forward => leAt (f.publish x) (f.publish y) d
  | .reverse => leAt (f.publish y) (f.publish x) d.flip
  | .joint => true

/-- Evaluate the physical part of the decision with one supplied
publication comparison. A joint order is local to an owner. -/
def permitsWith (x : M) (a : D) (y : M) (b : D) (d : Bin) (cut : Bool) : Position → Bool
  | .forward => !leAt (f.time y b) (f.time x a) d.flip && cut
  | .reverse => !leAt (f.time x a) (f.time y b) d && cut
  | .joint => (f.allows x a y b && !leAt (f.time y b) (f.time x a) d.flip) ||
      (f.allows y b x a && !leAt (f.time x a) (f.time y b) d)

def permits (x : M) (a : D) (y : M) (b : D) (d : Bin) (p : Position) : Bool :=
  f.permitsWith x a y b d (f.cutOrder x y d p) p

def testWith (x y : M) (d : Bin) (p : Position) (cut : Bool) : Bool :=
  (f.sites x).all fun a => (f.sites y).all fun b =>
    if f.interferes x a y b then f.permitsWith x a y b d cut p else true

def test (x y : M) (d : Bin) (p : Position) : Bool :=
  (f.sites x).all fun a => (f.sites y).all fun b =>
    if f.interferes x a y b then f.permits x a y b d p else true

theorem test_eq (x y : M) (d : Bin) (p : Position) :
    f.test x y d p = f.testWith x y d p (f.cutOrder x y d p) := rfl

def mask (x y : M) (d : Bin) : Mask :=
  ⟨f.test x y d .joint, f.test x y d .forward, f.test x y d .reverse⟩

theorem mask_permits (x y : M) (d : Bin) (p : Position) :
    (f.mask x y d).permits p = f.test x y d p := by cases p <;> rfl

/-- Evidence connects sites to the implementation before checking
orders. It contains no claim about support, rows or permitted lags. -/
structure Describes (m : FootprintModel H M G E K V CutTime) (event : H → D → E) : Prop where
  events : ∀ h, m.sample.live h = true →
    m.callEvents h = (f.sites (m.sample.method h)).map (event h)
  time : ∀ h, m.sample.live h = true → ∀ a ∈ f.sites (m.sample.method h),
    m.stamp (event h a) = (f.time (m.sample.method h) a).atTime (m.sample.accept h).cycle
  publish : ∀ h, m.sample.live h = true →
    m.callPublish h = (f.publish (m.sample.method h)).atTime (m.sample.accept h).cycle
  interference : ∀ h k, m.sample.live h = true → m.sample.live k = true → h ≠ k →
    ∀ a ∈ f.sites (m.sample.method h), ∀ b ∈ f.sites (m.sample.method k),
      Interferes m.R m.W (event h a) (event k b) ↔
        f.interferes (m.sample.method h) a (m.sample.method k) b = true
  joint : ∀ h k, m.sample.live h = true → m.sample.live k = true → h ≠ k →
    ∀ a ∈ f.sites (m.sample.method h), ∀ b ∈ f.sites (m.sample.method k),
      Interferes m.R m.W (event h a) (event k b) →
      (m.jointOrder (event h a) (event k b) ↔
        f.allows (m.sample.method h) a (m.sample.method k) b = true ∧
        ¬ m.stamp (event k b) ≤ m.stamp (event h a))

variable {f} {L : Nat} {m : FootprintModel H M G E K V CutTime} {event : H → D → E}

private def respects (m : FootprintModel H M G E K V CutTime) (h k : H) (a b : E) :
    Position → Prop
  | .joint => (m.jointOrder a b ∨ m.jointOrder b a) ∧
      (m.jointOrder a b → ¬ m.stamp b ≤ m.stamp a) ∧
      (m.jointOrder b a → ¬ m.stamp a ≤ m.stamp b)
  | .forward => ¬ m.stamp b ≤ m.stamp a ∧ m.callPublish h ≤ m.callPublish k
  | .reverse => ¬ m.stamp a ≤ m.stamp b ∧ m.callPublish k ≤ m.callPublish h

private theorem support (h k : H) (p : Position) :
    m.Supports h k p ↔ ∀ a ∈ m.callEvents h, ∀ b ∈ m.callEvents k,
      Interferes m.R m.W a b → respects m h k a b p := by cases p <;> rfl

/-- All signed lags reduce to the finite window and its two analytic
tails. In particular equality at either endpoint is checked in full. -/
theorem horizon (bound : f.Bounded L) (real : f.Describes m event) {h k : H}
    (lh : m.sample.live h = true) (lk : m.sample.live k = true) (ne : h ≠ k) (p : Position) :
    (f.mask (m.sample.method h) (m.sample.method k)
      (bin L (Calendar.lag (m.sample.accept h) (m.sample.accept k)).cycle)).permits p = true ↔
    m.Supports h k p := by
  rw [mask_permits, support, real.events h lh, real.events k lk]
  simp only [test, List.all_eq_true, List.forall_mem_map]
  refine forall_congr' fun a => forall_congr' fun ha =>
    forall_congr' fun b => forall_congr' fun hb => ?_
  have hit := real.interference h k lh lk ne a ha b hb
  by_cases dep : Interferes m.R m.W (event h a) (event k b)
  · have joint := real.joint h k lh lk ne a ha b hb dep
    have back := real.joint k h lk lh ne.symm b hb a ha dep.symm
    have ea := (bound _).2 a ha
    have eb := (bound _).2 b hb
    have ph := (bound (m.sample.method h)).1
    have pk := (bound (m.sample.method k)).1
    rw [ite_eq_left (hit.mp dep), imp_iff_right dep]
    cases p <;>
      simp only [permits, permitsWith, cutOrder, respects, Calendar.lag, leAt_eq ea eb, leAt_flip ea eb,
        leAt_eq ph pk, leAt_flip ph pk, joint, back, real.time h lh a ha,
        real.time k lk b hb, real.publish h lh, real.publish k lk, Bool.or_eq_true,
        Bool.and_eq_true, Bool.not_eq_true', decide_eq_false_iff_not, decide_eq_true_eq] <;> grind
  · simp [dep, mt hit.mpr dep]

end Pattern

end Multicycle.Annotations.Horizon
#audit_multicycle
