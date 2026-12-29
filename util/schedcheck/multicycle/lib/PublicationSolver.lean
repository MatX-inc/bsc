import PublicationTiming
import ClockBounds

/-! Compile order requests into signed separations between publication
cycles. Resolve them by propagation, then recheck every original request.
This last check rejects impossible constants and inconsistent cycles. -/
namespace Multicycle.Annotations.TimingInference.Placement
open ClockSearch Horizon
variable {M D : Type} (f : Placement M D) (r : Requirements M)

/-- If x must publish no later than y at lag d, the cycle of y is
at least x - d, plus one when the phases would break a tie the wrong
way. Negating the comparison swaps the endpoints and the tie rule. -/
private def comparison (x y : M) (d : Int) (yes : Bool) : Edge M :=
  if yes then ⟨x,y,(if f.phase y < f.phase x then 1 else 0) - d⟩
  else ⟨y,x,d + (if f.phase x ≤ f.phase y then 1 else 0)⟩

private theorem comparison_iff (p : M → Nat) (x y : M) (d : Int) (yes : Bool) :
    Edge.Holds p (f.comparison x y d yes) ↔
      leAt ((f.pattern p).publish x) ((f.pattern p).publish y) (.lag d) = yes := by
  have le (a b c e : Int) :
      (⟨a,b⟩ : CutTime) ≤ ⟨c,e⟩ ↔ a < c ∨ (a = c ∧ b ≤ e) := Iff.rfl
  cases yes <;> simp [Edge.Holds,comparison,pattern,leAt,Offset.atTime,le] <;> split <;> omega

/-- An order bit may already be fixed by the accesses, e.g. a
collision or no interference. Only a varying bit imposes an edge. -/
private def constrain (x y : M) (d : Int) (eval : Bool → Bool) (want : Bool) : List (Edge M) :=
  if eval true == eval false then [] else [f.comparison x y d (eval true == want)]

private theorem constrain_iff (p q : M → Nat) (x y : M) (d : Int) (eval : Bool → Bool)
    (want : Bool)
    (ok : eval (leAt ((f.pattern q).publish x) ((f.pattern q).publish y) (.lag d)) = want) :
    (∀ e ∈ f.constrain x y d eval want, Edge.Holds p e) ↔
      eval (leAt ((f.pattern p).publish x) ((f.pattern p).publish y) (.lag d)) = want := by
  unfold constrain
  split
  next eq =>
    have fixed (a b : Bool) : eval a = eval b := by
      cases a <;> cases b <;> simp_all
    exact iff_of_true (by simp) ((fixed _ _).trans ok)
  next ne =>
    simp only [List.forall_mem_singleton,comparison_iff]
    cases leAt ((f.pattern p).publish x) ((f.pattern p).publish y) (.lag d) <;>
      cases want <;> cases a : eval false <;> cases b : eval true <;> simp_all

private def bitEdges (x y : M) (b : Bin) (pos : Position) (want : Bool) : List (Edge M) :=
  let eval := (f.pattern fun _ => 0).testWith x y b pos
  match b, pos with
  | .lag d, .forward => f.constrain x y d eval want
  | .lag d, .reverse => f.constrain y x (-d) eval want
  | _, _ => []

/-- Given any satisfying q, the edges exactly characterize the other
solutions. Constant bits agree automatically under this premise. -/
private theorem bit_iff (p q : M → Nat) (x y : M) (b : Bin) (pos : Position) (want : Bool)
    (ok : (f.pattern q).test x y b pos = want) :
    (∀ e ∈ f.bitEdges x y b pos want, Edge.Holds p e) ↔
      (f.pattern p).test x y b pos = want := by
  cases b <;> cases pos <;> first
    | exact iff_of_true (by simp [bitEdges]) ok
    | exact f.constrain_iff p q x y _ ((f.pattern q).testWith x y _ _) want ok
    | exact f.constrain_iff p q y x _ ((f.pattern q).testWith x y _ _) want ok

private def maskEdges (x y : M) (b : Bin) (a : Mask) :=
  f.bitEdges x y b .forward a.forward ++ f.bitEdges x y b .reverse a.reverse

private theorem mask_iff (p q : M → Nat) (x y : M) (b : Bin) (a : Mask)
    (ok : a = (f.pattern q).mask x y b) :
    (∀ e ∈ f.maskEdges x y b a, Edge.Holds p e) ↔ a = (f.pattern p).mask x y b := by
  subst a
  simp only [maskEdges,List.forall_mem_append,Pattern.mask,Mask.mk.injEq]
  rw [f.bit_iff p q x y b .forward _ rfl,f.bit_iff p q x y b .reverse _ rfl]
  have same : (f.pattern q).test x y b .joint = (f.pattern p).test x y b .joint := rfl
  grind

variable [DecidableEq M]

def edges : List (Edge M) :=
  let requested := r.requests.flatMap fun t => f.bitEdges t.lhs t.rhs (.lag t.lag) t.position t.allow
  requested ++ match r.exactRows with
    | none => []
    | some rs => f.names.flatMap fun x => f.names.flatMap fun y =>
        (window (f.horizon rs)).flatMap fun b => f.maskEdges x y b (inspect rs x y b)

private theorem edges_iff (p : M → Nat) {q : M → Nat} (ok : f.Fits r q) :
    (∀ e ∈ f.edges r, Edge.Holds p e) ↔
      (∀ t ∈ r.requests, f.answers p t = true) ∧
      ∀ rs, r.exactRows = some rs → (f.pattern p).check f.names (f.horizon rs) rs = true := by
  unfold edges
  rw [List.forall_mem_append]
  apply and_congr
  · simp only [List.forall_mem_flatMap,answers,beq_iff_eq]
    exact forall_congr' fun t => forall_congr' fun h =>
      f.bit_iff p q _ _ _ _ _ (beq_iff_eq.mp (ok.2.2.1 t h))
  · cases table : r.exactRows with
    | none => simp
    | some rs =>
      have checked := ok.2.2.2 rs table
      simp only [Pattern.check,Bool.and_eq_true] at checked
      simp only [List.forall_mem_flatMap,Option.some.injEq,forall_eq',Pattern.check,Bool.and_eq_true,
        and_iff_right checked.1]
      simp only [List.all_eq_true,decide_eq_true_eq]
      exact forall_congr' fun x => forall_congr' fun _ =>
        forall_congr' fun y => forall_congr' fun _ => forall_congr' fun b => forall_congr' fun _ =>
          f.mask_iff p q _ _ _ _ (f.all_masks r ok table x y b)

def lower (x : M) := (f.bounds r x).lo

def propagated := Edge.propagate f.names (f.edges r) (f.lower r)

theorem minimum {q : M → Nat} (ok : f.Fits r q) :
    f.Fits r (f.propagated r) ∧ ∀ x, f.propagated r x ≤ q x := by
  have good := (f.edges_iff r q ok).mpr ok.2.2
  obtain ⟨valid,range⟩ := Edge.least f.names (f.edges r) (f.lower r) f.full good
    (fun x => (ok.2.1 x).1)
  refine ⟨⟨ok.1,?_,(f.edges_iff r _ ok).mp valid⟩,fun x => (range x).2⟩
  intro x
  refine ⟨(range x).1,?_⟩
  have upper := (ok.2.1 x).2
  have le : f.propagated r x ≤ q x := (range x).2
  cases h : (f.bounds r x).hi <;> simp [h] at upper ⊢ <;> omega

/-- The pointwise minimum of two valid publication vectors is also
valid. No independence between the methods is assumed. -/
theorem meet_fits {p q : M → Nat} (hp : f.Fits r p) (hq : f.Fits r q) :
    f.Fits r (fun x => min (p x) (q x)) := by
  refine ⟨hp.1,?_,(f.edges_iff r _ hp).mp ?_⟩
  · intro x
    dsimp only
    rcases Nat.le_total (p x) (q x) with le | le
    · rw [Nat.min_eq_left le]; exact hp.2.1 x
    · rw [Nat.min_eq_right le]; exact hq.2.1 x
  · intro e he
    have a := (f.edges_iff r p hp).mpr hp.2.2 e he
    have b := (f.edges_iff r q hp).mpr hq.2.2 e he
    simp only [Edge.Holds] at a b ⊢
    omega

omit [DecidableEq M] in
/-- Every order bit depends on publication differences only, including
unrequested positions and lags outside the generated finite window. -/
theorem delay_mask (p : M → Nat) (n : Nat) (x y : M) (b : Bin) :
    (f.pattern (fun i => p i + n)).mask x y b = (f.pattern p).mask x y b := by
  have same (a c : M) (d : Bin) :
      leAt ((f.pattern (fun i => p i + n)).publish a)
        ((f.pattern (fun i => p i + n)).publish c) d =
      leAt ((f.pattern p).publish a) ((f.pattern p).publish c) d := by
    cases d with
    | early | late => rfl
    | lag t =>
      rw [Bool.eq_iff_iff,← comparison_iff,← comparison_iff]
      simp only [Edge.Holds]
      omega
  simp only [Pattern.mask,Pattern.test_eq,Pattern.cutOrder,same]
  rfl

/-- Rows and traffic alone cannot identify absolute publication
times. With no upper deadlines a common delay preserves every
constraint, even when some relative times are forced. -/
theorem delay_fits {p : M → Nat} (ok : f.Fits r p)
    (free : ∀ x, (r.publish x).hi = none) (delay : Nat) :
    f.Fits r (fun x => p x + delay) := by
  refine ⟨ok.1,?_,(f.edges_iff r _ ok).mp ?_⟩
  · intro x
    have lo := (ok.2.1 x).1
    have hi : (f.bounds r x).hi = none := free x
    simp only [Window.Contains,hi,Option.getD_none]
    omega
  · intro e he
    have base := (f.edges_iff r p ok).mpr ok.2.2 e he
    simp only [Edge.Holds] at base ⊢
    omega

/-- Comparing two calls of the same method cancels the publication
offset. Reject an incompatible initiation interval before building
the cross-method edges. Also reject already missed deadlines. -/
def possible : Bool :=
  (f.names.all fun x => let w := f.bounds r x; decide (w.lo ≤ w.hi.getD w.lo)) &&
  r.exactRows.all fun rs => f.names.all fun x => (window (f.horizon rs)).all fun b =>
    decide (inspect rs x x b = (f.pattern (f.lower r)).mask x x b)

omit [DecidableEq M] in
theorem self_mask (p q : M → Nat) (x : M) (b : Bin) :
    (f.pattern p).mask x x b = (f.pattern q).mask x x b := by
  have same (d : Bin) :
      leAt ((f.pattern p).publish x) ((f.pattern p).publish x) d =
      leAt ((f.pattern q).publish x) ((f.pattern q).publish x) d := by
    cases d with
    | early | late => rfl
    | lag n =>
      rw [leAt,leAt,Bool.eq_iff_iff,decide_eq_true_eq,decide_eq_true_eq]
      change (0 + (p x : Int) < n + p x ∨ (0 + (p x : Int) = n + p x ∧ f.phase x ≤ f.phase x)) ↔
        (0 + (q x : Int) < n + q x ∨ (0 + (q x : Int) = n + q x ∧ f.phase x ≤ f.phase x))
      omega
  simp only [Pattern.mask,Pattern.test_eq,Pattern.cutOrder,same]
  rfl

theorem possible_of_fits {q : M → Nat} (ok : f.Fits r q) : f.possible r = true := by
  rw [possible,Bool.and_eq_true]
  constructor
  · apply List.all_eq_true.mpr
    intro x _
    have mem := ok.2.1 x
    unfold Window.Contains at mem
    cases h : (f.bounds r x).hi <;> simp [h] at mem ⊢ <;> omega
  · cases eq : r.exactRows with
    | none => rfl
    | some rs =>
      simp only [Option.all,List.all_eq_true,decide_eq_true_eq]
      exact fun x _ b _ => (f.all_masks r ok eq x x b).trans (f.self_mask _ _ _ _)

/-- A common fast path is to publish each operation at its individual
lower bound. When a cross-method requirement rules that out, propagate
the difference constraints. Check the result against the original input. -/
def earliest : Option (M → Nat) :=
  let low := f.lower r
  if f.accepts r low then some low else if f.possible r then
    let p := f.propagated r
    if f.accepts r p then some p else none
  else none

theorem earliest_iff (p : M → Nat) :
    f.earliest r = some p ↔ f.Fits r p ∧ ∀ q, f.Fits r q → ∀ x, p x ≤ q x := by
  have unique (a : M → Nat) (ok : f.Fits r a) (low : ∀ q, f.Fits r q → ∀ x, a x ≤ q x) :
      some a = some p ↔ f.Fits r p ∧ ∀ q, f.Fits r q → ∀ x, p x ≤ q x := by
    constructor
    · rintro eq; cases Option.some.inj eq; exact ⟨ok,low⟩
    · rintro ⟨hp,least⟩
      exact congrArg some (funext fun x => Nat.le_antisymm (low _ hp x) (least _ ok x))
  simp only [earliest]
  split
  next ok => exact unique _ ((f.accepts_iff r _).mp ok) fun _ h x => (h.2.1 x).1
  split
  case isFalse no => exact iff_of_false (by simp) (fun h => no (f.possible_of_fits r h.1))
  split
  next ok => exact unique _ ((f.accepts_iff r _).mp ok) fun _ h => (f.minimum r h).2
  next no =>
    exact iff_of_false (by simp) (fun h => no ((f.accepts_iff r _).mpr (f.minimum r h.1).1))

/-- In the absence of external observations and deadlines each cut
can be derived from its own events, including any phase carry. -/
theorem unconstrained (ok : f.Ordered) :
    f.earliest {} = some (f.lower {}) := by
  rw [earliest_iff]
  refine ⟨⟨ok,fun x => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp,by simp⟩,
    fun _ h x => (h.2.1 x).1⟩

theorem impossible_iff : f.earliest r = none ↔ ¬ ∃ p, f.Fits r p := by
  constructor
  · rintro none ⟨q,ok⟩
    have found := (f.earliest_iff r _).mpr ⟨(f.minimum r ok).1,fun _ h => (f.minimum r h).2⟩
    rw [none] at found
    contradiction
  · intro no
    cases eq : f.earliest r with
    | none => rfl
    | some p => exact False.elim (no ⟨p,((f.earliest_iff r p).mp eq).1⟩)

end Multicycle.Annotations.TimingInference.Placement
#audit_multicycle
