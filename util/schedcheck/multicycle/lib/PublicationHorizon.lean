import HorizonInventory

/-! Inverting a row table with unknown publication clocks. Beyond the
event horizon, only the publication comparison can still vary. Check
the first lag on each side as well as both limiting masks. -/
namespace Multicycle.Annotations.Horizon
variable {M D : Type} {B L : Nat} {rs : List (Line M)}

def endpoints (rows : List (Line M)) : Nat :=
  rows.foldr (fun r n => max (r.lag.lo.getD 0).natAbs (max (r.lag.hi.getD 0).natAbs n)) 0

theorem endpoints_fit (h : endpoints rs ≤ L) : rs.all (Line.fits L) = true := by
  induction rs with
  | nil => rfl
  | cons r rs ih =>
    rcases r with ⟨x,y,⟨lo,hi⟩,ks⟩
    simp only [endpoints,List.foldr_cons,Nat.max_le] at h
    rw [List.all_cons,ih h.2.2,Bool.and_true]
    cases lo <;> cases hi <;> simp [Line.fits,Option.all] at h ⊢ <;> omega

namespace Pattern
variable {f : Pattern M D}

/-- The physical comparisons can already use the tail bins. Keep
the actual publication bit, since its clocks need not be bounded. -/
private theorem physical_bin (bound : ∀ x, ∀ i ∈ f.sites x, (f.time x i).cycle ≤ B)
    (x y : M) (n : Int) (p : Position) :
    f.test x y (.lag n) p = f.testWith x y (bin B n) p (f.cutOrder x y (.lag n) p) := by
  have same {a b : Offset} (ha : a.cycle ≤ B) (hb : b.cycle ≤ B) (d : Int) :
      leAt a b (bin B d) = leAt a b (.lag d) := by
    simpa [leAt] using leAt_eq ha hb 0 d
  rw [Bool.eq_iff_iff,test_eq]
  simp only [testWith,List.all_eq_true]
  refine forall_congr' fun i => forall_congr' fun hi =>
    forall_congr' fun j => forall_congr' fun hj => ?_
  have fwd := same (bound x i hi) (bound y j hj) n
  have rev := same (bound y j hj) (bound x i hi) (-n)
  cases p <;> simp only [permitsWith,flip_bin,fwd,rev] <;> rfl

private def boundary (B : Nat) (d : Int) : Int :=
  if d < -(B : Int) then -(B : Int)-1 else (B : Int)+1

/-- A single comparison is monotone in the lag. Outside the window
its answer is either the first answer beyond the edge or the limit. -/
private theorem between (x y : M) (p : Position) (B : Nat) (d : Int) :
    f.cutOrder x y (.lag d) p = f.cutOrder x y (bin B d) p ∨
    f.cutOrder x y (.lag d) p = f.cutOrder x y (.lag (boundary B d)) p := by
  have le (i j : Offset) (a b : Int) :
      i.atTime a ≤ j.atTime b ↔ a + i.cycle < b + j.cycle ∨
        (a + i.cycle = b + j.cycle ∧ i.phase ≤ j.phase) := Iff.rfl
  have eq (P Q : Prop) [Decidable P] [Decidable Q] :
      decide P = decide Q ↔ (P ↔ Q) := by rw [Bool.eq_iff_iff]; simp
  unfold bin boundary
  split
  · cases p <;> simp only [cutOrder,leAt,Bin.flip,eq,
      decide_eq_true_eq,decide_eq_false_iff_not,le,true_or] <;> omega
  split
  · cases p <;> simp only [cutOrder,leAt,Bin.flip,eq,
      decide_eq_true_eq,decide_eq_false_iff_not,le,true_or] <;> omega
  exact .inl rfl

variable [DecidableEq M] {names : List M}

/-- Matching the signed window through B+1 and the two tails gives
all masks, independently of the sizes of the publication clocks. -/
theorem check_unbounded (bound : ∀ x, ∀ i ∈ f.sites x, (f.time x i).cycle ≤ B)
    (ends : endpoints rs ≤ B) (ok : f.check names (B+1) rs = true)
    {x y : M} (hx : x ∈ names) (hy : y ∈ names) (b : Bin) :
    inspect rs x y b = f.mask x y b := by
  simp only [check,Bool.and_eq_true,List.all_eq_true,decide_eq_true_eq] at ok
  have checked := ok.2 x hx y hy
  cases b with
  | early => exact checked _ List.mem_cons_self
  | late => exact checked _ (by simp [window])
  | lag d =>
    by_cases mem : Bin.lag d ∈ window (B+1)
    · exact checked _ mem
    have side : bin B (boundary B d) = bin B d := by
      rw [lag_mem_iff] at mem
      unfold boundary bin
      grind
    have within : Bin.lag (boundary B d) ∈ window (B+1) := by
      rw [lag_mem_iff]; unfold boundary; split <;> omega
    have tail : bin B d ∈ window (B+1) := by
      rw [lag_mem_iff] at mem
      unfold bin
      split
      · exact List.mem_cons_self
      split
      · simp [window]
      omega
    have far := checked _ tail
    have near := checked _ within
    rw [← inspect_bin (endpoints_fit ends),side] at near
    rw [← inspect_bin (endpoints_fit ends)]
    have bit (p : Position) :
        (inspect rs x y (bin B d)).permits p = f.test x y (.lag d) p := by
      rw [physical_bin bound]
      rcases between (f := f) x y p B d with a | a
      · rw [a,far,mask_permits,test_eq]
      rw [a,near,mask_permits,physical_bin bound,side]
    have ext (a c : Mask) (h : ∀ p, a.permits p = c.permits p) : a = c := by
      have hj := h .joint
      have hf := h .forward
      have hr := h .reverse
      cases a; cases c; simp [Mask.permits] at hj hf hr; grind
    exact ext _ _ fun p => (bit p).trans (mask_permits _ _ _ _ _).symm

end Pattern
end Multicycle.Annotations.Horizon
#audit_multicycle
