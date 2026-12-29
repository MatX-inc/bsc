import HorizonRows

/-! Connect the finite horizon to ordinary occurrence inventories.
One witness of each ordered method pair and each signed lag in the
window suffices. Both tails are derived from the pattern. -/

namespace Multicycle.Annotations.Horizon
variable {M D H G E K V : Type} {L : Nat}

private theorem inside {d : Int} (lo : -(L : Int) ≤ d) (hi : d ≤ L) :
    bin L d = .lag d := by
  unfold bin
  split
  · omega
  split
  · omega
  rfl

theorem lag_mem_iff {d : Int} :
    Bin.lag d ∈ window L ↔ -(L : Int) ≤ d ∧ d ≤ L := by
  constructor
  · intro mem
    obtain ⟨i,hi,eq⟩ : ∃ i : Nat, i < 2*L+1 ∧ (i:Int)-L = d := by simpa [window] using mem
    omega
  · rintro ⟨lo,hi⟩
    simpa only [inside lo hi] using bin_mem L d

def Complete (s : Sample H M G) (ids : List H) (L : Nat) : Prop :=
  ∀ x y d, -(L : Int) ≤ d → d ≤ L → ∃ a ∈ ids, ∃ b ∈ ids,
    a ≠ b ∧ MethodRows.key s a b = (x,y,d)

/-- One extra occurrence at zero witnesses the self-pair at lag zero,
even when L is zero. Swapping the two occurrences covers negative lags. -/
def probes (names : List M) (L : Nat) : List (M × Option Nat) :=
  names.flatMap fun x => (x,none) :: (List.range (L+1)).map (fun n => (x,some n))

variable [DecidableEq M]

def probeSample (names : List M) (L : Nat) : Sample (M × Option Nat) M G where
  live h := decide (h ∈ probes names L)
  method := Prod.fst
  accept h := ⟨h.2.getD 0,0⟩
  observe _ _ _ := false

theorem probes_complete {names : List M} (full : ∀ x, x ∈ names) (L : Nat) :
    Complete (probeSample (G := G) names L) (probes names L) L := by
  have zero (x : M) : (x,none) ∈ probes names L :=
    List.mem_flatMap.mpr ⟨x,full x,List.mem_cons_self⟩
  have atLag (x : M) (n : Nat) (hn : n ≤ L) : (x,some n) ∈ probes names L :=
    List.mem_flatMap.mpr ⟨x,full x,List.mem_cons_of_mem _
      (List.mem_map.mpr ⟨n,List.mem_range.mpr (Nat.lt_succ_of_le hn),rfl⟩)⟩
  intro x y d lo hi
  by_cases sign : 0 ≤ d
  · exact ⟨_,zero x,_,atLag y d.toNat (by omega),by simp,
      by simp [MethodRows.key,probeSample,Calendar.lag]; omega⟩
  · exact ⟨_,atLag x (-d).toNat (by omega),_,zero y,by simp,
      by simp [MethodRows.key,probeSample,Calendar.lag]; omega⟩

/-- Read an ordinary method table on a fresh pair with a given key. -/
private def query (x y : M) (d : Int) : Sample Bool M G where
  live _ := true
  method h := if h then y else x
  accept h := ⟨if h then d.toNat else (-d).toNat,0⟩
  observe _ _ _ := false

omit [DecidableEq M] in
private theorem query_key (x y : M) (d : Int) :
    MethodRows.key (query (G := G) x y d) false true = (x,y,d) := by
  simp [MethodRows.key,query,Calendar.lag]
  omega

namespace Pattern
variable (f : Pattern M D)

/-- The interior comes entirely from the supplied ordinary rows.
The two tails use no occurrence outside the sampled horizon. -/
def extend (rs : List (Interaction M G)) (x y : M) : Bin → Mask
  | .lag d => pairMask (query x y d) rs false true
  | .early => f.mask x y .early
  | .late => f.mask x y .late

def fromInventory (names : List M) (L : Nat) (rs : List (Interaction M G)) : List (Line M) :=
  names.flatMap fun x => names.flatMap fun y => (window L).map fun d =>
    ⟨x,y,d.span L,(f.extend rs x y d).spell⟩

variable {f} [DecidableEq H] {m : FootprintModel H M G E K V CutTime}
  {event : H → D → E} {ids : List H}

private theorem mask_eq {l r : Mask} (same : ∀ p, l.permits p = false ↔ r.permits p = false) :
    l = r := by
  have eq (p) : l.permits p = r.permits p := by
    have := same p
    cases h : l.permits p <;> cases k : r.permits p <;> simp_all
  exact congr (congr (congrArg Mask.mk (eq .joint)) (eq .forward)) (eq .reverse)

theorem extend_exact (bound : f.Bounded L) (real : f.Describes m event)
    (live : ∀ a ∈ ids, m.sample.live a = true) (complete : Complete m.sample ids L)
    (x y : M) (b : Bin) (mem : b ∈ window L) :
    f.extend (MethodRows.canonical m ids) x y b = f.mask x y b := by
  cases b with
  | early | late => rfl
  | lag d =>
    obtain ⟨lo,hi⟩ := lag_mem_iff.mp mem
    have within := inside lo hi
    apply mask_eq
    intro p
    have witness (a : H) (ha : a ∈ ids) (b : H) (hb : b ∈ ids) (ne : a ≠ b)
        (key : MethodRows.key m.sample a b = (x,y,d)) :
        ¬ m.Supports a b p ↔ (f.mask x y (.lag d)).permits p = false := by
      obtain ⟨rfl,rfl,rfl⟩ := Prod.mk.inj key |>.imp_right Prod.mk.inj
      rw [← horizon bound real (live a ha) (live b hb) ne p,within,Bool.not_eq_true]
    change Forbids (query x y d) (MethodRows.canonical m ids) false true p ↔ _
    rw [MethodRows.canonical_at ids m _ (by decide) rfl rfl,query_key]
    constructor
    · rintro ⟨a,ha,b,hb,ne,key,bad⟩
      exact (witness a ha b hb ne key).mp bad
    · intro bad
      obtain ⟨a,ha,b,hb,ne,key⟩ := complete x y d lo hi
      exact ⟨a,ha,b,hb,ne,key,(witness a ha b hb ne key).mpr bad⟩

/-- A complete finite occurrence inventory recovers the entire row
table, even if the target traffic has different identities and ranks. -/
theorem fromInventory_eq (bound : f.Bounded L) (real : f.Describes m event)
    (live : ∀ a ∈ ids, m.sample.live a = true) (complete : Complete m.sample ids L)
    (names : List M) :
    f.fromInventory names L (MethodRows.canonical m ids) = f.inventory names L := by
  unfold fromInventory inventory
  congr 1
  funext x
  congr 1
  funext y
  apply List.map_congr_left
  intro b mem
  rw [extend_exact bound real live complete x y b mem]

end Pattern
end Multicycle.Annotations.Horizon
#audit_multicycle
