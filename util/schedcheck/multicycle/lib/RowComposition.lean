import RowAtomicity

/-!
Compositional hierarchy, disjoint-store product, and row retiming algebra
for the row-to-footprint atomicity bridge (`RowAtomicity`).

Main results:
1. **Retiming Offset Law** (`Span.contains_shift`, `Interaction.retime`,
   `retime_matches_iff`): shifting a child row's lag span by `u - v` when
   parent calls invoke the child at cycle offsets `u` and `v` preserves
   row matching identically (`childLag = parentLag + v - u`).
2. **Direct-to-Transitive Row Transport** (`impliesForbid_transport`):
   covering direct child `prior` and `separate` edges automatically transports
   all transitive and interval-based `ImpliesForbid` consequences to the parent.
3. **Disjoint-Store Composition** (`FootprintModel.product`,
   `product_rows_cover_footprints`): two independent suppliers on disjoint
   stores `K₁ ⊕ K₂` compose with automatic chronological trace merging and
   zero cross-child rows.
4. **Hierarchical enclosure** (`enclose_rows_cover_footprints` and
   `encloseTwoChildren_rows_cover_footprints`) lifts child coverage to
   the parent. The structural proof relates interfering events. The
   scheduling obligations use public rows and publication times.
-/
namespace Multicycle.Annotations
open ProtectedCut (Store Step Local Agree)
open PrincipalSource (Interferes)
open Grouping (Rel Path Weak)

section RetimingAlgebra

/-- Rename observation guard keys across module boundaries. -/
def mapGuard {G₁ G₂ : Type} (f : G₁ → G₂) :
    CalendarSyntax.Guard G₁ → CalendarSyntax.Guard G₂
  | .always => .always
  | .signal k => .signal (f k)
  | .neg g => .neg (mapGuard f g)
  | .both g h => .both (mapGuard f g) (mapGuard f h)

theorem mapGuard_eval {G₁ G₂ : Type} (f : G₁ → G₂)
    (v : G₂ → Bool) (g : CalendarSyntax.Guard G₁) :
    (mapGuard f g).eval v = g.eval (fun k => v (f k)) := by
  induction g with
  | always => rfl
  | signal k => rfl
  | neg g ih => simp [mapGuard, CalendarSyntax.Guard.eval, ih]
  | both g h ihg ihh => simp [mapGuard, CalendarSyntax.Guard.eval, ihg, ihh]

/-- Shift a lag span by signed offset `δ`: a child lag `k` reached at
    parent offsets `u` (lhs) and `v` (rhs) becomes parent lag `k + u - v`,
    i.e., `Span.shift (u - v)`. -/
def Span.shift (δ : Int) (s : Span) : Span :=
  ⟨s.lo.map (· + δ), s.hi.map (· + δ)⟩

theorem Span.contains_shift (δ : Int) (s : Span) (d : Int) :
    (s.shift δ).contains d = s.contains (d - δ) := by
  rcases s with ⟨lo, hi⟩
  cases lo with
  | none =>
    cases hi with
    | none => rfl
    | some b =>
      simp only [Span.shift, Span.contains, Option.map_none, Option.map_some, Option.all_none,
        Option.all_some, Bool.true_and]
      exact decide_eq_decide.mpr (by omega)
  | some a =>
    cases hi with
    | none =>
      simp only [Span.shift, Span.contains, Option.map_none, Option.map_some, Option.all_none,
        Option.all_some, Bool.and_true]
      exact decide_eq_decide.mpr (by omega)
    | some b =>
      simp only [Span.shift, Span.contains, Option.map_some, Option.all_some]
      congr 1
      · exact decide_eq_decide.mpr (by omega)
      · exact decide_eq_decide.mpr (by omega)

/-- Retime and translate a child interaction row to parent methods, shifted
    lag span, and parent observation guards. -/
def Interaction.retime {M₁ M₂ G₁ G₂ : Type} (lhs rhs : List M₂) (δ : Int)
    (gMap : G₁ → G₂) (r : Interaction M₁ G₁) : Interaction M₂ G₂ where
  lhs := lhs
  rhs := rhs
  restrictions := r.restrictions
  lag := r.lag.shift δ
  phaseLag := r.phaseLag
  guard := mapGuard gMap r.guard

/-- **Exact Retiming Offset Law.**
    If parent call `ha` reaches child call `ca` at cycle offset `u` and parent
    call `hb` reaches child call `cb` at cycle offset `v` (preserving rank and
    guard observations), then shifting the child row's lag by `u - v` matches
    `(ha, hb)` if and only if the child row matches `(ca, cb)`. -/
theorem retime_matches_iff {HP HC MP MC GP GC : Type}
    [DecidableEq MP] [DecidableEq HP] [DecidableEq MC] [DecidableEq HC]
    (ps : Sample HP MP GP) (cs : Sample HC MC GC)
    (r : Interaction MC GC) (lhs rhs : List MP) (gMap : GC → GP)
    (u v : Int) {ha hb : HP} {ca cb : HC}
    (hNe : ha ≠ hb ↔ ca ≠ cb)
    (hLiveA : ps.live ha = cs.live ca)
    (hLiveB : ps.live hb = cs.live cb)
    (hMemA : ps.method ha ∈ lhs ↔ cs.method ca ∈ r.lhs)
    (hMemB : ps.method hb ∈ rhs ↔ cs.method cb ∈ r.rhs)
    (hCycA : ((cs.accept ca).cycle : Int) = ((ps.accept ha).cycle : Int) + u)
    (hCycB : ((cs.accept cb).cycle : Int) = ((ps.accept hb).cycle : Int) + v)
    (hRankA : (cs.accept ca).rank = (ps.accept ha).rank)
    (hRankB : (cs.accept cb).rank = (ps.accept hb).rank)
    (hObs : ∀ g, ps.observe ha hb (gMap g) = cs.observe ca cb g) :
    (r.retime lhs rhs (u - v) gMap).matches ps ha hb = r.matches cs ca cb := by
  unfold Interaction.matches Interaction.retime
  simp only [Calendar.lag, hRankA, hRankB, mapGuard_eval, hObs, Span.contains_shift]
  have hLag : (((ps.accept hb).cycle : Int) - ((ps.accept ha).cycle : Int)) - (u - v) =
      ((cs.accept cb).cycle : Int) - ((cs.accept ca).cycle : Int) := by
    omega
  rw [hLag, hLiveA, hLiveB, decide_eq_decide.mpr hNe,
      decide_eq_decide.mpr hMemA, decide_eq_decide.mpr hMemB]

/-- **Direct-to-Transitive Row Transport.**
    If every cross-parent direct child `prior` edge maps to a parent `prior`
    path and every child `separate` edge maps to a parent `separate` edge,
    then every `ImpliesForbid` consequence (direct, transitive, or interval)
    between child calls in distinct parent calls transports to the parent. -/
theorem impliesForbid_transport {HP HC MP MC GP GC : Type}
    [DecidableEq MP] [DecidableEq HP] [DecidableEq MC] [DecidableEq HC]
    (ps : Sample HP MP GP) (parentRows : List (Interaction MP GP))
    (cs : Sample HC MC GC) (childRows : List (Interaction MC GC))
    (callOf : HC → HP)
    (hPrior : ∀ x y, (lower cs childRows).prior x y →
      callOf x ≠ callOf y → Path (lower ps parentRows).prior (callOf x) (callOf y))
    (hSep : ∀ x y, (lower cs childRows).separate x y →
      (lower ps parentRows).separate (callOf x) (callOf y))
    {ca cb : HC} (neParent : callOf ca ≠ callOf cb) {p : Position}
    (forb : ImpliesForbid cs childRows ca cb p) :
    ImpliesForbid ps parentRows (callOf ca) (callOf cb) p := by
  have liftPath : ∀ {x y}, Path (lower cs childRows).prior x y →
      Weak (lower ps parentRows).prior (callOf x) (callOf y) := by
    intro x y path
    induction path with
    | @one y' e =>
      by_cases eq : callOf x = callOf y'
      · exact .inl eq
      · exact .inr (hPrior x y' e eq)
    | @snoc mid y' _ e ih =>
      by_cases eq : callOf mid = callOf y'
      · exact eq ▸ ih
      · exact ih.join (.inr (hPrior mid y' e eq))
  have liftWeak : ∀ {x y}, Weak (lower cs childRows).prior x y →
      Weak (lower ps parentRows).prior (callOf x) (callOf y) := by
    intro x y w
    exact w.elim (fun e => .inl (congrArg callOf e)) liftPath
  cases p with
  | forward => exact (liftPath forb).resolve_left (Ne.symm neParent)
  | reverse => exact (liftPath forb).resolve_left neParent
  | joint =>
    obtain ⟨x, y, hx, hy, sep⟩ := forb
    exact ⟨callOf x, callOf y,
      ⟨hx.1.imp liftWeak liftWeak, hx.2.imp liftWeak liftWeak⟩,
      ⟨hy.1.imp liftWeak liftWeak, hy.2.imp liftWeak liftWeak⟩,
      hSep x y sep⟩

end RetimingAlgebra

section DisjointProduct

variable {H₁ H₂ M₁ M₂ G₁ G₂ E₁ E₂ K₁ K₂ V T : Type}

/-- Lift a left-child interaction row into a sum alphabet `(M₁ ⊕ M₂, G₁ ⊕ G₂)`. -/
def Interaction.mapL (r : Interaction M₁ G₁) : Interaction (M₁ ⊕ M₂) (G₁ ⊕ G₂) where
  lhs := r.lhs.map Sum.inl
  rhs := r.rhs.map Sum.inl
  restrictions := r.restrictions
  lag := r.lag
  phaseLag := r.phaseLag
  guard := mapGuard Sum.inl r.guard

/-- Lift a right-child interaction row into a sum alphabet `(M₁ ⊕ M₂, G₁ ⊕ G₂)`. -/
def Interaction.mapR (r : Interaction M₂ G₂) : Interaction (M₁ ⊕ M₂) (G₁ ⊕ G₂) where
  lhs := r.lhs.map Sum.inr
  rhs := r.rhs.map Sum.inr
  restrictions := r.restrictions
  lag := r.lag
  phaseLag := r.phaseLag
  guard := mapGuard Sum.inr r.guard

def liftRowsL (rows₁ : List (Interaction M₁ G₁)) : List (Interaction (M₁ ⊕ M₂) (G₁ ⊕ G₂)) :=
  rows₁.map Interaction.mapL

def liftRowsR (rows₂ : List (Interaction M₂ G₂)) : List (Interaction (M₁ ⊕ M₂) (G₁ ⊕ G₂)) :=
  rows₂.map Interaction.mapR

/-- Disjoint sum of two call samples. -/
def sumSample (s₁ : Sample H₁ M₁ G₁) (s₂ : Sample H₂ M₂ G₂) :
    Sample (H₁ ⊕ H₂) (M₁ ⊕ M₂) (G₁ ⊕ G₂) where
  live
    | .inl h => s₁.live h
    | .inr h => s₂.live h
  method
    | .inl h => .inl (s₁.method h)
    | .inr h => .inr (s₂.method h)
  accept
    | .inl h => s₁.accept h
    | .inr h => s₂.accept h
  observe
    | .inl a, .inl b, .inl g => s₁.observe a b g
    | .inr a, .inr b, .inr g => s₂.observe a b g
    | _, _, _ => false

/-- Disjoint-store step function on `Store (K₁ ⊕ K₂) V`. -/
def sumStep (step₁ : Step E₁ K₁ V) (step₂ : Step E₂ K₂ V) :
    Step (E₁ ⊕ E₂) (K₁ ⊕ K₂) V
  | .inl e₁, st => (step₁ e₁ (fun k => st (.inl k))).map fun u => Sum.elim u (fun k => st (.inr k))
  | .inr e₂, st => (step₂ e₂ (fun k => st (.inr k))).map fun u => Sum.elim (fun k => st (.inl k)) u

/-- Disjoint-store footprint predicate on `(E₁ ⊕ E₂) → (K₁ ⊕ K₂) → Prop`. -/
def sumFootprint (F₁ : E₁ → K₁ → Prop) (F₂ : E₂ → K₂ → Prop) : E₁ ⊕ E₂ → K₁ ⊕ K₂ → Prop
  | .inl e₁, .inl k₁ => F₁ e₁ k₁
  | .inr e₂, .inr k₂ => F₂ e₂ k₂
  | _, _ => False

/-- Disjoint-store intra-owner `jointOrder` on `E₁ ⊕ E₂`. -/
def sumJointOrder (j₁ : E₁ → E₁ → Prop) (j₂ : E₂ → E₂ → Prop) : E₁ ⊕ E₂ → E₁ ⊕ E₂ → Prop
  | .inl a, .inl b => j₁ a b
  | .inr a, .inr b => j₂ a b
  | _, _ => False

theorem sumStep_local {R₁ W₁ : E₁ → K₁ → Prop} {R₂ W₂ : E₂ → K₂ → Prop}
    {step₁ : Step E₁ K₁ V} {step₂ : Step E₂ K₂ V}
    (loc₁ : ∀ e, Local (R₁ e) (W₁ e) (step₁ e))
    (loc₂ : ∀ e, Local (R₂ e) (W₂ e) (step₂ e))
    (e : E₁ ⊕ E₂) :
    Local (sumFootprint R₁ R₂ e) (sumFootprint W₁ W₂ e) (sumStep step₁ step₂ e) := by
  cases e with
  | inl e₁ =>
    refine ⟨?_, ?_⟩
    · intro s u h k nw
      simp only [sumStep, Option.map_eq_some_iff] at h
      obtain ⟨u₁, hu₁, rfl⟩ := h
      cases k with
      | inl k₁ => exact (loc₁ e₁).frame hu₁ k₁ nw
      | inr k₂ => rfl
    · intro s t ag
      have ag₁ : Agree (R₁ e₁) (fun k => s (.inl k)) (fun k => t (.inl k)) :=
        fun k₁ rk => ag (.inl k₁) rk
      obtain ⟨noneIff, agreeW⟩ := (loc₁ e₁).reads ag₁
      refine ⟨?_, ?_⟩
      · simp only [sumStep, Option.map_eq_none_iff]
        exact noneIff
      · intro u v hu hv k wk
        simp only [sumStep, Option.map_eq_some_iff] at hu hv
        obtain ⟨u₁, hu₁, rfl⟩ := hu
        obtain ⟨v₁, hv₁, rfl⟩ := hv
        cases k with
        | inl k₁ => exact agreeW hu₁ hv₁ k₁ wk
        | inr k₂ => exact False.elim wk
  | inr e₂ =>
    refine ⟨?_, ?_⟩
    · intro s u h k nw
      simp only [sumStep, Option.map_eq_some_iff] at h
      obtain ⟨u₂, hu₂, rfl⟩ := h
      cases k with
      | inl k₁ => rfl
      | inr k₂ => exact (loc₂ e₂).frame hu₂ k₂ nw
    · intro s t ag
      have ag₂ : Agree (R₂ e₂) (fun k => s (.inr k)) (fun k => t (.inr k)) :=
        fun k₂ rk => ag (.inr k₂) rk
      obtain ⟨noneIff, agreeW⟩ := (loc₂ e₂).reads ag₂
      refine ⟨?_, ?_⟩
      · simp only [sumStep, Option.map_eq_none_iff]
        exact noneIff
      · intro u v hu hv k wk
        simp only [sumStep, Option.map_eq_some_iff] at hu hv
        obtain ⟨u₂, hu₂, rfl⟩ := hu
        obtain ⟨v₂, hv₂, rfl⟩ := hv
        cases k with
        | inl k₁ => exact False.elim wk
        | inr k₂ => exact agreeW hu₂ hv₂ k₂ wk

theorem sumInterferes_inl_inl {R₁ W₁ : E₁ → K₁ → Prop} {R₂ W₂ : E₂ → K₂ → Prop} (a b : E₁) :
    Interferes (sumFootprint R₁ R₂) (sumFootprint W₁ W₂) (.inl a) (.inl b) ↔
      Interferes R₁ W₁ a b := by
  unfold Interferes
  constructor
  · rintro (⟨k, hw, hrw⟩ | ⟨k, hw, hrw⟩)
    · cases k with
      | inl k₁ => exact .inl ⟨k₁, hw, hrw⟩
      | inr k₂ => exact False.elim hw
    · cases k with
      | inl k₁ => exact .inr ⟨k₁, hw, hrw⟩
      | inr k₂ => exact False.elim hw
  · rintro (⟨k₁, hw, hrw⟩ | ⟨k₁, hw, hrw⟩)
    · exact .inl ⟨.inl k₁, hw, hrw⟩
    · exact .inr ⟨.inl k₁, hw, hrw⟩

theorem sumInterferes_inr_inr {R₁ W₁ : E₁ → K₁ → Prop} {R₂ W₂ : E₂ → K₂ → Prop} (a b : E₂) :
    Interferes (sumFootprint R₁ R₂) (sumFootprint W₁ W₂) (.inr a) (.inr b) ↔
      Interferes R₂ W₂ a b := by
  unfold Interferes
  constructor
  · rintro (⟨k, hw, hrw⟩ | ⟨k, hw, hrw⟩)
    · cases k with
      | inl k₁ => exact False.elim hw
      | inr k₂ => exact .inl ⟨k₂, hw, hrw⟩
    · cases k with
      | inl k₁ => exact False.elim hw
      | inr k₂ => exact .inr ⟨k₂, hw, hrw⟩
  · rintro (⟨k₂, hw, hrw⟩ | ⟨k₂, hw, hrw⟩)
    · exact .inl ⟨.inr k₂, hw, hrw⟩
    · exact .inr ⟨.inr k₂, hw, hrw⟩

theorem sumInterferes_inl_inr {R₁ W₁ : E₁ → K₁ → Prop} {R₂ W₂ : E₂ → K₂ → Prop} (a : E₁) (b : E₂) :
    ¬ Interferes (sumFootprint R₁ R₂) (sumFootprint W₁ W₂) (.inl a) (.inr b) := by
  rintro (⟨k, hw, hrw⟩ | ⟨k, hw, hrw⟩) <;> cases k <;> simp [sumFootprint] at hw hrw

theorem sumInterferes_inr_inl {R₁ W₁ : E₁ → K₁ → Prop} {R₂ W₂ : E₂ → K₂ → Prop} (a : E₂) (b : E₁) :
    ¬ Interferes (sumFootprint R₁ R₂) (sumFootprint W₁ W₂) (.inr a) (.inl b) :=
  fun h => sumInterferes_inl_inr b a h.symm

/-- Constructive chronological merge of two timestamped event lists. -/
def mergeChronological [LE T] [DecidableLE T] (s₁ : E₁ → T) (s₂ : E₂ → T) :
    List E₁ → List E₂ → List (E₁ ⊕ E₂)
  | [], ys => ys.map Sum.inr
  | xs, [] => xs.map Sum.inl
  | x :: xs, y :: ys =>
      if s₁ x ≤ s₂ y then
        Sum.inl x :: mergeChronological s₁ s₂ xs (y :: ys)
      else
        Sum.inr y :: mergeChronological s₁ s₂ (x :: xs) ys

theorem mergeChronological_mem [LE T] [DecidableLE T] (s₁ : E₁ → T) (s₂ : E₂ → T)
    (xs : List E₁) (ys : List E₂) (e : E₁ ⊕ E₂) :
    e ∈ mergeChronological s₁ s₂ xs ys ↔
      (match e with | .inl x => x ∈ xs | .inr y => y ∈ ys) := by
  induction xs generalizing ys with
  | nil =>
    cases e <;> simp [mergeChronological]
  | cons x xs ihx =>
    induction ys with
    | nil =>
      cases e <;> simp [mergeChronological]
    | cons y ys ihy =>
      unfold mergeChronological
      split
      · rw [List.mem_cons, ihx (y :: ys)]
        cases e <;> simp
      · rw [List.mem_cons, ihy]
        cases e <;> simp

theorem mergeChronological_nodup [LE T] [DecidableLE T] (s₁ : E₁ → T) (s₂ : E₂ → T)
    {xs : List E₁} {ys : List E₂} (nx : xs.Nodup) (ny : ys.Nodup) :
    (mergeChronological s₁ s₂ xs ys).Nodup := by
  induction xs generalizing ys with
  | nil =>
    simp only [mergeChronological]
    exact List.Pairwise.map Sum.inr (fun _ _ ne eq => ne (Sum.inr.inj eq)) ny
  | cons x xs ihx =>
    obtain ⟨hx, tnx⟩ := List.nodup_cons.mp nx
    induction ys with
    | nil =>
      simp only [mergeChronological]
      exact List.Pairwise.map Sum.inl (fun _ _ ne eq => ne (Sum.inl.inj eq)) nx
    | cons y ys ihy =>
      obtain ⟨hy, tny⟩ := List.nodup_cons.mp ny
      unfold mergeChronological
      split
      · refine List.nodup_cons.mpr ⟨?_, ihx tnx ny⟩
        rw [mergeChronological_mem]
        exact hx
      · refine List.nodup_cons.mpr ⟨?_, ihy tny⟩
        rw [mergeChronological_mem]
        exact hy

theorem mergeChronological_pairwise [LE T] [DecidableLE T] (s₁ : E₁ → T) (s₂ : E₂ → T)
    (trans : ∀ {a b c : T}, a ≤ b → b ≤ c → a ≤ c)
    (total : ∀ a b : T, a ≤ b ∨ b ≤ a)
    {xs : List E₁} {ys : List E₂}
    (px : xs.Pairwise (fun a b => s₁ a ≤ s₁ b))
    (py : ys.Pairwise (fun a b => s₂ a ≤ s₂ b)) :
    (mergeChronological s₁ s₂ xs ys).Pairwise
      (fun a b => Sum.elim s₁ s₂ a ≤ Sum.elim s₁ s₂ b) := by
  induction xs generalizing ys with
  | nil =>
    simp only [mergeChronological]
    exact List.Pairwise.map Sum.inr (fun _ _ h => h) py
  | cons x xs ihx =>
    obtain ⟨hx, tpx⟩ := List.pairwise_cons.mp px
    induction ys with
    | nil =>
      simp only [mergeChronological]
      exact List.Pairwise.map Sum.inl (fun _ _ h => h) px
    | cons y ys ihy =>
      obtain ⟨hy, tpy⟩ := List.pairwise_cons.mp py
      unfold mergeChronological
      split
      · rename_i hle
        refine List.pairwise_cons.mpr ⟨?_, ihx tpx py⟩
        intro e he
        rw [mergeChronological_mem] at he
        cases e with
        | inl x' => exact hx x' he
        | inr y' =>
          rcases List.mem_cons.mp he with rfl | hy'
          · exact hle
          · exact trans hle (hy y' hy')
      · rename_i hnle
        have hle : s₂ y ≤ s₁ x := (total (s₁ x) (s₂ y)).resolve_left hnle
        refine List.pairwise_cons.mpr ⟨?_, ihy tpy⟩
        intro e he
        rw [mergeChronological_mem] at he
        cases e with
        | inl x' =>
          rcases List.mem_cons.mp he with rfl | hx'
          · exact hle
          · exact trans hle (hx x' hx')
        | inr y' => exact hy y' he

/-- Disjoint-store product of two independent `FootprintModel`s. -/
def FootprintModel.product [LE T] [DecidableLE T]
    (m₁ : FootprintModel H₁ M₁ G₁ E₁ K₁ V T)
    (m₂ : FootprintModel H₂ M₂ G₂ E₂ K₂ V T)
    (trans : ∀ {a b c : T}, a ≤ b → b ≤ c → a ≤ c)
    (total : ∀ a b : T, a ≤ b ∨ b ≤ a) :
    FootprintModel (H₁ ⊕ H₂) (M₁ ⊕ M₂) (G₁ ⊕ G₂) (E₁ ⊕ E₂) (K₁ ⊕ K₂) V T where
  sample := sumSample m₁.sample m₂.sample
  R := sumFootprint m₁.R m₂.R
  W := sumFootprint m₁.W m₂.W
  step := sumStep m₁.step m₂.step
  locality := sumStep_local m₁.locality m₂.locality
  phys := mergeChronological m₁.stamp m₂.stamp m₁.phys m₂.phys
  physNodup := mergeChronological_nodup m₁.stamp m₂.stamp m₁.physNodup m₂.physNodup
  stamp := Sum.elim m₁.stamp m₂.stamp
  chronological := mergeChronological_pairwise m₁.stamp m₂.stamp trans total
    m₁.chronological m₂.chronological
  callEvents
    | .inl h => (m₁.callEvents h).map Sum.inl
    | .inr h => (m₂.callEvents h).map Sum.inr
  eventCall := Sum.map m₁.eventCall m₂.eventCall
  callOwned := by
    intro h lh e he
    cases h with
    | inl h₁ =>
      obtain ⟨e₁, he₁, rfl⟩ := List.mem_map.mp he
      exact congrArg Sum.inl (m₁.callOwned h₁ lh e₁ he₁)
    | inr h₂ =>
      obtain ⟨e₂, he₂, rfl⟩ := List.mem_map.mp he
      exact congrArg Sum.inr (m₂.callOwned h₂ lh e₂ he₂)
  callNodup := by
    intro h lh
    cases h with
    | inl h₁ =>
      exact List.Pairwise.map Sum.inl (fun _ _ ne eq => ne (Sum.inl.inj eq)) (m₁.callNodup h₁ lh)
    | inr h₂ =>
      exact List.Pairwise.map Sum.inr (fun _ _ ne eq => ne (Sum.inr.inj eq)) (m₂.callNodup h₂ lh)
  inventory := by
    intro e
    rw [mergeChronological_mem]
    cases e with
    | inl e₁ =>
      dsimp only
      rw [m₁.inventory e₁]
      constructor
      · rintro ⟨h₁, lh₁, he₁⟩
        exact ⟨.inl h₁, lh₁, List.mem_map_of_mem he₁⟩
      · rintro ⟨h, lh, he⟩
        cases h with
        | inl h₁ =>
          obtain ⟨e', he', eq⟩ := List.mem_map.mp he
          exact ⟨h₁, lh, Sum.inl.inj eq ▸ he'⟩
        | inr h₂ =>
          obtain ⟨_, _, eq⟩ := List.mem_map.mp he
          exact nomatch eq
    | inr e₂ =>
      dsimp only
      rw [m₂.inventory e₂]
      constructor
      · rintro ⟨h₂, lh₂, he₂⟩
        exact ⟨.inr h₂, lh₂, List.mem_map_of_mem he₂⟩
      · rintro ⟨h, lh, he⟩
        cases h with
        | inl h₁ =>
          obtain ⟨_, _, eq⟩ := List.mem_map.mp he
          exact nomatch eq
        | inr h₂ =>
          obtain ⟨e', he', eq⟩ := List.mem_map.mp he
          exact ⟨h₂, lh, Sum.inr.inj eq ▸ he'⟩
  callPublish := Sum.elim m₁.callPublish m₂.callPublish
  callDeadline := by
    intro h lh e he
    cases h with
    | inl h₁ =>
      obtain ⟨e₁, he₁, rfl⟩ := List.mem_map.mp he
      exact m₁.callDeadline h₁ lh e₁ he₁
    | inr h₂ =>
      obtain ⟨e₂, he₂, rfl⟩ := List.mem_map.mp he
      exact m₂.callDeadline h₂ lh e₂ he₂
  callInternal := by
    intro h lh
    cases h with
    | inl h₁ =>
      exact List.Pairwise.map Sum.inl
        (fun a b hab dep => hab ((sumInterferes_inl_inl a b).mp dep)) (m₁.callInternal h₁ lh)
    | inr h₂ =>
      exact List.Pairwise.map Sum.inr
        (fun a b hab dep => hab ((sumInterferes_inr_inr a b).mp dep)) (m₂.callInternal h₂ lh)
  jointOrder := sumJointOrder m₁.jointOrder m₂.jointOrder

private theorem mapL_matches [DecidableEq M₁] [DecidableEq M₂] [DecidableEq H₁] [DecidableEq H₂]
    (s₁ : Sample H₁ M₁ G₁) (s₂ : Sample H₂ M₂ G₂) (r : Interaction M₁ G₁) (a b : H₁) :
    (Interaction.mapL (M₂ := M₂) (G₂ := G₂) r).matches (sumSample s₁ s₂) (.inl a) (.inl b) =
      r.matches s₁ a b := by
  unfold Interaction.matches Interaction.mapL
  simp [sumSample, mapGuard_eval]

private theorem mapR_matches [DecidableEq M₁] [DecidableEq M₂] [DecidableEq H₁] [DecidableEq H₂]
    (s₁ : Sample H₁ M₁ G₁) (s₂ : Sample H₂ M₂ G₂) (r : Interaction M₂ G₂) (a b : H₂) :
    (Interaction.mapR (M₁ := M₁) (G₁ := G₁) r).matches (sumSample s₁ s₂) (.inr a) (.inr b) =
      r.matches s₂ a b := by
  unfold Interaction.matches Interaction.mapR
  simp [sumSample, mapGuard_eval]

private theorem selected_liftL [DecidableEq M₁] [DecidableEq M₂] [DecidableEq H₁] [DecidableEq H₂]
    (s₁ : Sample H₁ M₁ G₁) (s₂ : Sample H₂ M₂ G₂)
    (rows₁ : List (Interaction M₁ G₁)) (rows₂ : List (Interaction M₂ G₂))
    {a b : H₁} {k : Restriction} (h : k ∈ selected s₁ rows₁ a b) :
    k ∈ selected (sumSample s₁ s₂) (liftRowsL rows₁ ++ liftRowsR rows₂) (.inl a) (.inl b) := by
  obtain ⟨r, hr, hm, hk⟩ := (selected_iff s₁ rows₁ a b k).mp h
  refine (selected_iff ..).mpr ⟨Interaction.mapL r,
    List.mem_append_left _ (List.mem_map_of_mem hr), ?_, hk⟩
  rw [mapL_matches]; exact hm

private theorem selected_liftR [DecidableEq M₁] [DecidableEq M₂] [DecidableEq H₁] [DecidableEq H₂]
    (s₁ : Sample H₁ M₁ G₁) (s₂ : Sample H₂ M₂ G₂)
    (rows₁ : List (Interaction M₁ G₁)) (rows₂ : List (Interaction M₂ G₂))
    {a b : H₂} {k : Restriction} (h : k ∈ selected s₂ rows₂ a b) :
    k ∈ selected (sumSample s₁ s₂) (liftRowsL rows₁ ++ liftRowsR rows₂) (.inr a) (.inr b) := by
  obtain ⟨r, hr, hm, hk⟩ := (selected_iff s₂ rows₂ a b k).mp h
  refine (selected_iff ..).mpr ⟨Interaction.mapR r,
    List.mem_append_right _ (List.mem_map_of_mem hr), ?_, hk⟩
  rw [mapR_matches]; exact hm

/-- **Disjoint-Store Product Soundness.**
    Composing two sound suppliers on disjoint stores requires zero cross-child
    rows: the union of their lifted row tables covers the product's footprints. -/
theorem product_rows_cover_footprints
    [DecidableEq M₁] [DecidableEq M₂] [DecidableEq H₁] [DecidableEq H₂] [LE T] [DecidableLE T]
    (m₁ : FootprintModel H₁ M₁ G₁ E₁ K₁ V T)
    (m₂ : FootprintModel H₂ M₂ G₂ E₂ K₂ V T)
    (trans : ∀ {a b c : T}, a ≤ b → b ≤ c → a ≤ c)
    (total : ∀ a b : T, a ≤ b ∨ b ≤ a)
    {rows₁ : List (Interaction M₁ G₁)} {rows₂ : List (Interaction M₂ G₂)}
    (cover₁ : m₁.RowsCoverFootprints rows₁)
    (cover₂ : m₂.RowsCoverFootprints rows₂) :
    (m₁.product m₂ trans total).RowsCoverFootprints (liftRowsL rows₁ ++ liftRowsR rows₂) := by
  let pm := m₁.product m₂ trans total
  let rows := liftRowsL rows₁ ++ liftRowsR rows₂
  intro ha hb la lb ne p unsup
  cases ha with
  | inl a₁ =>
    cases hb with
    | inl b₁ =>
      have ne₁ : a₁ ≠ b₁ := fun eq => ne (congrArg Sum.inl eq)
      have unsup₁ : ¬ m₁.Supports a₁ b₁ p := by
        intro sup₁
        apply unsup
        cases p with
        | forward =>
          intro ea hea eb heb dep
          obtain ⟨a, ha', rfl⟩ := List.mem_map.mp hea
          obtain ⟨b, hb', rfl⟩ := List.mem_map.mp heb
          exact sup₁ a ha' b hb' ((sumInterferes_inl_inl a b).mp dep)
        | reverse =>
          intro ea hea eb heb dep
          obtain ⟨a, ha', rfl⟩ := List.mem_map.mp hea
          obtain ⟨b, hb', rfl⟩ := List.mem_map.mp heb
          exact sup₁ a ha' b hb' ((sumInterferes_inl_inl a b).mp dep)
        | joint =>
          intro ea hea eb heb dep
          obtain ⟨a, ha', rfl⟩ := List.mem_map.mp hea
          obtain ⟨b, hb', rfl⟩ := List.mem_map.mp heb
          exact sup₁ a ha' b hb' ((sumInterferes_inl_inl a b).mp dep)
      have forb₁ := cover₁ a₁ b₁ la lb ne₁ p unsup₁
      exact impliesForbid_transport (sumSample m₁.sample m₂.sample) rows m₁.sample rows₁ Sum.inl
        (fun x y h _ => .one (h.imp (selected_liftL m₁.sample m₂.sample rows₁ rows₂)
          (selected_liftL m₁.sample m₂.sample rows₁ rows₂)))
        (fun x y h => selected_liftL m₁.sample m₂.sample rows₁ rows₂ h)
        ne forb₁
    | inr b₂ =>
      exfalso
      apply unsup
      cases p with
      | forward | reverse | joint =>
        intro ea hea eb heb dep
        obtain ⟨a, _, rfl⟩ := List.mem_map.mp hea
        obtain ⟨b, _, rfl⟩ := List.mem_map.mp heb
        exact (sumInterferes_inl_inr a b dep).elim
  | inr a₂ =>
    cases hb with
    | inl b₁ =>
      exfalso
      apply unsup
      cases p with
      | forward | reverse | joint =>
        intro ea hea eb heb dep
        obtain ⟨a, _, rfl⟩ := List.mem_map.mp hea
        obtain ⟨b, _, rfl⟩ := List.mem_map.mp heb
        exact (sumInterferes_inr_inl a b dep).elim
    | inr b₂ =>
      have ne₂ : a₂ ≠ b₂ := fun eq => ne (congrArg Sum.inr eq)
      have unsup₂ : ¬ m₂.Supports a₂ b₂ p := by
        intro sup₂
        apply unsup
        cases p with
        | forward =>
          intro ea hea eb heb dep
          obtain ⟨a, ha', rfl⟩ := List.mem_map.mp hea
          obtain ⟨b, hb', rfl⟩ := List.mem_map.mp heb
          exact sup₂ a ha' b hb' ((sumInterferes_inr_inr a b).mp dep)
        | reverse =>
          intro ea hea eb heb dep
          obtain ⟨a, ha', rfl⟩ := List.mem_map.mp hea
          obtain ⟨b, hb', rfl⟩ := List.mem_map.mp heb
          exact sup₂ a ha' b hb' ((sumInterferes_inr_inr a b).mp dep)
        | joint =>
          intro ea hea eb heb dep
          obtain ⟨a, ha', rfl⟩ := List.mem_map.mp hea
          obtain ⟨b, hb', rfl⟩ := List.mem_map.mp heb
          exact sup₂ a ha' b hb' ((sumInterferes_inr_inr a b).mp dep)
      have forb₂ := cover₂ a₂ b₂ la lb ne₂ p unsup₂
      exact impliesForbid_transport (sumSample m₁.sample m₂.sample) rows m₂.sample rows₂ Sum.inr
        (fun x y h _ => .one (h.imp (selected_liftR m₁.sample m₂.sample rows₁ rows₂)
          (selected_liftR m₁.sample m₂.sample rows₁ rows₂)))
        (fun x y h => selected_liftR m₁.sample m₂.sample rows₁ rows₂ h)
        ne forb₂

end DisjointProduct

section HierarchicalEnclosure

variable {HP MP GP EP KP V T : Type} [DecidableEq MP] [DecidableEq HP] [LE T]

/-- The structural premise `crossInterfere` accounts for all interference
    across parent calls using the child's footprints. Separate scheduling
    premises transport the public restrictions and preserve publication
    order. The resulting coverage proof can be used again by a grandparent. -/
theorem enclose_rows_cover_footprints {HC MC GC EC KC : Type}
    [DecidableEq MC] [DecidableEq HC]
    (pm : FootprintModel HP MP GP EP KP V T)
    (cm : FootprintModel HC MC GC EC KC V T)
    (total : ∀ x y : T, x ≤ y ∨ y ≤ x)
    {childRows : List (Interaction MC GC)} {parentRows : List (Interaction MP GP)}
    (childCover : cm.RowsCoverFootprints childRows)
    (body : HP → List HC)
    (bodyLive : ∀ hp, pm.sample.live hp = true → ∀ hc ∈ body hp, cm.sample.live hc = true)
    (bodyDisjoint : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body ha, ∀ cb ∈ body hb, ca ≠ cb)
    (crossInterfere : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ea ∈ pm.callEvents ha, ∀ eb ∈ pm.callEvents hb,
      Interferes pm.R pm.W ea eb →
      ∃ ca ∈ body ha, ∃ cb ∈ body hb, ∃ ea' ∈ cm.callEvents ca, ∃ eb' ∈ cm.callEvents cb,
        Interferes cm.R cm.W ea' eb' ∧
        pm.stamp ea = cm.stamp ea' ∧ pm.stamp eb = cm.stamp eb' ∧
        (pm.jointOrder ea eb ↔ cm.jointOrder ea' eb') ∧
        (pm.jointOrder eb ea ↔ cm.jointOrder eb' ea'))
    (rowTransport : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body ha, ∀ cb ∈ body hb, ∀ p : Position,
      ImpliesForbid cm.sample childRows ca cb p → ImpliesForbid pm.sample parentRows ha hb p)
    (pubVisibility : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body ha, ∀ cb ∈ body hb,
      ImpliesForbid cm.sample childRows ca cb .reverse →
      ImpliesForbid pm.sample parentRows ha hb .forward ∨
        pm.callPublish ha ≤ pm.callPublish hb) :
    pm.RowsCoverFootprints parentRows := by
  have forwardCase : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ¬ pm.Supports ha hb .forward →
      ImpliesForbid pm.sample parentRows ha hb .forward := by
    intro ha hb la lb ne unsup
    apply Classical.byContradiction
    intro notForb
    apply unsup
    intro ea hea eb heb dep
    obtain ⟨ca, hca, cb, hcb, ea', hea', eb', heb', dep', seA, seB, _, _⟩ :=
      crossInterfere ha hb la lb ne ea hea eb heb dep
    have lca := bodyLive ha la ca hca
    have lcb := bodyLive hb lb cb hcb
    have neC := bodyDisjoint ha hb la lb ne ca hca cb hcb
    have hStamp : ¬ pm.stamp eb ≤ pm.stamp ea := by
      intro hle
      rw [seA, seB] at hle
      have unsupC : ¬ cm.Supports ca cb .forward :=
        fun supC => (supC ea' hea' eb' heb' dep').1 hle
      exact notForb (rowTransport ha hb la lb ne ca hca cb hcb .forward
        (childCover ca cb lca lcb neC .forward unsupC))
    have hPub : pm.callPublish ha ≤ pm.callPublish hb := by
      have stAB : cm.stamp ea' ≤ cm.stamp eb' := by
        rw [← seA, ← seB]
        exact (total (pm.stamp eb) (pm.stamp ea)).resolve_left hStamp
      have unsupRev : ¬ cm.Supports ca cb .reverse :=
        fun supRev => (supRev ea' hea' eb' heb' dep').1 stAB
      have revForb : ImpliesForbid cm.sample childRows ca cb .reverse :=
        childCover ca cb lca lcb neC .reverse unsupRev
      exact (pubVisibility ha hb la lb ne ca hca cb hcb revForb).resolve_left notForb
    exact ⟨hStamp, hPub⟩
  intro ha hb la lb ne p unsup
  cases p with
  | forward => exact forwardCase ha hb la lb ne unsup
  | reverse =>
    exact forwardCase hb ha lb la (Ne.symm ne) fun sup =>
      unsup ((pm.supports_reverse_iff ha hb).mpr sup)
  | joint =>
    apply Classical.byContradiction
    intro notForb
    apply unsup
    intro ea hea eb heb dep
    obtain ⟨ca, hca, cb, hcb, ea', hea', eb', heb', dep', seA, seB, jAB, jBA⟩ :=
      crossInterfere ha hb la lb ne ea hea eb heb dep
    have lca := bodyLive ha la ca hca
    have lcb := bodyLive hb lb cb hcb
    have neC := bodyDisjoint ha hb la lb ne ca hca cb hcb
    have supC : cm.Supports ca cb .joint := Classical.byContradiction fun unsupC =>
      notForb (rowTransport ha hb la lb ne ca hca cb hcb .joint
        (childCover ca cb lca lcb neC .joint unsupC))
    obtain ⟨disj, h1, h2⟩ := supC ea' hea' eb' heb' dep'
    rw [seA, seB]
    exact ⟨disj.imp jAB.mpr jBA.mpr,
      fun h => h1 (jAB.mp h),
      fun h => h2 (jBA.mp h)⟩

/-- Apply enclosure to the product of two independent children.
    Private per-call handoff state may be added if it introduces no
    unaccounted interference across distinct parent calls. -/
theorem encloseTwoChildren_rows_cover_footprints
    {H₁ M₁ G₁ E₁ K₁ H₂ M₂ G₂ E₂ K₂ : Type}
    [DecidableEq M₁] [DecidableEq H₁] [DecidableEq M₂] [DecidableEq H₂]
    (pm : FootprintModel HP MP GP EP KP V T)
    (m₁ : FootprintModel H₁ M₁ G₁ E₁ K₁ V T)
    (m₂ : FootprintModel H₂ M₂ G₂ E₂ K₂ V T)
    (total : ∀ x y : T, x ≤ y ∨ y ≤ x)
    {rows₁ : List (Interaction M₁ G₁)} {rows₂ : List (Interaction M₂ G₂)}
    {parentRows : List (Interaction MP GP)}
    (cover₁ : m₁.RowsCoverFootprints rows₁)
    (cover₂ : m₂.RowsCoverFootprints rows₂)
    (body₁ : HP → List H₁) (body₂ : HP → List H₂)
    (bodyLive₁ : ∀ hp, pm.sample.live hp = true → ∀ c ∈ body₁ hp, m₁.sample.live c = true)
    (bodyLive₂ : ∀ hp, pm.sample.live hp = true → ∀ c ∈ body₂ hp, m₂.sample.live c = true)
    (bodyDisjoint₁ : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body₁ ha, ∀ cb ∈ body₁ hb, ca ≠ cb)
    (bodyDisjoint₂ : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body₂ ha, ∀ cb ∈ body₂ hb, ca ≠ cb)
    (crossInterfere : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ea ∈ pm.callEvents ha, ∀ eb ∈ pm.callEvents hb,
      Interferes pm.R pm.W ea eb →
      (∃ ca ∈ body₁ ha, ∃ cb ∈ body₁ hb, ∃ ea' ∈ m₁.callEvents ca, ∃ eb' ∈ m₁.callEvents cb,
        Interferes m₁.R m₁.W ea' eb' ∧
        pm.stamp ea = m₁.stamp ea' ∧ pm.stamp eb = m₁.stamp eb' ∧
        (pm.jointOrder ea eb ↔ m₁.jointOrder ea' eb') ∧
        (pm.jointOrder eb ea ↔ m₁.jointOrder eb' ea')) ∨
      (∃ ca ∈ body₂ ha, ∃ cb ∈ body₂ hb, ∃ ea' ∈ m₂.callEvents ca, ∃ eb' ∈ m₂.callEvents cb,
        Interferes m₂.R m₂.W ea' eb' ∧
        pm.stamp ea = m₂.stamp ea' ∧ pm.stamp eb = m₂.stamp eb' ∧
        (pm.jointOrder ea eb ↔ m₂.jointOrder ea' eb') ∧
        (pm.jointOrder eb ea ↔ m₂.jointOrder eb' ea')))
    (rowTransport₁ : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body₁ ha, ∀ cb ∈ body₁ hb, ∀ p : Position,
      ImpliesForbid m₁.sample rows₁ ca cb p → ImpliesForbid pm.sample parentRows ha hb p)
    (rowTransport₂ : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body₂ ha, ∀ cb ∈ body₂ hb, ∀ p : Position,
      ImpliesForbid m₂.sample rows₂ ca cb p → ImpliesForbid pm.sample parentRows ha hb p)
    (pubVisibility₁ : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body₁ ha, ∀ cb ∈ body₁ hb,
      ImpliesForbid m₁.sample rows₁ ca cb .reverse →
      ImpliesForbid pm.sample parentRows ha hb .forward ∨
        pm.callPublish ha ≤ pm.callPublish hb)
    (pubVisibility₂ : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ∀ ca ∈ body₂ ha, ∀ cb ∈ body₂ hb,
      ImpliesForbid m₂.sample rows₂ ca cb .reverse →
      ImpliesForbid pm.sample parentRows ha hb .forward ∨
        pm.callPublish ha ≤ pm.callPublish hb) :
    pm.RowsCoverFootprints parentRows := by
  have forwardCase : ∀ ha hb, pm.sample.live ha = true → pm.sample.live hb = true →
      ha ≠ hb → ¬ pm.Supports ha hb .forward →
      ImpliesForbid pm.sample parentRows ha hb .forward := by
    intro ha hb la lb ne unsup
    apply Classical.byContradiction
    intro notForb
    apply unsup
    intro ea hea eb heb dep
    rcases crossInterfere ha hb la lb ne ea hea eb heb dep with
      ⟨ca, hca, cb, hcb, ea', hea', eb', heb', dep', seA, seB, _, _⟩ |
      ⟨ca, hca, cb, hcb, ea', hea', eb', heb', dep', seA, seB, _, _⟩
    · have lca := bodyLive₁ ha la ca hca
      have lcb := bodyLive₁ hb lb cb hcb
      have neC := bodyDisjoint₁ ha hb la lb ne ca hca cb hcb
      have hStamp : ¬ pm.stamp eb ≤ pm.stamp ea := by
        intro hle
        rw [seA, seB] at hle
        have unsupC : ¬ m₁.Supports ca cb .forward :=
          fun supC => (supC ea' hea' eb' heb' dep').1 hle
        exact notForb (rowTransport₁ ha hb la lb ne ca hca cb hcb .forward
          (cover₁ ca cb lca lcb neC .forward unsupC))
      have hPub : pm.callPublish ha ≤ pm.callPublish hb := by
        have stAB : m₁.stamp ea' ≤ m₁.stamp eb' := by
          rw [← seA, ← seB]
          exact (total (pm.stamp eb) (pm.stamp ea)).resolve_left hStamp
        have unsupRev : ¬ m₁.Supports ca cb .reverse :=
          fun supRev => (supRev ea' hea' eb' heb' dep').1 stAB
        exact (pubVisibility₁ ha hb la lb ne ca hca cb hcb
          (cover₁ ca cb lca lcb neC .reverse unsupRev)).resolve_left notForb
      exact ⟨hStamp, hPub⟩
    · have lca := bodyLive₂ ha la ca hca
      have lcb := bodyLive₂ hb lb cb hcb
      have neC := bodyDisjoint₂ ha hb la lb ne ca hca cb hcb
      have hStamp : ¬ pm.stamp eb ≤ pm.stamp ea := by
        intro hle
        rw [seA, seB] at hle
        have unsupC : ¬ m₂.Supports ca cb .forward :=
          fun supC => (supC ea' hea' eb' heb' dep').1 hle
        exact notForb (rowTransport₂ ha hb la lb ne ca hca cb hcb .forward
          (cover₂ ca cb lca lcb neC .forward unsupC))
      have hPub : pm.callPublish ha ≤ pm.callPublish hb := by
        have stAB : m₂.stamp ea' ≤ m₂.stamp eb' := by
          rw [← seA, ← seB]
          exact (total (pm.stamp eb) (pm.stamp ea)).resolve_left hStamp
        have unsupRev : ¬ m₂.Supports ca cb .reverse :=
          fun supRev => (supRev ea' hea' eb' heb' dep').1 stAB
        exact (pubVisibility₂ ha hb la lb ne ca hca cb hcb
          (cover₂ ca cb lca lcb neC .reverse unsupRev)).resolve_left notForb
      exact ⟨hStamp, hPub⟩
  intro ha hb la lb ne p unsup
  cases p with
  | forward => exact forwardCase ha hb la lb ne unsup
  | reverse =>
    exact forwardCase hb ha lb la (Ne.symm ne) fun sup =>
      unsup ((pm.supports_reverse_iff ha hb).mpr sup)
  | joint =>
    apply Classical.byContradiction
    intro notForb
    apply unsup
    intro ea hea eb heb dep
    rcases crossInterfere ha hb la lb ne ea hea eb heb dep with
      ⟨ca, hca, cb, hcb, ea', hea', eb', heb', dep', seA, seB, jAB, jBA⟩ |
      ⟨ca, hca, cb, hcb, ea', hea', eb', heb', dep', seA, seB, jAB, jBA⟩
    · have lca := bodyLive₁ ha la ca hca
      have lcb := bodyLive₁ hb lb cb hcb
      have neC := bodyDisjoint₁ ha hb la lb ne ca hca cb hcb
      have supC : m₁.Supports ca cb .joint := Classical.byContradiction fun unsupC =>
        notForb (rowTransport₁ ha hb la lb ne ca hca cb hcb .joint
          (cover₁ ca cb lca lcb neC .joint unsupC))
      obtain ⟨disj, h1, h2⟩ := supC ea' hea' eb' heb' dep'
      rw [seA, seB]
      exact ⟨disj.imp jAB.mpr jBA.mpr, fun h => h1 (jAB.mp h), fun h => h2 (jBA.mp h)⟩
    · have lca := bodyLive₂ ha la ca hca
      have lcb := bodyLive₂ hb lb cb hcb
      have neC := bodyDisjoint₂ ha hb la lb ne ca hca cb hcb
      have supC : m₂.Supports ca cb .joint := Classical.byContradiction fun unsupC =>
        notForb (rowTransport₂ ha hb la lb ne ca hca cb hcb .joint
          (cover₂ ca cb lca lcb neC .joint unsupC))
      obtain ⟨disj, h1, h2⟩ := supC ea' hea' eb' heb' dep'
      rw [seA, seB]
      exact ⟨disj.imp jAB.mpr jBA.mpr, fun h => h1 (jAB.mp h), fun h => h2 (jBA.mp h)⟩

end HierarchicalEnclosure

end Multicycle.Annotations
#audit_multicycle
