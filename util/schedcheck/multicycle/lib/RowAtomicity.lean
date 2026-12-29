import Examples

/-!
Bridge from public placement rows (`Interaction`, `Satisfies`) to footprint-based
protected-cut atomicity (`ProtectedCut`).

If a supplier's public rows forbid every placement position (`.forward`, `.reverse`,
`.joint`) that its store footprints and timestamps cannot support, then every
placement satisfying those rows publishes atomically at every physical cut.

The core theorems cover:
1. Native publication (pinned to each call's publication cut), where independent
   owners remain free to publish out of logical order.
2. Enclosing/delayed owner publication under a purely public visibility condition
   (needing no access to the child's footprints).
3. Automatic physical-order intra-owner blocks (`physBlock`).
4. Lexicographic `(cycle, phase)` stamps connecting directly to
   `PrincipalSource.Feasible` and `ProtectedCut.source_constraints_atomicity`.
5. Opaque suppliers with hidden private operations `U`, combining
   `PrivateOrder.fixed_public_order` with `ProtectedCut.constraints_establish_atomicity`.
-/
namespace Multicycle.Annotations
open ProtectedCut (Before before_cons before_append before_filter before_asymm before_total
  pairwise_at Store Step Local run Observed Agree)
open PrincipalSource (Interferes pairs pair_members)
open Grouping (Rel Path Weak Acyclic)

section CutTime

/-- Lexicographic `(cycle, phase)` timestamp matching `Lexicographic.Time`
    with `PrincipalSource.Weak` as `≤` and `PrincipalSource.Strict` as `<`. -/
structure CutTime where
  cycle : Int
  phase : Int
  deriving DecidableEq, Repr

def CutTime.toTime (t : CutTime) : Lexicographic.Time := (t.cycle, t.phase)
def CutTime.ofTime (t : Lexicographic.Time) : CutTime := ⟨t.1, t.2⟩

instance : LE CutTime where
  le a b := a.cycle < b.cycle ∨ (a.cycle = b.cycle ∧ a.phase ≤ b.phase)

instance (a b : CutTime) : Decidable (a ≤ b) :=
  inferInstanceAs (Decidable (a.cycle < b.cycle ∨ (a.cycle = b.cycle ∧ a.phase ≤ b.phase)))

theorem CutTime.le_refl (a : CutTime) : a ≤ a := .inr ⟨rfl, Int.le_refl _⟩

theorem CutTime.le_trans {a b c : CutTime} (ab : a ≤ b) (bc : b ≤ c) : a ≤ c := by
  change a.cycle < b.cycle ∨ (a.cycle = b.cycle ∧ a.phase ≤ b.phase) at ab
  change b.cycle < c.cycle ∨ (b.cycle = c.cycle ∧ b.phase ≤ c.phase) at bc
  change a.cycle < c.cycle ∨ (a.cycle = c.cycle ∧ a.phase ≤ c.phase)
  omega

theorem CutTime.le_total (a b : CutTime) : a ≤ b ∨ b ≤ a := by
  change (a.cycle < b.cycle ∨ (a.cycle = b.cycle ∧ a.phase ≤ b.phase)) ∨
    (b.cycle < a.cycle ∨ (b.cycle = a.cycle ∧ b.phase ≤ a.phase))
  omega

theorem CutTime.le_iff_weak (a b : CutTime) :
    a ≤ b ↔ PrincipalSource.Weak a.toTime b.toTime := Iff.rfl

theorem CutTime.not_le_iff_strict (a b : CutTime) :
    ¬ b ≤ a ↔ PrincipalSource.Strict a.toTime b.toTime := by
  change ¬ (b.cycle < a.cycle ∨ (b.cycle = a.cycle ∧ b.phase ≤ a.phase)) ↔
    (a.cycle < b.cycle ∨ (a.cycle = b.cycle ∧ a.phase < b.phase))
  omega

end CutTime

section RowForbidding

variable {H M G P : Type} [DecidableEq M] [DecidableEq H]
  (s : Sample H M G) (rows : List (Interaction M G))

/-- Combined placement mask imposed on the ordered pair `(a, b)` by all
    matching rows in either written orientation. -/
def pairMask (a b : H) : Mask :=
  (Mask.lower (selected s rows a b)).meet (Mask.lower (selected s rows b a)).swap

/-- The rows directly forbid placement position `p` for the pair `(a, b)`. -/
def Forbids (a b : H) (p : Position) : Prop :=
  (pairMask s rows a b).permits p = false

instance (a b : H) (p : Position) : Decidable (Forbids s rows a b p) := by
  unfold Forbids
  infer_instance

private theorem lower_permits_joint_false (rs : List Restriction) :
    (Mask.lower rs).permits .joint = false ↔ Restriction.separate ∈ rs := by
  have h := Mask.lower_exact rs .joint
  constructor
  · intro hf
    apply Classical.byContradiction
    intro hnot
    have ht : (Mask.lower rs).permits .joint = true := h.mpr fun r hr => by
      cases r with
      | separate => exact (hnot hr).elim
      | before | after => rfl
    exact Bool.noConfusion (ht.symm.trans hf)
  · intro hmem
    cases hval : (Mask.lower rs).permits .joint with
    | false => rfl
    | true =>
      have := h.mp hval .separate hmem
      simp [Mask.atom, Mask.permits] at this

private theorem lower_permits_forward_false (rs : List Restriction) :
    (Mask.lower rs).permits .forward = false ↔ Restriction.after ∈ rs := by
  have h := Mask.lower_exact rs .forward
  constructor
  · intro hf
    apply Classical.byContradiction
    intro hnot
    have ht : (Mask.lower rs).permits .forward = true := h.mpr fun r hr => by
      cases r with
      | after => exact (hnot hr).elim
      | separate | before => rfl
    exact Bool.noConfusion (ht.symm.trans hf)
  · intro hmem
    cases hval : (Mask.lower rs).permits .forward with
    | false => rfl
    | true =>
      have := h.mp hval .after hmem
      simp [Mask.atom, Mask.permits] at this

private theorem lower_permits_reverse_false (rs : List Restriction) :
    (Mask.lower rs).permits .reverse = false ↔ Restriction.before ∈ rs := by
  have h := Mask.lower_exact rs .reverse
  constructor
  · intro hf
    apply Classical.byContradiction
    intro hnot
    have ht : (Mask.lower rs).permits .reverse = true := h.mpr fun r hr => by
      cases r with
      | before => exact (hnot hr).elim
      | separate | after => rfl
    exact Bool.noConfusion (ht.symm.trans hf)
  · intro hmem
    cases hval : (Mask.lower rs).permits .reverse with
    | false => rfl
    | true =>
      have := h.mp hval .before hmem
      simp [Mask.atom, Mask.permits] at this

theorem forbids_forward_iff (a b : H) :
    Forbids s rows a b .forward ↔ (lower s rows).prior b a := by
  unfold Forbids pairMask lower
  change ((Mask.lower (selected s rows a b)).forward &&
      (Mask.lower (selected s rows b a)).reverse) = false ↔ _
  rw [Bool.and_eq_false_iff]
  change (Mask.lower (selected s rows a b)).permits .forward = false ∨
      (Mask.lower (selected s rows b a)).permits .reverse = false ↔ _
  rw [lower_permits_forward_false, lower_permits_reverse_false, or_comm]

theorem forbids_reverse_iff (a b : H) :
    Forbids s rows a b .reverse ↔ (lower s rows).prior a b := by
  unfold Forbids pairMask lower
  change ((Mask.lower (selected s rows a b)).reverse &&
      (Mask.lower (selected s rows b a)).forward) = false ↔ _
  rw [Bool.and_eq_false_iff]
  change (Mask.lower (selected s rows a b)).permits .reverse = false ∨
      (Mask.lower (selected s rows b a)).permits .forward = false ↔ _
  rw [lower_permits_reverse_false, lower_permits_forward_false]

theorem forbids_joint_iff (a b : H) :
    Forbids s rows a b .joint ↔
      (lower s rows).separate a b ∨ (lower s rows).separate b a := by
  unfold Forbids pairMask lower
  change ((Mask.lower (selected s rows a b)).joint &&
      (Mask.lower (selected s rows b a)).joint) = false ↔ _
  rw [Bool.and_eq_false_iff]
  change (Mask.lower (selected s rows a b)).permits .joint = false ∨
      (Mask.lower (selected s rows b a)).permits .joint = false ↔ _
  rw [lower_permits_joint_false, lower_permits_joint_false]

theorem forbids_reverse_eq_forward (a b : H) :
    Forbids s rows a b .reverse ↔ Forbids s rows b a .forward :=
  (forbids_reverse_iff s rows a b).trans (forbids_forward_iff s rows b a).symm

theorem forbids_joint_symm (a b : H) :
    Forbids s rows a b .joint ↔ Forbids s rows b a .joint := by
  rw [forbids_joint_iff, forbids_joint_iff, or_comm]

/-- Order-convex interval between `a` and `b` in relation `r` (including both
    `a`'s and `b`'s strongly connected components and all nodes on directed paths
    between them). Any placement assigning `owner a = owner b` must assign every
    node in `InInterval r a b` to the same owner. -/
def InInterval (r : Rel H) (a b x : H) : Prop :=
  (Weak r a x ∨ Weak r b x) ∧ (Weak r x a ∨ Weak r x b)

omit [DecidableEq H] in
theorem inInterval_left (r : Rel H) (a b : H) : InInterval r a b a :=
  ⟨.inl (.inl rfl), .inl (.inl rfl)⟩

omit [DecidableEq H] in
theorem inInterval_right (r : Rel H) (a b : H) : InInterval r a b b :=
  ⟨.inr (.inl rfl), .inr (.inl rfl)⟩

omit [DecidableEq H] in
theorem inInterval_symm {r : Rel H} {a b x : H} :
    InInterval r a b x ↔ InInterval r b a x := by
  simp only [InInterval, or_comm]

omit [DecidableEq H] in
theorem inInterval_convex {r : Rel H} {a b u v w : H}
    (hu : InInterval r a b u) (hv : InInterval r a b v)
    (uw : Weak r u w) (wv : Weak r w v) : InInterval r a b w :=
  ⟨hu.1.elim (fun au => .inl (au.join uw)) (fun bu => .inr (bu.join uw)),
   hv.2.elim (fun va => .inl (wv.join va)) (fun vb => .inr (wv.join vb))⟩

/-- The rows forbid position `p` for `(a, b)` either directly or through a
    chain of precedence and separation clauses, allowing transitively reduced
    supplier tables. -/
def ImpliesForbid (a b : H) : Position → Prop
  | .forward => Path (lower s rows).prior b a
  | .reverse => Path (lower s rows).prior a b
  | .joint =>
      ∃ x y, InInterval (lower s rows).prior a b x ∧
        InInterval (lower s rows).prior a b y ∧
        (lower s rows).separate x y

theorem impliesForbid_reverse_eq_forward (a b : H) :
    ImpliesForbid s rows a b .reverse ↔ ImpliesForbid s rows b a .forward :=
  Iff.rfl

theorem impliesForbid_joint_symm (a b : H) :
    ImpliesForbid s rows a b .joint ↔ ImpliesForbid s rows b a .joint := by
  constructor <;> rintro ⟨x, y, hx, hy, sep⟩ <;>
    exact ⟨x, y, inInterval_symm.mp hx, inInterval_symm.mp hy, sep⟩

theorem forbids_implies {a b : H} {p : Position} (h : Forbids s rows a b p) :
    ImpliesForbid s rows a b p := by
  cases p with
  | forward => exact .one ((forbids_forward_iff s rows a b).mp h)
  | reverse => exact .one ((forbids_reverse_iff s rows a b).mp h)
  | joint =>
    rcases (forbids_joint_iff s rows a b).mp h with h | h
    · exact ⟨a, b, inInterval_left _ a b, inInterval_right _ a b, h⟩
    · exact ⟨b, a, inInterval_right _ a b, inInterval_left _ a b, h⟩

private theorem prior_path_before {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies s rows owner q) {x y : H} (path : Path (lower s rows).prior x y) :
    owner x = owner y ∨ Before (owner x) (owner y) q := by
  have acc := (lower_iff s rows owner q).mpr sat
  rcases Grouping.map_path owner path with eq | qpath
  · exact .inl eq
  · exact .inr (qpath.implies (t := fun u v => Before u v q)
      (fun _ _ _ => Selection.transitive nd) acc.2.2)

private theorem prior_weak_before {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies s rows owner q) {x y : H} (path : Weak (lower s rows).prior x y) :
    owner x = owner y ∨ Before (owner x) (owner y) q :=
  path.elim (fun eq => .inl (congrArg owner eq)) (prior_path_before s rows nd sat)

private theorem inInterval_owner_eq {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies s rows owner q) {a b x : H} (eqab : owner a = owner b)
    (hx : InInterval (lower s rows).prior a b x) : owner x = owner a := by
  have ax : owner a = owner x ∨ Before (owner a) (owner x) q := by
    rcases hx.1 with h | h
    · exact prior_weak_before s rows nd sat h
    · simpa [eqab] using prior_weak_before s rows nd sat h
  have xa : owner x = owner a ∨ Before (owner x) (owner a) q := by
    rcases hx.2 with h | h
    · exact prior_weak_before s rows nd sat h
    · simpa [eqab] using prior_weak_before s rows nd sat h
  rcases ax with h | bax
  · exact h.symm
  · rcases xa with h | bxa
    · exact h
    · exact (before_asymm nd bax bxa).elim

theorem satisfies_not_impliesForbid {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies s rows owner q) {a b : H} {p : Position}
    (atPos : At (owner a) (owner b) q p) : ¬ ImpliesForbid s rows a b p := by
  have acc := (lower_iff s rows owner q).mpr sat
  cases p with
  | forward =>
    intro h
    have ab : Before (owner a) (owner b) q := atPos
    rcases prior_path_before s rows nd sat h with eq | ba
    · rw [eq] at ab; exact before_asymm nd ab ab
    · exact before_asymm nd ab ba
  | reverse =>
    intro h
    have ba : Before (owner b) (owner a) q := atPos
    rcases prior_path_before s rows nd sat h with eq | ab
    · rw [eq] at ba; exact before_asymm nd ba ba
    · exact before_asymm nd ab ba
  | joint =>
    change owner a = owner b at atPos
    rintro ⟨x, y, hx, hy, sep⟩
    have ex := inInterval_owner_eq s rows nd sat atPos hx
    have ey := inInterval_owner_eq s rows nd sat atPos hy
    exact acc.2.1 x y sep (ex.trans ey.symm)

theorem impliesForbid_mono {rows₁ rows₂ : List (Interaction M G)}
    (hPrior : ∀ x y, (lower s rows₁).prior x y → Path (lower s rows₂).prior x y)
    (hSep : ∀ x y, (lower s rows₁).separate x y → (lower s rows₂).separate x y)
    {a b : H} {p : Position} (h : ImpliesForbid s rows₁ a b p) :
    ImpliesForbid s rows₂ a b p := by
  have liftWeak : ∀ {u v}, Weak (lower s rows₁).prior u v → Weak (lower s rows₂).prior u v := by
    intro u v w
    exact w.elim .inl (fun path => .inr (path.lift id hPrior))
  cases p with
  | forward => exact h.lift id hPrior
  | reverse => exact h.lift id hPrior
  | joint =>
    obtain ⟨x, y, hx, hy, sep⟩ := h
    exact ⟨x, y,
      ⟨hx.1.imp liftWeak liftWeak, hx.2.imp liftWeak liftWeak⟩,
      ⟨hy.1.imp liftWeak liftWeak, hy.2.imp liftWeak liftWeak⟩,
      hSep x y sep⟩

theorem lower_sparse_eq :
    lower s (OrderExport.sparse rows) = lower s rows := by
  unfold lower
  congr 1
  · funext a b
    exact propext (or_congr (OrderExport.sparsify s rows a b .before)
      (OrderExport.sparsify s rows b a .after))
  · funext a b
    exact propext (OrderExport.sparsify s rows a b .separate)

theorem impliesForbid_sparse_iff (a b : H) (p : Position) :
    ImpliesForbid s (OrderExport.sparse rows) a b p ↔ ImpliesForbid s rows a b p := by
  cases p <;> simp [ImpliesForbid, lower_sparse_eq]

theorem satisfies_iff_not_forbids (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies s rows owner q ↔
      (∀ a, s.live a = true → owner a ∈ q) ∧
      ∀ a b, s.live a = true → s.live b = true → ∀ p, At (owner a) (owner b) q p →
        ¬ Forbids s rows a b p := by
  constructor
  · intro sat
    exact ⟨sat.1, fun _ _ _ _ _ atPos hf =>
      satisfies_not_impliesForbid s rows nd sat atPos (forbids_implies s rows hf)⟩
  · rintro ⟨active, noForbid⟩
    rw [mask_iff s rows owner nd]
    refine ⟨active, fun a b ha hb p atPos => ?_⟩
    have nf := noForbid a b ha hb p atPos
    unfold Forbids pairMask at nf
    cases p with
    | joint =>
      cases h : (Mask.lower (selected s rows a b)).joint with
      | true => exact h
      | false =>
        exfalso
        apply nf
        simp [Mask.meet, Mask.permits, Mask.swap, h]
    | forward =>
      cases h : (Mask.lower (selected s rows a b)).forward with
      | true => exact h
      | false =>
        exfalso
        apply nf
        simp [Mask.meet, Mask.permits, Mask.swap, h]
    | reverse =>
      cases h : (Mask.lower (selected s rows a b)).reverse with
      | true => exact h
      | false =>
        exfalso
        apply nf
        simp [Mask.meet, Mask.permits, Mask.swap, h]

end RowForbidding

section BlockHelpers

variable {P E : Type}

theorem flatMap_blocks_nodup {q : List P} {blocks : P → List E} {eventOwner : E → P}
    (nd : q.Nodup) (bn : ∀ p ∈ q, (blocks p).Nodup)
    (owned : ∀ p ∈ q, ∀ e ∈ blocks p, eventOwner e = p) :
    (q.flatMap blocks).Nodup := by
  induction q with
  | nil => simp
  | cons p ps ih =>
    obtain ⟨hp, ht⟩ := List.nodup_cons.mp nd
    rw [List.flatMap_cons, List.nodup_append]
    refine ⟨bn p List.mem_cons_self,
      ih ht (fun x hx => bn x (List.mem_cons_of_mem _ hx))
        (fun x hx => owned x (List.mem_cons_of_mem _ hx)), ?_⟩
    intro a ha b hb eq
    subst b
    obtain ⟨p', hp', ha'⟩ := List.mem_flatMap.mp hb
    have e1 := owned p List.mem_cons_self a ha
    have e2 := owned p' (List.mem_cons_of_mem _ hp') a ha'
    exact hp (e1.symm.trans e2 ▸ hp')

theorem before_flatMap_blocks {q : List P} {blocks : P → List E} {eventOwner : E → P}
    (nd : q.Nodup) (owned : ∀ p ∈ q, ∀ e ∈ blocks p, eventOwner e = p)
    {a b : E} (h : Before a b (q.flatMap blocks)) :
    (eventOwner a = eventOwner b ∧ Before a b (blocks (eventOwner a))) ∨
    (eventOwner a ≠ eventOwner b ∧ Before (eventOwner a) (eventOwner b) q) := by
  induction q with
  | nil => exact (ProtectedCut.before_nil a b h).elim
  | cons p ps ih =>
    obtain ⟨hp, ht⟩ := List.nodup_cons.mp nd
    rw [List.flatMap_cons, before_append] at h
    rcases h with inHead | ⟨ha, hb⟩ | inTail
    · obtain ⟨ma, mb⟩ := pair_members inHead
      have ea := owned p List.mem_cons_self a ma
      have eb := owned p List.mem_cons_self b mb
      exact .inl ⟨ea.trans eb.symm, ea.symm ▸ inHead⟩
    · obtain ⟨p', hp', mb⟩ := List.mem_flatMap.mp hb
      have ea := owned p List.mem_cons_self a ha
      have eb := owned p' (List.mem_cons_of_mem _ hp') b mb
      have ne : p ≠ p' := fun eq => hp (eq ▸ hp')
      exact .inr ⟨by rw [ea, eb]; exact ne,
        (before_cons ..).mpr (.inl ⟨ea, eb.symm ▸ hp'⟩)⟩
    · rcases ih ht (fun x hx => owned x (List.mem_cons_of_mem _ hx)) inTail with
        same | ⟨ne, prev⟩
      · exact .inl same
      · exact .inr ⟨ne, (before_cons ..).mpr (.inr prev)⟩

private theorem list_pairwise_before (xs : List E) :
    xs.Pairwise (fun x y => Before x y xs) := by
  induction xs with
  | nil => simp
  | cons x xs ih =>
    rw [List.pairwise_cons]
    exact ⟨fun y hy => (before_cons ..).mpr (.inl ⟨rfl, hy⟩),
      ih.imp fun h => (before_cons ..).mpr (.inr h)⟩

end BlockHelpers

section FootprintBridge

variable {H M G E K V T P : Type} [LE T]

/-- Physical footprint execution model for a supplier on a sample of live calls.
    Events carry store footprints, local step semantics, and physical timestamps.
    Each live call owns a duplicate-free list of primitive events completing by
    its native publication stamp. `jointOrder` records the required intra-owner
    ordering of interfering events from distinct calls sharing one atomic owner
    (defaulting to strict chronological stamp order). -/
structure FootprintModel (H M G E K V T : Type) [LE T] where
  sample : Sample H M G
  R : E → K → Prop
  W : E → K → Prop
  step : Step E K V
  locality : ∀ e, Local (R e) (W e) (step e)
  phys : List E
  physNodup : phys.Nodup
  stamp : E → T
  chronological : phys.Pairwise (fun a b => stamp a ≤ stamp b)
  callEvents : H → List E
  eventCall : E → H
  callOwned : ∀ h, sample.live h = true → ∀ e ∈ callEvents h, eventCall e = h
  callNodup : ∀ h, sample.live h = true → (callEvents h).Nodup
  inventory : ∀ e, e ∈ phys ↔ ∃ h, sample.live h = true ∧ e ∈ callEvents h
  callPublish : H → T
  callDeadline : ∀ h, sample.live h = true → ∀ e ∈ callEvents h, stamp e ≤ callPublish h
  callInternal : ∀ h, sample.live h = true →
    (callEvents h).Pairwise (fun a b => Interferes R W a b → ¬ stamp b ≤ stamp a)
  jointOrder : E → E → Prop := fun a b => ¬ stamp b ≤ stamp a

namespace FootprintModel

/-- Whether the supplier's footprints and timestamps support placing two
    distinct live calls `ha` and `hb` in position `p`. -/
def Supports (m : FootprintModel H M G E K V T) (ha hb : H) : Position → Prop
  | .forward =>
      ∀ a ∈ m.callEvents ha, ∀ b ∈ m.callEvents hb, Interferes m.R m.W a b →
        ¬ m.stamp b ≤ m.stamp a ∧ m.callPublish ha ≤ m.callPublish hb
  | .reverse =>
      ∀ a ∈ m.callEvents ha, ∀ b ∈ m.callEvents hb, Interferes m.R m.W a b →
        ¬ m.stamp a ≤ m.stamp b ∧ m.callPublish hb ≤ m.callPublish ha
  | .joint =>
      ∀ a ∈ m.callEvents ha, ∀ b ∈ m.callEvents hb, Interferes m.R m.W a b →
        (m.jointOrder a b ∨ m.jointOrder b a) ∧
        (m.jointOrder a b → ¬ m.stamp b ≤ m.stamp a) ∧
        (m.jointOrder b a → ¬ m.stamp a ≤ m.stamp b)

theorem supports_reverse_iff (m : FootprintModel H M G E K V T) (ha hb : H) :
    m.Supports ha hb .reverse ↔ m.Supports hb ha .forward := by
  constructor
  · intro h b hb' a ha' dep
    exact h a ha' b hb' dep.symm
  · intro h a ha' b hb' dep
    exact h b hb' a ha' dep.symm

theorem supports_joint_symm (m : FootprintModel H M G E K V T) (ha hb : H) :
    m.Supports ha hb .joint ↔ m.Supports hb ha .joint := by
  constructor
  · intro h b hb' a ha' dep
    obtain ⟨disj, ab, ba⟩ := h a ha' b hb' dep.symm
    exact ⟨disj.symm, ba, ab⟩
  · intro h a ha' b hb' dep
    obtain ⟨disj, ba, ab⟩ := h b hb' a ha' dep.symm
    exact ⟨disj.symm, ab, ba⟩

/-- A placement `(owner, q)` is footprint-supported when every distinct pair of
    live calls lands in a position permitted by `m.Supports`. -/
def PlacementSupported (m : FootprintModel H M G E K V T) (owner : H → P) (q : List P) : Prop :=
  ∀ ha hb, m.sample.live ha = true → m.sample.live hb = true → ha ≠ hb →
    ∀ p : Position, At (owner ha) (owner hb) q p → m.Supports ha hb p

/-- Supplier soundness: the rows forbid (directly or via a clause chain) every
    placement position between distinct live calls that the footprints cannot
    support. -/
def RowsCoverFootprints [DecidableEq M] [DecidableEq H]
    (m : FootprintModel H M G E K V T) (rows : List (Interaction M G)) : Prop :=
  ∀ ha hb, m.sample.live ha = true → m.sample.live hb = true → ha ≠ hb →
    ∀ p : Position, ¬ m.Supports ha hb p → ImpliesForbid m.sample rows ha hb p

/-- Direct-row supplier soundness: every unsupported position is forbidden
    directly by a matching row. -/
def DirectRowsCoverFootprints [DecidableEq M] [DecidableEq H]
    (m : FootprintModel H M G E K V T) (rows : List (Interaction M G)) : Prop :=
  ∀ ha hb, m.sample.live ha = true → m.sample.live hb = true → ha ≠ hb →
    ∀ p : Position, ¬ m.Supports ha hb p → Forbids m.sample rows ha hb p

theorem DirectRowsCoverFootprints.toRowsCover [DecidableEq M] [DecidableEq H]
    {m : FootprintModel H M G E K V T} {rows : List (Interaction M G)}
    (h : m.DirectRowsCoverFootprints rows) : m.RowsCoverFootprints rows :=
  fun ha hb la lb ne p unsup => forbids_implies m.sample rows (h ha hb la lb ne p unsup)

theorem rows_support_placement [DecidableEq M] [DecidableEq H]
    {m : FootprintModel H M G E K V T} {rows : List (Interaction M G)}
    (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q) :
    m.PlacementSupported owner q := by
  intro ha hb la lb ne p atPos
  apply Classical.byContradiction
  intro unsup
  exact satisfies_not_impliesForbid m.sample rows nd sat atPos (cover ha hb la lb ne p unsup)

theorem rowsCoverFootprints_mono [DecidableEq M] [DecidableEq H]
    {m : FootprintModel H M G E K V T} {rows₁ rows₂ : List (Interaction M G)}
    (strengthen : ∀ a b p, ImpliesForbid m.sample rows₁ a b p → ImpliesForbid m.sample rows₂ a b p)
    (cover : m.RowsCoverFootprints rows₁) : m.RowsCoverFootprints rows₂ :=
  fun ha hb la lb ne p unsup => strengthen ha hb p (cover ha hb la lb ne p unsup)

theorem rows_cover_sparse_iff [DecidableEq M] [DecidableEq H]
    (m : FootprintModel H M G E K V T) (rows : List (Interaction M G)) :
    m.RowsCoverFootprints (OrderExport.sparse rows) ↔ m.RowsCoverFootprints rows := by
  simp only [RowsCoverFootprints, impliesForbid_sparse_iff]

/-- Owner-level atomic realization of a placement `(owner, q)`. -/
structure Realization (m : FootprintModel H M G E K V T) (owner : H → P) (q : List P) where
  blocks : P → List E
  blocksNodup : ∀ p ∈ q, (blocks p).Nodup
  blocksMem : ∀ p ∈ q, ∀ e, e ∈ blocks p ↔
    ∃ h, m.sample.live h = true ∧ owner h = p ∧ e ∈ m.callEvents h
  withinCall : ∀ p ∈ q, ∀ a b, Before a b (blocks p) →
    m.eventCall a = m.eventCall b → Interferes m.R m.W a b → ¬ m.stamp b ≤ m.stamp a
  withinOwner : ∀ p ∈ q, ∀ a b, Before a b (blocks p) →
    m.eventCall a ≠ m.eventCall b → Interferes m.R m.W a b → m.jointOrder a b
  publication : P → T
  recordOwner : K → Option P
  records : ∀ e ∈ m.phys, ∀ k, m.W e k →
    recordOwner k = none ∨ recordOwner k = some (owner (m.eventCall e))
  method : P → Store K V → Option (Store K V)
  cert : ∀ p ∈ q, ∀ s, run m.step (blocks p) s = method p s

theorem Realization.owned {m : FootprintModel H M G E K V T} {owner : H → P} {q : List P}
    (real : m.Realization owner q) {p : P} (hp : p ∈ q) {e : E} (he : e ∈ real.blocks p) :
    owner (m.eventCall e) = p := by
  obtain ⟨h, hl, rfl, mem⟩ := (real.blocksMem p hp e).mp he
  rw [m.callOwned h hl e mem]

theorem Realization.refNodup {m : FootprintModel H M G E K V T} {owner : H → P} {q : List P}
    (real : m.Realization owner q) (nd : q.Nodup) : (q.flatMap real.blocks).Nodup :=
  flatMap_blocks_nodup nd real.blocksNodup (fun _ hp _ he => real.owned hp he)

theorem Realization.refInventory {m : FootprintModel H M G E K V T} {owner : H → P} {q : List P}
    (real : m.Realization owner q) (covered : ∀ h, m.sample.live h = true → owner h ∈ q)
    (e : E) : e ∈ q.flatMap real.blocks ↔ e ∈ m.phys := by
  rw [List.mem_flatMap, m.inventory]
  constructor
  · rintro ⟨p, hp, he⟩
    obtain ⟨h, hl, _, mem⟩ := (real.blocksMem p hp e).mp he
    exact ⟨h, hl, mem⟩
  · rintro ⟨h, hl, mem⟩
    exact ⟨owner h, covered h hl, (real.blocksMem _ (covered h hl) e).mpr ⟨h, hl, rfl, mem⟩⟩

/-- Core timing lemma: any placement satisfying rows that cover footprints has
    strict physical stamp ordering on every interfering reference pair, and
    native-publication monotonicity across distinct owners. -/
theorem timing_from_rows [DecidableEq M] [DecidableEq H]
    (m : FootprintModel H M G E K V T) {rows : List (Interaction M G)}
    (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q) :
    (q.flatMap real.blocks).Pairwise (fun a b => Interferes m.R m.W a b →
      ¬ m.stamp b ≤ m.stamp a ∧
      (owner (m.eventCall a) ≠ owner (m.eventCall b) →
        m.callPublish (m.eventCall a) ≤ m.callPublish (m.eventCall b))) := by
  apply List.pairwise_of_forall_sublist
  intro a b sub dep
  have hab : Before a b (q.flatMap real.blocks) := (list_pairwise_before _).forall_sublist sub
  have ma := (real.refInventory sat.1 a).mp (pair_members hab).1
  have mb := (real.refInventory sat.1 b).mp (pair_members hab).2
  obtain ⟨ha, la, memA⟩ := (m.inventory a).mp ma
  obtain ⟨hb, lb, memB⟩ := (m.inventory b).mp mb
  have ca : m.eventCall a = ha := m.callOwned ha la a memA
  have cb : m.eventCall b = hb := m.callOwned hb lb b memB
  rcases before_flatMap_blocks nd (fun _ hp _ he => real.owned hp he) hab with
    ⟨sameOwner, inBlock⟩ | ⟨diffOwner, ordOwners⟩
  · refine ⟨?_, fun ne => (ne sameOwner).elim⟩
    have hp : owner (m.eventCall a) ∈ q := ca.symm ▸ sat.1 ha la
    by_cases sameCall : m.eventCall a = m.eventCall b
    · exact real.withinCall _ hp a b inBlock sameCall dep
    · have neCall : ha ≠ hb := by rwa [← ca, ← cb]
      have atJoint : At (owner ha) (owner hb) q .joint := by
        change owner ha = owner hb; rwa [← ca, ← cb]
      have sup : m.Supports ha hb .joint :=
        Classical.byContradiction fun unsup =>
          satisfies_not_impliesForbid m.sample rows nd sat atJoint
            (cover ha hb la lb neCall .joint unsup)
      exact (sup a memA b memB dep).2.1 (real.withinOwner _ hp a b inBlock sameCall dep)
  · have neCall : ha ≠ hb := by
      intro eq; apply diffOwner; rw [ca, cb, eq]
    have atFwd : At (owner ha) (owner hb) q .forward := by
      change Before (owner ha) (owner hb) q; rwa [← ca, ← cb]
    have sup : m.Supports ha hb .forward :=
      Classical.byContradiction fun unsup =>
        satisfies_not_impliesForbid m.sample rows nd sat atFwd
          (cover ha hb la lb neCall .forward unsup)
    have ⟨strictStamp, pubOrder⟩ := sup a memA b memB dep
    exact ⟨strictStamp, fun _ => by rw [ca, cb]; exact pubOrder⟩

/-- **Bridge Theorem (Native Publication).**
    If the supplier's rows forbid every placement position its footprints cannot
    support, then any placement satisfying those rows (with owner publication
    matching call publication) publishes atomically at every physical cut. -/
theorem rows_publish_atomically [DecidableEq M] [DecidableEq H] [DecidableEq E] [DecidableLE T]
    (m : FootprintModel H M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q)
    (nativePub : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (cut : T) (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t) :
    ∃ atomic, run real.method (q.filter (fun o => decide (real.publication o ≤ cut))) s = some atomic ∧
      Agree (Observed real.recordOwner (q.filter (fun o => decide (real.publication o ≤ cut)))) t atomic := by
  have base := m.timing_from_rows cover nd sat real
  have timing : (q.flatMap real.blocks).Pairwise (fun a b => Interferes m.R m.W a b →
      ¬ m.stamp b ≤ m.stamp a ∧
        real.publication (owner (m.eventCall a)) ≤ real.publication (owner (m.eventCall b))) := by
    apply base.imp_of_mem
    intro a b ha hb h dep
    obtain ⟨strict, pub⟩ := h dep
    refine ⟨strict, ?_⟩
    by_cases same : owner (m.eventCall a) = owner (m.eventCall b)
    · rw [same]; exact refl _
    · obtain ⟨ca, la, memA⟩ := (m.inventory a).mp ((real.refInventory sat.1 a).mp ha)
      obtain ⟨cb, lb, memB⟩ := (m.inventory b).mp ((real.refInventory sat.1 b).mp hb)
      have ea : m.eventCall a = ca := m.callOwned ca la a memA
      have eb : m.eventCall b = cb := m.callOwned cb lb b memB
      have hpub := pub same
      rw [ea, eb] at hpub ⊢
      rw [nativePub ca la, nativePub cb lb]
      exact hpub
  have deadline : ∀ e ∈ q.flatMap real.blocks, m.stamp e ≤ real.publication (owner (m.eventCall e)) := by
    intro e he
    obtain ⟨h, lh, mem⟩ := (m.inventory e).mp ((real.refInventory sat.1 e).mp he)
    rw [m.callOwned h lh e mem, nativePub h lh]
    exact m.callDeadline h lh e mem
  exact ProtectedCut.constraints_establish_atomicity trans m.locality q real.blocks
    (owner ∘ m.eventCall) m.phys m.stamp real.publication cut
    (real.refNodup nd) m.physNodup (real.refInventory sat.1)
    m.chronological timing deadline
    (fun _ hp _ he => real.owned hp he)
    real.recordOwner
    (fun e he => real.records e ((real.refInventory sat.1 e).mp he))
    real.method real.cert s t ran

/-- **Public Visibility Deduction.**
    On a total timestamp order, whenever two interfering calls are placed in
    distinct owners under rows that cover the footprints, the rows themselves
    publicly forbid the reverse order. An enclosing parent can therefore enforce
    publication visibility purely from the public rows without inspecting `R, W`. -/
theorem interfering_implies_reverse_forbidden [DecidableEq M] [DecidableEq H]
    (m : FootprintModel H M G E K V T)
    (total : ∀ x y : T, x ≤ y ∨ y ≤ x)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    {ha hb : H} (la : m.sample.live ha = true) (lb : m.sample.live hb = true)
    (ord : Before (owner ha) (owner hb) q)
    {a b : E} (ma : a ∈ m.callEvents ha) (mb : b ∈ m.callEvents hb)
    (dep : Interferes m.R m.W a b) :
    ImpliesForbid m.sample rows ha hb .reverse := by
  have neOwner : owner ha ≠ owner hb := fun eq => before_asymm nd (eq ▸ ord) (eq ▸ ord)
  have neCall : ha ≠ hb := fun eq => neOwner (congrArg owner eq)
  have supFwd : m.Supports ha hb .forward :=
    Classical.byContradiction fun unsup =>
      satisfies_not_impliesForbid m.sample rows nd sat (p := .forward) ord
        (cover ha hb la lb neCall .forward unsup)
  have strict : ¬ m.stamp b ≤ m.stamp a := (supFwd a ma b mb dep).1
  have leAB : m.stamp a ≤ m.stamp b := (total _ _).resolve_right strict
  apply cover ha hb la lb neCall .reverse
  intro supRev
  exact (supRev a ma b mb dep).1 leAB

/-- **Bridge Theorem (Enclosing / Delayed Owner Publication).**
    An enclosing parent may delay an owner's publication past its constituent
    calls' native publications, provided it respects the purely public visibility
    rule on pairs ordered by the rows (no footprint inspection required).
    Independent / conflict-free owners remain free to publish out of order. -/
theorem rows_publish_atomically_enclosing [DecidableEq M] [DecidableEq H] [DecidableEq E] [DecidableLE T]
    (m : FootprintModel H M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    (total : ∀ x y : T, x ≤ y ∨ y ≤ x)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q)
    (enclose : ∀ h, m.sample.live h = true → m.callPublish h ≤ real.publication (owner h))
    (visible : ∀ ha hb, m.sample.live ha = true → m.sample.live hb = true →
      ha ≠ hb → owner ha ≠ owner hb →
      ImpliesForbid m.sample rows ha hb .reverse →
      real.publication (owner ha) ≤ real.publication (owner hb))
    (cut : T) (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t) :
    ∃ atomic, run real.method (q.filter (fun o => decide (real.publication o ≤ cut))) s = some atomic ∧
      Agree (Observed real.recordOwner (q.filter (fun o => decide (real.publication o ≤ cut)))) t atomic := by
  have base := m.timing_from_rows cover nd sat real
  have timing : (q.flatMap real.blocks).Pairwise (fun a b => Interferes m.R m.W a b →
      ¬ m.stamp b ≤ m.stamp a ∧
        real.publication (owner (m.eventCall a)) ≤ real.publication (owner (m.eventCall b))) := by
    apply List.pairwise_of_forall_sublist
    intro a b sub dep
    have hab : Before a b (q.flatMap real.blocks) := (list_pairwise_before _).forall_sublist sub
    have strict := (base.forall_sublist sub dep).1
    refine ⟨strict, ?_⟩
    by_cases same : owner (m.eventCall a) = owner (m.eventCall b)
    · rw [same]; exact refl _
    · rcases before_flatMap_blocks nd (fun _ hp _ he => real.owned hp he) hab with
        ⟨eq, _⟩ | ⟨_, ord⟩
      · exact (same eq).elim
      · obtain ⟨ha, la, ma⟩ := (m.inventory a).mp ((real.refInventory sat.1 a).mp (pair_members hab).1)
        obtain ⟨hb, lb, mb⟩ := (m.inventory b).mp ((real.refInventory sat.1 b).mp (pair_members hab).2)
        have ca : m.eventCall a = ha := m.callOwned ha la a ma
        have cb : m.eventCall b = hb := m.callOwned hb lb b mb
        rw [ca, cb] at same ord ⊢
        have neCall : ha ≠ hb := fun eq => same (congrArg owner eq)
        have revForb := m.interfering_implies_reverse_forbidden total cover nd sat la lb ord ma mb dep
        exact visible ha hb la lb neCall same revForb
  have deadline : ∀ e ∈ q.flatMap real.blocks, m.stamp e ≤ real.publication (owner (m.eventCall e)) := by
    intro e he
    obtain ⟨h, lh, mem⟩ := (m.inventory e).mp ((real.refInventory sat.1 e).mp he)
    rw [m.callOwned h lh e mem]
    exact trans (m.callDeadline h lh e mem) (enclose h lh)
  exact ProtectedCut.constraints_establish_atomicity trans m.locality q real.blocks
    (owner ∘ m.eventCall) m.phys m.stamp real.publication cut
    (real.refNodup nd) m.physNodup (real.refInventory sat.1)
    m.chronological timing deadline
    (fun _ hp _ he => real.owned hp he)
    real.recordOwner
    (fun e he => real.records e ((real.refInventory sat.1 e).mp he))
    real.method real.cert s t ran

/-- Constructive owner blocks: filter the physical trace to each owner's events. -/
def physBlock [DecidableEq P] (m : FootprintModel H M G E K V T)
    (owner : H → P) (p : P) : List E :=
  m.phys.filter (fun e => decide (owner (m.eventCall e) = p))

/-- Constructive realization using `physBlock` when `m.jointOrder` is the
    default strict chronological stamp order (`¬ stamp b ≤ stamp a`). -/
def physRealization [DecidableEq M] [DecidableEq H] [DecidableEq E] [DecidableEq P]
    (m : FootprintModel H M G E K V T)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    (defaultJoint : ∀ a b, m.jointOrder a b ↔ ¬ m.stamp b ≤ m.stamp a)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (publication : P → T) (recordOwner : K → Option P)
    (records : ∀ e ∈ m.phys, ∀ k, m.W e k →
      recordOwner k = none ∨ recordOwner k = some (owner (m.eventCall e))) :
    m.Realization owner q where
  blocks := m.physBlock owner
  blocksNodup _ _ := m.physNodup.filter _
  blocksMem p _ e := by
    simp only [physBlock, List.mem_filter, decide_eq_true_eq, m.inventory]
    constructor
    · rintro ⟨⟨h, hl, mem⟩, eq⟩
      rw [m.callOwned h hl e mem] at eq
      exact ⟨h, hl, eq, mem⟩
    · rintro ⟨h, hl, eq, mem⟩
      exact ⟨⟨h, hl, mem⟩, by rw [m.callOwned h hl e mem, eq]⟩
  withinCall _ _ a b hab same dep := by
    have physAB : Before a b m.phys := (before_filter _ a b m.phys).mp hab |>.2.2
    have leAB : m.stamp a ≤ m.stamp b :=
      pairwise_at (fun x y => m.stamp x ≤ m.stamp y) m.chronological physAB
    have neAB : a ≠ b := fun eq => before_asymm m.physNodup (eq ▸ physAB) (eq ▸ physAB)
    obtain ⟨ha, la, ma⟩ := (m.inventory a).mp (pair_members physAB).1
    obtain ⟨hb, lb, mb⟩ := (m.inventory b).mp (pair_members physAB).2
    have hEq : ha = hb := (m.callOwned ha la a ma).symm.trans (same.trans (m.callOwned hb lb b mb))
    subst hEq
    rcases before_total neAB ma mb with cab | cba
    · exact pairwise_at _ (m.callInternal ha la) cab dep
    · exact False.elim (pairwise_at _ (m.callInternal ha la) cba dep.symm leAB)
  withinOwner p _ a b hab diff dep := by
    have ⟨fa, fb, physAB⟩ := (before_filter _ a b m.phys).mp hab
    have leAB : m.stamp a ≤ m.stamp b :=
      pairwise_at (fun x y => m.stamp x ≤ m.stamp y) m.chronological physAB
    obtain ⟨ha, la, ma⟩ := (m.inventory a).mp (pair_members physAB).1
    obtain ⟨hb, lb, mb⟩ := (m.inventory b).mp (pair_members physAB).2
    have ca := m.callOwned ha la a ma
    have cb := m.callOwned hb lb b mb
    have neCall : ha ≠ hb := by rwa [← ca, ← cb]
    have sameOwn : owner ha = owner hb := by
      have ea : owner (m.eventCall a) = p := of_decide_eq_true fa
      have eb : owner (m.eventCall b) = p := of_decide_eq_true fb
      rw [ca] at ea; rw [cb] at eb; exact ea.trans eb.symm
    have sup : m.Supports ha hb .joint :=
      Classical.byContradiction fun unsup =>
        satisfies_not_impliesForbid m.sample rows nd sat (p := .joint) sameOwn
          (cover ha hb la lb neCall .joint unsup)
    have ⟨either, _, _⟩ := sup a ma b mb dep
    rw [defaultJoint]
    rcases either with h | h
    · exact (defaultJoint a b).mp h
    · exact False.elim (((defaultJoint b a).mp h) leAB)
  publication := publication
  recordOwner := recordOwner
  records := records
  method p s := run m.step (m.physBlock owner p) s
  cert _ _ _ := rfl

/-- Zero-boilerplate constructive bridge theorem: any placement satisfying rows
    that cover the footprints publishes atomically under `physBlock`. -/
theorem rows_publish_atomically_physical
    [DecidableEq M] [DecidableEq H] [DecidableEq E] [DecidableEq P] [DecidableLE T]
    (m : FootprintModel H M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    (defaultJoint : ∀ a b, m.jointOrder a b ↔ ¬ m.stamp b ≤ m.stamp a)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (publication : P → T)
    (nativePub : ∀ h, m.sample.live h = true → publication (owner h) = m.callPublish h)
    (recordOwner : K → Option P)
    (records : ∀ e ∈ m.phys, ∀ k, m.W e k →
      recordOwner k = none ∨ recordOwner k = some (owner (m.eventCall e)))
    (cut : T) (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t) :
    ∃ atomic, run (fun p st => run m.step (m.physBlock owner p) st)
        (q.filter (fun o => decide (publication o ≤ cut))) s = some atomic ∧
      Agree (Observed recordOwner (q.filter (fun o => decide (publication o ≤ cut)))) t atomic :=
  m.rows_publish_atomically refl trans cover nd sat
    (m.physRealization cover defaultJoint nd sat publication recordOwner records)
    nativePub cut s t ran

end FootprintModel

/-- **PrincipalSource Bridge.**
    On `CutTime` (lexicographic `(cycle, phase)` stamps), a placement satisfying
    rows that cover the footprints directly establishes `PrincipalSource.Feasible`
    on `PrincipalSource.extensionalFootprints`. -/
theorem rows_establish_feasible [DecidableEq M] [DecidableEq H] [DecidableEq E]
    (m : FootprintModel H M G E K V CutTime)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q)
    (indices : E → Nat) (launch pubId : P → Nat)
    (binding : PrincipalSource.Valuation)
    (stampEq : ∀ e ∈ m.phys, binding (indices e) = (m.stamp e).toTime)
    (pubEq : ∀ p ∈ q, binding (pubId p) = (real.publication p).toTime)
    (nativePub : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (launched : ∀ e ∈ m.phys,
      PrincipalSource.Weak (binding (launch (owner (m.eventCall e)))) (binding (indices e))) :
    PrincipalSource.Feasible
      (PrincipalSource.extensionalFootprints indices launch pubId (owner ∘ m.eventCall) m.R m.W)
      (q.flatMap real.blocks) binding := by
  rw [PrincipalSource.ordered_iff]
  have base := m.timing_from_rows cover nd sat real
  constructor
  · intro e he
    have mp := (real.refInventory sat.1 e).mp he
    obtain ⟨h, lh, mem⟩ := (m.inventory e).mp mp
    have ce : m.eventCall e = h := m.callOwned h lh e mem
    have hp : owner (m.eventCall e) ∈ q := ce.symm ▸ sat.1 h lh
    refine ⟨launched e mp, ?_⟩
    change PrincipalSource.Weak (binding (indices e)) (binding (pubId (owner (m.eventCall e))))
    rw [stampEq e mp, pubEq _ hp, ← CutTime.le_iff_weak, ce, nativePub h lh]
    exact m.callDeadline h lh e mem
  · apply base.imp_of_mem
    intro a b ha hb h conf
    have dep : Interferes m.R m.W a b := (PrincipalSource.extensional_conflict ..).mp conf
    have mpa := (real.refInventory sat.1 a).mp ha
    have mpb := (real.refInventory sat.1 b).mp hb
    obtain ⟨ca, la, memA⟩ := (m.inventory a).mp mpa
    obtain ⟨cb, lb, memB⟩ := (m.inventory b).mp mpb
    have ea := m.callOwned ca la a memA
    have eb := m.callOwned cb lb b memB
    have hpa : owner (m.eventCall a) ∈ q := ea.symm ▸ sat.1 ca la
    have hpb : owner (m.eventCall b) ∈ q := eb.symm ▸ sat.1 cb lb
    obtain ⟨strict, pub⟩ := h dep
    change PrincipalSource.Strict (binding (indices a)) (binding (indices b)) ∧
      PrincipalSource.Weak (binding (pubId (owner (m.eventCall a))))
        (binding (pubId (owner (m.eventCall b))))
    rw [stampEq a mpa, stampEq b mpb, pubEq _ hpa, pubEq _ hpb,
      ← CutTime.not_le_iff_strict, ← CutTime.le_iff_weak]
    refine ⟨strict, ?_⟩
    by_cases same : owner (m.eventCall a) = owner (m.eventCall b)
    · rw [same]; exact CutTime.le_refl _
    · have hpub := pub same
      rw [ea, eb] at hpub ⊢
      rw [nativePub ca la, nativePub cb lb]
      exact hpub

/-- **Source-Specialized Bridge Theorem.**
    Combines `rows_establish_feasible` with `ProtectedCut.source_constraints_atomicity`. -/
theorem rows_source_atomicity [DecidableEq M] [DecidableEq H] [DecidableEq E]
    (m : FootprintModel H M G E K V CutTime)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q)
    (indices : E → Nat) (launch pubId : P → Nat)
    (binding : PrincipalSource.Valuation) (cut : Lexicographic.Time)
    (stampEq : ∀ e ∈ m.phys, binding (indices e) = (m.stamp e).toTime)
    (pubEq : ∀ p ∈ q, binding (pubId p) = (real.publication p).toTime)
    (nativePub : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (launched : ∀ e ∈ m.phys,
      PrincipalSource.Weak (binding (launch (owner (m.eventCall e)))) (binding (indices e)))
    (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => ProtectedCut.dueTime (binding (indices e)) cut)) s = some t) :
    ∃ atomic, run real.method (q.filter (fun o => ProtectedCut.dueTime (binding (pubId o)) cut)) s = some atomic ∧
      Agree (Observed real.recordOwner (q.filter (fun o => ProtectedCut.dueTime (binding (pubId o)) cut))) t atomic := by
  have feas := rows_establish_feasible m cover nd sat real indices launch pubId binding
    stampEq pubEq nativePub launched
  have chrono : m.phys.Pairwise (fun a b => PrincipalSource.Weak (binding (indices a)) (binding (indices b))) := by
    apply m.chronological.imp_of_mem
    intro a b ha hb h
    rw [stampEq a ha, stampEq b hb, ← CutTime.le_iff_weak]
    exact h
  exact ProtectedCut.source_constraints_atomicity m.locality q real.blocks (owner ∘ m.eventCall)
    m.phys indices launch pubId binding cut
    (real.refNodup nd) m.physNodup (real.refInventory sat.1) chrono feas
    (fun _ hp _ he => real.owned hp he)
    real.recordOwner
    (fun e he => real.records e ((real.refInventory sat.1 e).mp he))
    real.method real.cert s t ran

end FootprintBridge

section OpaqueFootprintBridge

variable {H U M G E K V T P : Type} [LE T]

/-- Physical footprint execution model for an opaque supplier that may also
    execute hidden private operations `U` alongside live public calls `H`. -/
structure OpaqueFootprintModel (H U M G E K V T : Type) [LE T] where
  sample : Sample H M G
  privates : List U
  privatesNodup : privates.Nodup
  R : E → K → Prop
  W : E → K → Prop
  step : Step E K V
  locality : ∀ e, Local (R e) (W e) (step e)
  phys : List E
  physNodup : phys.Nodup
  stamp : E → T
  chronological : phys.Pairwise (fun a b => stamp a ≤ stamp b)
  callEvents : H → List E
  privEvents : U → List E
  eventActor : E → H ⊕ U
  callOwned : ∀ h, sample.live h = true → ∀ e ∈ callEvents h, eventActor e = .inl h
  privOwned : ∀ u ∈ privates, ∀ e ∈ privEvents u, eventActor e = .inr u
  callNodup : ∀ h, sample.live h = true → (callEvents h).Nodup
  privNodup : ∀ u ∈ privates, (privEvents u).Nodup
  inventory : ∀ e, e ∈ phys ↔
    (∃ h, sample.live h = true ∧ e ∈ callEvents h) ∨
    (∃ u ∈ privates, e ∈ privEvents u)
  callPublish : H → T
  privPublish : U → T
  callDeadline : ∀ h, sample.live h = true → ∀ e ∈ callEvents h, stamp e ≤ callPublish h
  privDeadline : ∀ u ∈ privates, ∀ e ∈ privEvents u, stamp e ≤ privPublish u
  callInternal : ∀ h, sample.live h = true →
    (callEvents h).Pairwise (fun a b => Interferes R W a b → ¬ stamp b ≤ stamp a)
  privInternal : ∀ u ∈ privates,
    (privEvents u).Pairwise (fun a b => Interferes R W a b → ¬ stamp b ≤ stamp a)
  jointOrder : E → E → Prop := fun a b => ¬ stamp b ≤ stamp a

namespace OpaqueFootprintModel

def actorActive (m : OpaqueFootprintModel H U M G E K V T) : H ⊕ U → Prop
  | .inl h => m.sample.live h = true
  | .inr u => u ∈ m.privates

def actorEvents (m : OpaqueFootprintModel H U M G E K V T) : H ⊕ U → List E
  | .inl h => m.callEvents h
  | .inr u => m.privEvents u

def actorPublish (m : OpaqueFootprintModel H U M G E K V T) : H ⊕ U → T
  | .inl h => m.callPublish h
  | .inr u => m.privPublish u

/-- Footprint dependency edge between distinct active actors: `y` cannot precede
    `x` without causing either a physical stamp inversion or a publication-cut
    inversion on an interfering pair of events. -/
def fpEdge (m : OpaqueFootprintModel H U M G E K V T) (x y : H ⊕ U) : Prop :=
  x ≠ y ∧ m.actorActive x ∧ m.actorActive y ∧
  ∃ a ∈ m.actorEvents x, ∃ b ∈ m.actorEvents y,
    Interferes m.R m.W a b ∧
    (m.stamp a ≤ m.stamp b ∨ ¬ m.actorPublish y ≤ m.actorPublish x)

/-- Direct private-only dependency edge among hidden supplier operations. -/
def privEdge (m : OpaqueFootprintModel H U M G E K V T) (u v : U) : Prop :=
  m.fpEdge (.inr u) (.inr v)

/-- Whether two live public calls are linked through a purely private chain of
    hidden supplier operations. -/
def PrivBridge (m : OpaqueFootprintModel H U M G E K V T) (ha hb : H) : Prop :=
  ∃ u v, m.fpEdge (.inl ha) (.inr u) ∧ Weak m.privEdge u v ∧ m.fpEdge (.inr v) (.inl hb)

/-- Whether the opaque supplier's footprints (including private operations)
    support placing distinct live public calls `ha` and `hb` in position `p`. -/
def Supports (m : OpaqueFootprintModel H U M G E K V T) (ha hb : H) : Position → Prop
  | .forward => ¬ m.fpEdge (.inl hb) (.inl ha) ∧ ¬ m.PrivBridge hb ha
  | .reverse => ¬ m.fpEdge (.inl ha) (.inl hb) ∧ ¬ m.PrivBridge ha hb
  | .joint =>
      ¬ m.PrivBridge ha hb ∧ ¬ m.PrivBridge hb ha ∧
      ∀ a ∈ m.callEvents ha, ∀ b ∈ m.callEvents hb, Interferes m.R m.W a b →
        (m.jointOrder a b ∨ m.jointOrder b a) ∧
        (m.jointOrder a b → ¬ m.stamp b ≤ m.stamp a) ∧
        (m.jointOrder b a → ¬ m.stamp a ≤ m.stamp b)

def RowsCoverFootprints [DecidableEq M] [DecidableEq H]
    (m : OpaqueFootprintModel H U M G E K V T) (rows : List (Interaction M G)) : Prop :=
  ∀ ha hb, m.sample.live ha = true → m.sample.live hb = true → ha ≠ hb →
    ∀ p : Position, ¬ m.Supports ha hb p → ImpliesForbid m.sample rows ha hb p

def DirectRowsCoverFootprints [DecidableEq M] [DecidableEq H]
    (m : OpaqueFootprintModel H U M G E K V T) (rows : List (Interaction M G)) : Prop :=
  ∀ ha hb, m.sample.live ha = true → m.sample.live hb = true → ha ≠ hb →
    ∀ p : Position, ¬ m.Supports ha hb p → Forbids m.sample rows ha hb p

theorem DirectRowsCoverFootprints.toRowsCover [DecidableEq M] [DecidableEq H]
    {m : OpaqueFootprintModel H U M G E K V T} {rows : List (Interaction M G)}
    (h : m.DirectRowsCoverFootprints rows) : m.RowsCoverFootprints rows :=
  fun ha hb la lb ne p unsup => forbids_implies m.sample rows (h ha hb la lb ne p unsup)

/-- Public-side atomic realization plus atomic operations for private actors. -/
structure Realization (m : OpaqueFootprintModel H U M G E K V T) (owner : H → P) (q : List P) where
  blocks : P → List E
  blocksNodup : ∀ p ∈ q, (blocks p).Nodup
  blocksMem : ∀ p ∈ q, ∀ e, e ∈ blocks p ↔
    ∃ h, m.sample.live h = true ∧ owner h = p ∧ e ∈ m.callEvents h
  withinCall : ∀ p ∈ q, ∀ a b, Before a b (blocks p) →
    m.eventActor a = m.eventActor b → Interferes m.R m.W a b → ¬ m.stamp b ≤ m.stamp a
  withinOwner : ∀ p ∈ q, ∀ a b, Before a b (blocks p) →
    m.eventActor a ≠ m.eventActor b → Interferes m.R m.W a b → m.jointOrder a b
  publication : P → T
  nativePub : ∀ h, m.sample.live h = true → publication (owner h) = m.callPublish h
  recordOwner : K → Option P
  records : ∀ e ∈ m.phys, ∀ k, m.W e k →
    recordOwner k = none ∨ ∃ h, m.eventActor e = .inl h ∧ recordOwner k = some (owner h)
  method : P → Store K V → Option (Store K V)
  cert : ∀ p ∈ q, ∀ s, run m.step (blocks p) s = method p s
  privMethod : U → Store K V → Option (Store K V)
  privCert : ∀ u ∈ m.privates, ∀ s, run m.step (m.privEvents u) s = privMethod u s

def Realization.mixedBlocks {m : OpaqueFootprintModel H U M G E K V T} {owner : H → P} {q : List P}
    (real : m.Realization owner q) : P ⊕ U → List E
  | .inl p => real.blocks p
  | .inr u => m.privEvents u

def Realization.mixedMethod {m : OpaqueFootprintModel H U M G E K V T} {owner : H → P} {q : List P}
    (real : m.Realization owner q) : P ⊕ U → Store K V → Option (Store K V)
  | .inl p => real.method p
  | .inr u => real.privMethod u

def Realization.mixedPublish {m : OpaqueFootprintModel H U M G E K V T} {owner : H → P} {q : List P}
    (real : m.Realization owner q) : P ⊕ U → T
  | .inl p => real.publication p
  | .inr u => m.privPublish u

private theorem full_priv_step {m : OpaqueFootprintModel H U M G E K V T}
    {owner : H → P} {u v : U}
    (e : Grouping.full m.fpEdge owner (.inr u) (.inr v)) : m.privEdge u v :=
  (Grouping.private_edge.mp e).2

/-- Decompose any path in `full m.fpEdge owner` starting at a public owner
    `.inl p` into either a strictly earlier public owner `Before p p' q` (when
    ending at `.inl p'`) or an outgoing edge to a private owner followed by a
    private-only chain (when ending at `.inr v`). -/
private theorem full_path_from_public [DecidableEq M] [DecidableEq H]
    (m : OpaqueFootprintModel H U M G E K V T)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    (noSelfStraddle : ∀ h, m.sample.live h = true → ¬ m.PrivBridge h h)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q) {p : P} {y : P ⊕ U}
    (path : Path (Grouping.full m.fpEdge owner) (.inl p) y) :
    match y with
    | .inl p' => Before p p' q
    | .inr v => ∃ p₀ a u, (p = p₀ ∨ Before p p₀ q) ∧ m.sample.live a = true ∧
        owner a = p₀ ∧ m.fpEdge (.inl a) (.inr u) ∧ Weak m.privEdge u v := by
  classical
  have direct_before {p₁ p₂ : P}
      (e : Grouping.full m.fpEdge owner (.inl p₁) (.inl p₂)) : Before p₁ p₂ q := by
    obtain ⟨ne, a, b, ab, rfl, rfl⟩ := Grouping.public_edge.mp e
    have la : m.sample.live a = true := ab.2.1
    have lb : m.sample.live b = true := ab.2.2.1
    have neCall : a ≠ b := fun eq => ne (congrArg owner eq)
    have forb : ImpliesForbid m.sample rows a b .reverse :=
      cover a b la lb neCall .reverse (fun sup => sup.1 ab)
    rcases before_total ne (sat.1 a la) (sat.1 b lb) with fwd | rev
    · exact fwd
    · exact False.elim (satisfies_not_impliesForbid m.sample rows nd sat (p := .reverse) rev forb)
  have bridge_before {p₁ p₂ : P} {a b : H} {u v : U}
      (la : m.sample.live a = true) (lb : m.sample.live b = true)
      (ea : owner a = p₁) (eb : owner b = p₂)
      (au : m.fpEdge (.inl a) (.inr u)) (uv : Weak m.privEdge u v)
      (vb : m.fpEdge (.inr v) (.inl b)) : Before p₁ p₂ q := by
    have bridge : m.PrivBridge a b := ⟨u, v, au, uv, vb⟩
    have neCall : a ≠ b := fun eq => noSelfStraddle a la (eq ▸ bridge)
    have forbJoint : ImpliesForbid m.sample rows a b .joint :=
      cover a b la lb neCall .joint (fun sup => sup.1 bridge)
    have neOwn : owner a ≠ owner b := fun eq =>
      satisfies_not_impliesForbid m.sample rows nd sat (p := .joint) eq forbJoint
    have forbRev : ImpliesForbid m.sample rows a b .reverse :=
      cover a b la lb neCall .reverse (fun sup => sup.2 bridge)
    rw [← ea, ← eb]
    rcases before_total neOwn (sat.1 a la) (sat.1 b lb) with fwd | rev
    · exact fwd
    · exact False.elim (satisfies_not_impliesForbid m.sample rows nd sat (p := .reverse) rev forbRev)
  induction path with
  | @one y e =>
    cases y with
    | inl p' => exact direct_before e
    | inr v =>
      obtain ⟨a, av, ea⟩ := Grouping.out_edge.mp e
      exact ⟨p, a, v, .inl rfl, av.2.1, ea, av, .inl rfl⟩
  | @snoc mid y _ e ih =>
    cases mid with
    | inl pm =>
      cases y with
      | inl p' => exact Selection.transitive nd ih (direct_before e)
      | inr v =>
        obtain ⟨a, av, ea⟩ := Grouping.out_edge.mp e
        exact ⟨pm, a, v, .inr ih, av.2.1, ea, av, .inl rfl⟩
    | inr um =>
      obtain ⟨p₀, a, u, pp₀, la, ea, au, uum⟩ := ih
      cases y with
      | inl p' =>
        obtain ⟨b, umb, eb⟩ := Grouping.in_edge.mp e
        have p₀p' := bridge_before la umb.2.2.1 ea eb au uum umb
        exact pp₀.elim (fun eq => eq ▸ p₀p') (fun h => Selection.transitive nd h p₀p')
      | inr v =>
        have step : m.privEdge um v := full_priv_step e
        exact ⟨p₀, a, u, pp₀, la, ea, au, uum.join (.inr (.one step))⟩

/-- **Opaque Supplier Bridge Theorem (with Hidden Private Operations `U`).**
    If an opaque supplier's public rows forbid every public placement position
    its footprints (and hidden private operations) cannot support, then for any
    placement `(owner, q)` satisfying the rows, there exists a mixed atomic
    execution order `z : List (P ⊕ U)` extending `q` (`publics z = q`) that
    publishes atomically at every physical cut on all publicly observed records. -/
theorem opaque_rows_publish_atomically
    [DecidableEq M] [DecidableEq H] [DecidableEq E] [DecidableLE T]
    (m : OpaqueFootprintModel H U M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    (privAcyclic : Acyclic m.privEdge)
    (noSelfStraddle : ∀ h, m.sample.live h = true → ¬ m.PrivBridge h h)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q) :
    ∃ z : List (P ⊕ U), z.Nodup ∧ Grouping.publics z = q ∧
      ∀ (cut : T) (s t : Store K V),
        run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t →
        ∃ atomic,
          run real.mixedMethod
            (z.filter (fun o => decide (real.mixedPublish o ≤ cut))) s = some atomic ∧
          Agree (Observed real.recordOwner
            (q.filter (fun o => decide (real.publication o ≤ cut)))) t atomic := by
  let inv : List (P ⊕ U) := q.map Sum.inl ++ m.privates.map Sum.inr
  have scope : ∀ x y, Grouping.full m.fpEdge owner x y → x ∈ inv ∧ y ∈ inv := by
    have memActor : ∀ v : H ⊕ U, m.actorActive v → Grouping.rename owner v ∈ inv := by
      intro v hv
      cases v with
      | inl h => exact List.mem_append_left _ (List.mem_map_of_mem (sat.1 h hv))
      | inr u => exact List.mem_append_right _ (List.mem_map_of_mem hv)
    rintro _ _ ⟨_, a, b, ab, rfl, rfl⟩
    exact ⟨memActor a ab.2.1, memActor b ab.2.2.1⟩
  have compat : Grouping.Compatible q (Grouping.full m.fpEdge owner) :=
    fun _ _ path => m.full_path_from_public cover noSelfStraddle nd sat path
  have acy : Acyclic (Grouping.full m.fpEdge owner) := by
    intro x cycle
    cases x with
    | inl p =>
      have loop := compat p p cycle
      exact before_asymm nd loop loop
    | inr u =>
      have splitPriv : ∀ {v w : U}, Path (Grouping.full m.fpEdge owner) (.inr v) (.inr w) →
          Path m.privEdge v w ∨
          ∃ p, Path (Grouping.full m.fpEdge owner) (.inr v) (.inl p) ∧
               Path (Grouping.full m.fpEdge owner) (.inl p) (.inr w) := by
        intro v w path
        suffices ∀ y (p : Path (Grouping.full m.fpEdge owner) (.inr v) y),
            match y with
            | .inl q' => ∃ q'', Path (Grouping.full m.fpEdge owner) (.inr v) (.inl q'') ∧ q'' = q'
            | .inr w' => Path m.privEdge v w' ∨
                ∃ q', Path (Grouping.full m.fpEdge owner) (.inr v) (.inl q') ∧
                      Path (Grouping.full m.fpEdge owner) (.inl q') (.inr w') from
          this (.inr w) path
        intro y p
        induction p with
        | @one y e =>
          cases y with
          | inl q' => exact ⟨q', .one e, rfl⟩
          | inr w' => exact .inl (.one (full_priv_step e))
        | @snoc mid y prev e ih =>
          cases mid with
          | inl pm =>
            cases y with
            | inl q' => exact ⟨q', prev.snoc e, rfl⟩
            | inr w' => exact .inr ⟨pm, prev, .one e⟩
          | inr um =>
            cases y with
            | inl q' => exact ⟨q', prev.snoc e, rfl⟩
            | inr w' =>
              rcases ih with pp | ⟨q', h1, h2⟩
              · exact .inl (pp.snoc (full_priv_step e))
              · exact .inr ⟨q', h1, h2.snoc e⟩
      rcases splitPriv cycle with privLoop | ⟨p, up, pu⟩
      · exact privAcyclic u privLoop
      · have loop := compat p p (pu.join up)
        exact before_asymm nd loop loop
  have coverInv : ∀ p : P, p ∈ q ↔ Sum.inl p ∈ inv := by
    intro p; simp [inv]
  obtain ⟨z, nz, sameZ, pubZ, respectsZ⟩ :=
    Grouping.fixed_public_order inv scope acy nd coverInv compat
  refine ⟨z, nz, pubZ, fun cut s t ran => ?_⟩
  have zOwned : ∀ x ∈ z, ∀ e ∈ real.mixedBlocks x, Grouping.rename owner (m.eventActor e) = x := by
    intro x hx e he
    cases x with
    | inl p =>
      have hp : p ∈ q := by rw [← pubZ]; exact (Grouping.public_member p z).mpr hx
      obtain ⟨h, lh, rfl, mem⟩ := (real.blocksMem p hp e).mp he
      rw [m.callOwned h lh e mem]; rfl
    | inr u =>
      have hu : u ∈ m.privates := by
        have hmem := (sameZ (.inr u)).mp hx
        simp [inv] at hmem
        exact hmem
      rw [m.privOwned u hu e he]; rfl
  have zBlocksNodup : ∀ x ∈ z, (real.mixedBlocks x).Nodup := by
    intro x hx
    cases x with
    | inl p =>
      have hp : p ∈ q := by rw [← pubZ]; exact (Grouping.public_member p z).mpr hx
      exact real.blocksNodup p hp
    | inr u =>
      have hu : u ∈ m.privates := by
        have hmem := (sameZ (.inr u)).mp hx; simp [inv] at hmem; exact hmem
      exact m.privNodup u hu
  have dr : (z.flatMap real.mixedBlocks).Nodup :=
    flatMap_blocks_nodup nz zBlocksNodup zOwned
  have refInv : ∀ e, e ∈ z.flatMap real.mixedBlocks ↔ e ∈ m.phys := by
    intro e
    rw [List.mem_flatMap, m.inventory]
    constructor
    · rintro ⟨x, hx, he⟩
      cases x with
      | inl p =>
        have hp : p ∈ q := by rw [← pubZ]; exact (Grouping.public_member p z).mpr hx
        obtain ⟨h, lh, _, mem⟩ := (real.blocksMem p hp e).mp he
        exact .inl ⟨h, lh, mem⟩
      | inr u =>
        have hu : u ∈ m.privates := by have h := (sameZ (.inr u)).mp hx; simp [inv] at h; exact h
        exact .inr ⟨u, hu, he⟩
    · rintro (⟨h, lh, mem⟩ | ⟨u, hu, mem⟩)
      · have hp : owner h ∈ q := sat.1 h lh
        exact ⟨.inl (owner h), (sameZ _).mpr (List.mem_append_left _ (List.mem_map_of_mem hp)),
          (real.blocksMem _ hp e).mpr ⟨h, lh, rfl, mem⟩⟩
      · exact ⟨.inr u, (sameZ _).mpr (List.mem_append_right _ (List.mem_map_of_mem hu)), mem⟩
  have timing : (z.flatMap real.mixedBlocks).Pairwise (fun a b => Interferes m.R m.W a b →
      ¬ m.stamp b ≤ m.stamp a ∧
        real.mixedPublish (Grouping.rename owner (m.eventActor a)) ≤
        real.mixedPublish (Grouping.rename owner (m.eventActor b))) := by
    apply List.pairwise_of_forall_sublist
    intro a b sub dep
    have hab : Before a b (z.flatMap real.mixedBlocks) :=
      (list_pairwise_before _).forall_sublist sub
    have ma := (refInv a).mp (pair_members hab).1
    have mb := (refInv b).mp (pair_members hab).2
    have actorInfo : ∀ e ∈ m.phys, m.actorActive (m.eventActor e) ∧
        e ∈ m.actorEvents (m.eventActor e) ∧
        real.mixedPublish (Grouping.rename owner (m.eventActor e)) = m.actorPublish (m.eventActor e) := by
      intro e he
      rcases (m.inventory e).mp he with ⟨h, lh, mem⟩ | ⟨u, hu, mem⟩
      · rw [m.callOwned h lh e mem]
        exact ⟨lh, mem, real.nativePub h lh⟩
      · rw [m.privOwned u hu e mem]
        exact ⟨hu, mem, rfl⟩
    obtain ⟨actA, evA, pubA⟩ := actorInfo a ma
    obtain ⟨actB, evB, pubB⟩ := actorInfo b mb
    rcases before_flatMap_blocks nz zOwned hab with
      ⟨sameX, inBlock⟩ | ⟨diffX, ordX⟩
    · refine ⟨?_, by rw [sameX]; exact refl _⟩
      cases hx : Grouping.rename owner (m.eventActor a) with
      | inl p =>
        have hp : p ∈ q := by
          cases hA : m.eventActor a with
          | inl h =>
            rw [hA] at actA
            have e1 : owner h = p := by simpa [hA, Grouping.rename] using hx
            exact e1 ▸ sat.1 h actA
          | inr u => simp [hA, Grouping.rename] at hx
        rw [hx] at inBlock
        by_cases sameAct : m.eventActor a = m.eventActor b
        · exact real.withinCall p hp a b inBlock sameAct dep
        · cases hA : m.eventActor a with
          | inr u => simp [hA, Grouping.rename] at hx
          | inl ha =>
            cases hB : m.eventActor b with
            | inr u =>
              have hEq : Grouping.rename owner (m.eventActor b) = .inl p := sameX.symm.trans hx
              simp [hB, Grouping.rename] at hEq
            | inl hb =>
              rw [hA] at actA evA; rw [hB] at actB evB
              have neCall : ha ≠ hb := fun eq => sameAct (by rw [hA, hB, eq])
              have sameOwn : owner ha = owner hb := by
                have e1 : owner ha = p := by simpa [hA, Grouping.rename] using hx
                have e2 : owner hb = p := by
                  simpa [hB, Grouping.rename] using sameX.symm.trans hx
                exact e1.trans e2.symm
              have sup : m.Supports ha hb .joint :=
                Classical.byContradiction fun unsup =>
                  satisfies_not_impliesForbid m.sample rows nd sat (p := .joint) sameOwn
                    (cover ha hb actA actB neCall .joint unsup)
              exact (sup.2.2 a evA b evB dep).2.1 (real.withinOwner p hp a b inBlock sameAct dep)
      | inr u =>
        cases hA : m.eventActor a with
        | inl h => simp [hA, Grouping.rename] at hx
        | inr ua =>
          have hua : ua = u := by simpa [hA, Grouping.rename] using hx
          subst hua
          rw [hA] at actA
          rw [hx] at inBlock
          exact pairwise_at _ (m.privInternal ua actA) inBlock dep
    · have neAct : m.eventActor b ≠ m.eventActor a :=
        fun eq => diffX (congrArg (Grouping.rename owner) eq).symm
      have noBack : ¬ m.fpEdge (m.eventActor b) (m.eventActor a) := by
        intro back
        have fullBack : Grouping.full m.fpEdge owner
            (Grouping.rename owner (m.eventActor b))
            (Grouping.rename owner (m.eventActor a)) :=
          ⟨Ne.symm diffX, m.eventActor b, m.eventActor a, back, rfl, rfl⟩
        exact before_asymm nz ordX (respectsZ _ _ fullBack)
      have notOr : ¬ (m.stamp b ≤ m.stamp a ∨ ¬ m.actorPublish (m.eventActor a) ≤ m.actorPublish (m.eventActor b)) :=
        fun h => noBack ⟨neAct, actB, actA, b, evB, a, evA, dep.symm, h⟩
      rw [pubA, pubB]
      exact ⟨fun h => notOr (.inl h), Classical.byContradiction fun h => notOr (.inr h)⟩
  have deadline : ∀ e ∈ z.flatMap real.mixedBlocks,
      m.stamp e ≤ real.mixedPublish (Grouping.rename owner (m.eventActor e)) := by
    intro e he
    rcases (m.inventory e).mp ((refInv e).mp he) with ⟨h, lh, mem⟩ | ⟨u, hu, mem⟩
    · rw [m.callOwned h lh e mem]
      change m.stamp e ≤ real.publication (owner h)
      rw [real.nativePub h lh]
      exact m.callDeadline h lh e mem
    · rw [m.privOwned u hu e mem]
      exact m.privDeadline u hu e mem
  let mixedRec : K → Option (P ⊕ U) := fun k => (real.recordOwner k).map Sum.inl
  have mixedRecords : ∀ e ∈ z.flatMap real.mixedBlocks, ∀ k, m.W e k →
      mixedRec k = none ∨ mixedRec k = some (Grouping.rename owner (m.eventActor e)) := by
    intro e he k wk
    rcases real.records e ((refInv e).mp he) k wk with hnone | ⟨h, hact, hsome⟩
    · exact .inl (by simp [mixedRec, hnone])
    · exact .inr (by simp [mixedRec, hsome, hact, Grouping.rename])
  have mixedCert : ∀ x ∈ z, ∀ st, run m.step (real.mixedBlocks x) st = real.mixedMethod x st := by
    intro x hx st
    cases x with
    | inl p =>
      have hp : p ∈ q := by rw [← pubZ]; exact (Grouping.public_member p z).mpr hx
      exact real.cert p hp st
    | inr u =>
      have hu : u ∈ m.privates := by have h := (sameZ (.inr u)).mp hx; simp [inv] at h; exact h
      exact real.privCert u hu st
  obtain ⟨atomic, hrun, hagree⟩ := ProtectedCut.constraints_establish_atomicity trans m.locality
    z real.mixedBlocks (Grouping.rename owner ∘ m.eventActor) m.phys m.stamp real.mixedPublish cut
    dr m.physNodup refInv m.chronological timing deadline zOwned mixedRec mixedRecords
    real.mixedMethod mixedCert s t ran
  refine ⟨atomic, hrun, fun k hk => hagree k ?_⟩
  obtain ⟨p, hp, rk⟩ := hk
  obtain ⟨hpq, hdue⟩ := List.mem_filter.mp hp
  have hmemZ : Sum.inl p ∈ z := (Grouping.public_member p z).mp (pubZ.symm ▸ hpq)
  exact ⟨.inl p, List.mem_filter.mpr ⟨hmemZ, hdue⟩, by simp [mixedRec, rk]⟩

end OpaqueFootprintModel

end OpaqueFootprintBridge

end Multicycle.Annotations
#audit_multicycle
