import PublicSchedule
import RowAtomicity
import RowCompleteness
import RowComposition

/-!
Public bridge theorems connecting placement-row checks (`Satisfies`, `check`,
`checkOrder`, `PublicSchedule`) to footprint-based atomic publication
(`ProtectedCut` and `PrincipalSource`).
-/
open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.PrincipalSource
namespace Schedcheck.Multicycle

/-- Native publication timestamp of a live call derived from a `PublicSchedule`'s
    method clocks and a supplier-chosen publication phase. -/
def callPublishTime {H M G : Type} (sched : PublicSchedule M G) (s : Sample H M G)
    (pubPhase : M → Int) (h : H) : CutTime :=
  ⟨((s.accept h).cycle + (sched.clock (s.method h)).publish : Nat), pubPhase (s.method h)⟩

section GeneralBridge

variable {H M G E K V T P : Type} [DecidableEq M] [DecidableEq H] [DecidableEq E]
  [LE T] [DecidableLE T]

/-- **Main Bridge Theorem (Native Publication).**
    If the supplier's rows forbid every order its footprints cannot support,
    then any placement `(owner, q)` satisfying the rows publishes atomically
    at every physical cut. -/
theorem rows_publish_atomically (m : FootprintModel H M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q)
    (nativePub : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (cut : T) (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t) :
    ∃ atomic, run real.method (q.filter (fun o => decide (real.publication o ≤ cut))) s = some atomic ∧
      Agree (Observed real.recordOwner (q.filter (fun o => decide (real.publication o ≤ cut)))) t atomic :=
  m.rows_publish_atomically refl trans cover nd sat real nativePub cut s t ran

/-- **Enclosing-Owner Bridge Theorem (Delayed Publication with Public Visibility).**
    An enclosing parent may delay an owner's publication past its constituent
    calls' native publications by checking only the public row-implied order
    (`visible`), without access to the child's footprints `R, W`. -/
theorem rows_publish_atomically_enclosing (m : FootprintModel H M G E K V T)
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
      Agree (Observed real.recordOwner (q.filter (fun o => decide (real.publication o ≤ cut)))) t atomic :=
  m.rows_publish_atomically_enclosing refl trans total cover nd sat real enclose visible cut s t ran

/-- **Constructive Physical-Block Bridge Theorem.**
    Builds each owner's atomic block directly from the physical trace
    (`physBlock`) when intra-owner order is strict chronological stamp order. -/
theorem rows_publish_atomically_physical [DecidableEq P]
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
  m.rows_publish_atomically_physical refl trans cover defaultJoint nd sat
    publication nativePub recordOwner records cut s t ran

omit [DecidableEq E] [DecidableLE T] in
/-- Once the entire physical trace has run, the serial blocks produce
the very same store. There are no pending owners to hide at this point. -/
theorem rows_final_state (m : FootprintModel H M G E K V T)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q) (real : m.Realization owner q)
    (s t : Store K V) (ran : run m.step m.phys s = some t) :
    run m.step (q.flatMap real.blocks) s = some t := by
  refine reorder m.locality m.physNodup (real.refNodup nd)
    (fun e => (real.refInventory sat.1 e).symm) ?_ s t ran
  intro a b ab ba dep
  exact (pairwise_at _ (m.timing_from_rows cover nd sat real) ba dep.symm).1
    (pairwise_at (fun x y => m.stamp x ≤ m.stamp y) m.chronological ab)

/-- **Executable Checker Bridge Theorem.**
    A passing Boolean verdict from `Multicycle.Annotations.check` supplies both
    duplicate-freedom of `q` and `Satisfies`, yielding atomic publication. -/
theorem checked_rows_publish_atomically [DecidableEq P]
    (m : FootprintModel H M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    (ids : List H) (covered : ∀ h, m.sample.live h = true → h ∈ ids)
    {owner : H → P} {q : List P}
    (ok : check m.sample rows ids owner q = true)
    (real : m.Realization owner q)
    (nativePub : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (cut : T) (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t) :
    ∃ atomic, run real.method (q.filter (fun o => decide (real.publication o ≤ cut))) s = some atomic ∧
      Agree (Observed real.recordOwner (q.filter (fun o => decide (real.publication o ≤ cut)))) t atomic := by
  obtain ⟨nd, sat⟩ := (check_iff m.sample rows ids covered owner q).mp ok
  exact rows_publish_atomically m refl trans cover nd sat real nativePub cut s t ran

/-- **Named-Calls / `PublicSchedule` Bridge Theorem.**
    Any grouped placement accepted by `checkOrder sched.rows groups view = true`
    publishes atomically whenever the supplier's rows cover its footprints. -/
theorem checkOrder_publishes_atomically
    (sched : PublicSchedule M G) (groups : List (List (M × Nat))) (view : G → Bool)
    (m : FootprintModel (NamedCalls.Id groups) M G E K V T)
    (sameSample : m.sample = NamedCalls.sample groups view)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    (cover : m.RowsCoverFootprints sched.rows)
    (ok : checkOrder sched.rows groups view = true)
    (real : m.Realization (NamedCalls.owner groups) (List.range groups.length))
    (nativePub : ∀ h, m.sample.live h = true →
      real.publication (NamedCalls.owner groups h) = m.callPublish h)
    (cut : T) (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t) :
    ∃ atomic, run real.method
        ((List.range groups.length).filter (fun o => decide (real.publication o ≤ cut))) s = some atomic ∧
      Agree (Observed real.recordOwner
        ((List.range groups.length).filter (fun o => decide (real.publication o ≤ cut)))) t atomic := by
  apply checked_rows_publish_atomically m refl trans cover
    (List.finRange (NamedCalls.table groups).length) (fun i _ => List.mem_finRange i)
    _ real nativePub cut s t ran
  rw [sameSample]
  exact ok

end GeneralBridge

section SourceAndOpaqueBridge

variable {H U M G E K V T P : Type} [DecidableEq M] [DecidableEq H] [DecidableEq E]

/-- **PrincipalSource / Lexicographic Bridge Theorem.**
    Connects placement-row satisfaction directly through `PrincipalSource.Feasible`
    and `ProtectedCut.source_constraints_atomicity`. -/
theorem rows_source_atomicity
    (m : FootprintModel H M G E K V CutTime)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q)
    (indices : E → Nat) (launch pubId : P → Nat)
    (binding : Multicycle.PrincipalSource.Valuation) (cut : Multicycle.Lexicographic.Time)
    (stampEq : ∀ e ∈ m.phys, binding (indices e) = (m.stamp e).toTime)
    (pubEq : ∀ p ∈ q, binding (pubId p) = (real.publication p).toTime)
    (nativePub : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (launched : ∀ e ∈ m.phys,
      Multicycle.PrincipalSource.Weak (binding (launch (owner (m.eventCall e)))) (binding (indices e)))
    (s t : Store K V)
    (ran : run m.step (m.phys.filter (fun e => dueTime (binding (indices e)) cut)) s = some t) :
    ∃ atomic, run real.method (q.filter (fun o => dueTime (binding (pubId o)) cut)) s = some atomic ∧
      Agree (Observed real.recordOwner (q.filter (fun o => dueTime (binding (pubId o)) cut))) t atomic :=
  Multicycle.Annotations.rows_source_atomicity m cover nd sat real indices launch pubId binding cut
    stampEq pubEq nativePub launched s t ran

/-- **Opaque Supplier Bridge Theorem.**
    Even when the supplier executes hidden private operations `U`, if its public
    rows forbid every public placement position its footprints cannot support,
    any satisfying placement `(owner, q)` extends to a mixed atomic schedule
    `z : List (P ⊕ U)` (`publics z = q`) that publishes atomically at every cut. -/
theorem opaque_rows_publish_atomically [LE T] [DecidableLE T]
    (m : OpaqueFootprintModel H U M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    (privAcyclic : Multicycle.Grouping.Acyclic m.privEdge)
    (noSelfStraddle : ∀ h, m.sample.live h = true → ¬ m.PrivBridge h h)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    {owner : H → P} {q : List P} (nd : q.Nodup)
    (sat : Satisfies m.sample rows owner q)
    (real : m.Realization owner q) :
    ∃ z : List (P ⊕ U), z.Nodup ∧ Multicycle.Grouping.publics z = q ∧
      ∀ (cut : T) (s t : Store K V),
        run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) s = some t →
        ∃ atomic,
          run real.mixedMethod
            (z.filter (fun o => decide (real.mixedPublish o ≤ cut))) s = some atomic ∧
          Agree (Observed real.recordOwner
            (q.filter (fun o => decide (real.publication o ≤ cut)))) t atomic :=
  m.opaque_rows_publish_atomically refl trans privAcyclic noSelfStraddle cover nd sat real

end SourceAndOpaqueBridge

section CompletenessAndSynthesis

variable {H M G E K V T P : Type} [DecidableEq H] [LE T]

/-- **Two-Way Bridge Characterization (Necessity + Sufficiency).**
    On any satisfiable `FootprintModel` with finite live inventory,
    `m.RowsCoverFootprints rows` holds if and only if every placement
    satisfying `rows` is footprint-supported. -/
theorem rows_cover_iff_supported [DecidableEq M] (m : FootprintModel H M G E K V T)
    (rows : List (Interaction M G)) (ids : List H)
    (covered : ∀ h, m.sample.live h = true → h ∈ ids)
    (satOK : NoSCCSeparate m.sample rows) :
    m.RowsCoverFootprints rows ↔
      ∀ (owner : H → Option H) (q : List (Option H)),
        q.Nodup → Satisfies m.sample rows owner q → m.PlacementSupported owner q :=
  rowsCoverFootprints_iff_all_placements_supported m rows ids covered satOK

/-- **Canonical Principal Row Synthesis.**
    Every `FootprintModel` with finite live inventory has a sparse canonical
    row table that covers its footprints, admits every footprint-supported
    placement, and is principal (weakest sound row set). -/
theorem canonical_rows_sound_and_complete (m : FootprintModel H M G E K V T)
    (ids : List H) (cut : H → Multicycle.Calendar.Cut)
    (sameLive : ∀ h, m.sample.live h = true ↔ h ∈ ids) :
    (∀ r ∈ m.canonicalRows ids, r.restrictions ≠ []) ∧
    (m.withCanonicalSample ids cut sameLive).DirectRowsCoverFootprints (m.canonicalRows ids) ∧
    (∀ (owner : H → P) (q : List P), q.Nodup →
      (Satisfies (OrderExport.sample ids cut) (m.canonicalRows ids) owner q ↔
        (∀ h ∈ ids, owner h ∈ q) ∧ m.PlacementSupported owner q)) :=
  ⟨m.canonicalRows_nonempty ids,
   m.canonicalRows_directCover ids cut sameLive,
   fun owner _ nd => m.canonicalRows_exact ids cut sameLive owner nd⟩

end CompletenessAndSynthesis

section HierarchicalComposition

/-- **Disjoint-Store Composition Theorem.**
    Two independent sound suppliers on disjoint stores compose with automatic
    chronological trace merging and zero cross-child rows. -/
theorem product_rows_cover_footprints
    {H₁ H₂ M₁ M₂ G₁ G₂ E₁ E₂ K₁ K₂ V T : Type}
    [DecidableEq M₁] [DecidableEq M₂] [DecidableEq H₁] [DecidableEq H₂] [LE T] [DecidableLE T]
    (m₁ : FootprintModel H₁ M₁ G₁ E₁ K₁ V T)
    (m₂ : FootprintModel H₂ M₂ G₂ E₂ K₂ V T)
    (trans : ∀ {a b c : T}, a ≤ b → b ≤ c → a ≤ c)
    (total : ∀ a b : T, a ≤ b ∨ b ≤ a)
    {rows₁ : List (Interaction M₁ G₁)} {rows₂ : List (Interaction M₂ G₂)}
    (cover₁ : m₁.RowsCoverFootprints rows₁)
    (cover₂ : m₂.RowsCoverFootprints rows₂) :
    (m₁.product m₂ trans total).RowsCoverFootprints (liftRowsL rows₁ ++ liftRowsR rows₂) :=
  Multicycle.Annotations.product_rows_cover_footprints m₁ m₂ trans total cover₁ cover₂

/-- Given the mapping of interfering parent events to child events,
    lift the child's coverage proof using public rows and publication times. -/
theorem enclose_rows_cover_footprints
    {HP MP GP EP KP HC MC GC EC KC V T : Type}
    [DecidableEq MP] [DecidableEq HP] [DecidableEq MC] [DecidableEq HC] [LE T]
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
    pm.RowsCoverFootprints parentRows :=
  Multicycle.Annotations.enclose_rows_cover_footprints pm cm total childCover body bodyLive
    bodyDisjoint crossInterfere rowTransport pubVisibility

/-- Lift coverage from two independent children. Private handoff state
    is allowed when interference between calls is accounted for by the
    children, as required by `crossInterfere`. -/
theorem enclose_two_children_rows_cover
    {HP MP GP EP KP H₁ M₁ G₁ E₁ K₁ H₂ M₂ G₂ E₂ K₂ V T : Type}
    [DecidableEq MP] [DecidableEq HP]
    [DecidableEq M₁] [DecidableEq H₁] [DecidableEq M₂] [DecidableEq H₂] [LE T]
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
    pm.RowsCoverFootprints parentRows :=
  Multicycle.Annotations.encloseTwoChildren_rows_cover_footprints pm m₁ m₂ total cover₁ cover₂
    body₁ body₂ bodyLive₁ bodyLive₂ bodyDisjoint₁ bodyDisjoint₂ crossInterfere
    rowTransport₁ rowTransport₂ pubVisibility₁ pubVisibility₂

end HierarchicalComposition

end Schedcheck.Multicycle
