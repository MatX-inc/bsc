import RowCompleteness

/-! Export occurrence rows using just the ordered methods and signed
cycle lag. Multiple occurrences of a key contribute all their bans.
The result is exact on the inventory precisely when the support mask
is constant on each key. No extrapolation to unseen lags is assumed. -/

namespace Multicycle.Annotations.MethodRows

variable {H J M G G' P E K V T : Type}

abbrev Key (M : Type) := M × M × Int

def key (s : Sample H M G) (a b : H) : Key M :=
  (s.method a, s.method b, (Calendar.lag (s.accept a) (s.accept b)).cycle)

theorem key_swap {s : Sample H M G} {t : Sample J M G'} {a b : H} {x y : J}
    (same : key s a b = key t x y) : key s b a = key t y x := by
  simp only [key, Calendar.lag, Prod.mk.injEq] at same ⊢
  exact ⟨same.2.1, same.1, by omega⟩

private def emit (entry : Key M × Restriction) : Interaction M G where
  lhs := [entry.1.1]
  rhs := [entry.1.2.1]
  lag := .atCycle entry.1.2.2
  restrictions := [entry.2]

variable [DecidableEq H] [DecidableEq M]

/-- Process only the pairs named by each sparse row. Repeated bans
on a public key need just one clause. The destination guard alphabet
can be arbitrary because these rows are unconditional. -/
def lift (s : Sample H M G) (ids : List H) (rows : List (Interaction H Empty)) :
    List (Interaction M G') :=
  let occ := OrderExport.sample ids s.accept
  let entries := rows.flatMap fun r => r.lhs.flatMap fun a => r.rhs.flatMap fun b =>
    if r.matches occ a b then r.restrictions.map (key s a b, ·) else []
  entries.eraseDups.map emit

/-- An executable supplier can compute the three bits directly,
without materializing a quadratic intermediate occurrence table. -/
def synthesize (s : Sample H M G) (ids : List H) (ok : H → H → Position → Bool) :
    List (Interaction M G) :=
  let entries := ids.flatMap fun a => ids.flatMap fun b =>
    if a = b then [] else
      (Mask.spell ⟨ok a b .joint, ok a b .forward, ok a b .reverse⟩).map (key s a b, ·)
  entries.eraseDups.map emit

variable [DecidableEq J] (s : Sample H M G) (ids : List H)
  (rows : List (Interaction H Empty)) (t : Sample J M G')

private theorem hits (entry : Key M × Restriction) {x y : J}
    (ne : x ≠ y) (lx : t.live x = true) (ly : t.live y = true) :
    (emit entry).matches t x y = true ↔ entry.1 = key t x y := by
  rcases entry with ⟨⟨u,v,d⟩, k⟩
  simp [emit, Interaction.matches, Span.contains, Span.atCycle, Span.any, Option.all,
    CalendarSyntax.Guard.eval, ne, lx, ly, key]
  grind

theorem selected_lift {x y : J} (ne : x ≠ y) (lx : t.live x = true) (ly : t.live y = true)
    (k : Restriction) :
    k ∈ selected t (lift s ids rows) x y ↔
      ∃ a ∈ ids, ∃ b ∈ ids, a ≠ b ∧ key s a b = key t x y ∧
        k ∈ selected (OrderExport.sample ids s.accept) rows a b := by
  rw [selected_iff]
  constructor
  · rintro ⟨r, mem, matchRow, use⟩
    obtain ⟨entry, present, rfl⟩ := List.mem_map.mp mem
    have same := (hits t entry ne lx ly).mp matchRow
    obtain ⟨child, hc, rest⟩ := List.mem_flatMap.mp (List.mem_eraseDups.mp present)
    obtain ⟨a, _, rest⟩ := List.mem_flatMap.mp rest
    obtain ⟨b, _, rest⟩ := List.mem_flatMap.mp rest
    split at rest
    · rename_i hit
      obtain ⟨k', hk, rfl⟩ := List.mem_map.mp rest
      have live : a ≠ b ∧ a ∈ ids ∧ b ∈ ids := by
        have facts : a ≠ b ∧ (OrderExport.sample ids s.accept).live a = true ∧
            (OrderExport.sample ids s.accept).live b = true := by
          simp only [Interaction.matches, Bool.and_eq_true, decide_eq_true_eq] at hit
          grind
        exact ⟨facts.1, of_decide_eq_true facts.2.1, of_decide_eq_true facts.2.2⟩
      have eq : k = k' := List.mem_singleton.mp use
      exact ⟨a, live.2.1, b, live.2.2, live.1, same, (selected_iff ..).mpr ⟨child,hc,hit,eq ▸ hk⟩⟩
    · contradiction
  · rintro ⟨a, _, b, _, _, same, chosen⟩
    obtain ⟨child, mem, hit, use⟩ := (selected_iff ..).mp chosen
    have ends : a ∈ child.lhs ∧ b ∈ child.rhs := by
      change (OrderExport.sample ids s.accept).method a ∈ child.lhs ∧
        (OrderExport.sample ids s.accept).method b ∈ child.rhs
      simp only [Interaction.matches, Bool.and_eq_true, decide_eq_true_eq] at hit
      grind
    refine ⟨emit (key s a b, k), List.mem_map.mpr ⟨_, List.mem_eraseDups.mpr
      (List.mem_flatMap.mpr ⟨child,mem,List.mem_flatMap.mpr ⟨a,ends.1,
        List.mem_flatMap.mpr ⟨b,ends.2,?_⟩⟩⟩), rfl⟩,
      (hits t _ ne lx ly).mpr same, List.mem_cons_self⟩
    rw [ite_eq_left hit]
    exact List.mem_map.mpr ⟨k, use, rfl⟩

/-- Both written orientations are accounted for, including when
the two methods coincide. Only distinct occurrences contribute. -/
theorem forbids_lift {x y : J} (ne : x ≠ y) (lx : t.live x = true) (ly : t.live y = true)
    (p : Position) :
    Forbids t (lift s ids rows) x y p ↔
      ∃ a ∈ ids, ∃ b ∈ ids, a ≠ b ∧ key s a b = key t x y ∧
        Forbids (OrderExport.sample ids s.accept) rows a b p := by
  have either (k l : Restriction) :
      (k ∈ selected t (lift s ids rows) x y ∨ l ∈ selected t (lift s ids rows) y x) ↔
      ∃ a ∈ ids, ∃ b ∈ ids, a ≠ b ∧ key s a b = key t x y ∧
        (k ∈ selected (OrderExport.sample ids s.accept) rows a b ∨
         l ∈ selected (OrderExport.sample ids s.accept) rows b a) := by
    rw [selected_lift s ids rows t ne lx ly, selected_lift s ids rows t (Ne.symm ne) ly lx]
    constructor
    · rintro (⟨a,ha,b,hb,n,h,r⟩ | ⟨b,hb,a,ha,n,h,r⟩)
      · exact ⟨a,ha,b,hb,n,h,.inl r⟩
      · exact ⟨a,ha,b,hb,Ne.symm n,key_swap h,.inr r⟩
    · rintro ⟨a,ha,b,hb,n,h,r|r⟩
      · exact .inl ⟨a,ha,b,hb,n,h,r⟩
      · exact .inr ⟨b,hb,a,ha,Ne.symm n,key_swap h,r⟩
  cases p with
  | joint => simp only [forbids_joint_iff, lower]; exact either .separate .separate
  | reverse => simp only [forbids_reverse_iff, lower]; exact either .before .after
  | forward =>
    simp only [forbids_forward_iff, lower]
    rw [or_comm]
    simpa only [or_comm] using either .after .before

theorem not_self (rs : List (Interaction M G)) (a : H) (p : Position) :
    ¬ Forbids s rs a a p := by
  have no : selected s rs a a = [] := by
    simp [selected, List.flatMap_eq_nil_iff, Interaction.matches]
  cases p <;> simp [Forbids, pairMask, no, Mask.lower, Mask.meet, Mask.swap, Mask.permits, Mask.free]

variable [LE T] (m : FootprintModel H M G E K V T)

noncomputable def canonical (names : List H) : List (Interaction M G) :=
  lift m.sample names (m.canonicalRows names)

private theorem skip_empty {A B : Type} (xs : List A) (p : A → Bool) (f : A → List B)
    (skip : ∀ a, p a = false → f a = []) : (xs.filter p).flatMap f = xs.flatMap f := by
  induction xs with
  | nil => rfl
  | cons x xs ih =>
    cases e : p x with
    | true => simp [e,ih]
    | false => simp [e,ih,skip x e]

private theorem flat_congr {A B : Type} {xs : List A} {f g : A → List B}
    (same : ∀ a ∈ xs, f a = g a) : xs.flatMap f = xs.flatMap g := by
  simp only [List.flatMap_def, List.map_congr_left same]

theorem synthesize_eq (ok : H → H → Position → Bool)
    (correct : ∀ a ∈ ids, ∀ b ∈ ids, a ≠ b → ∀ p, ok a b p = true ↔ m.Supports a b p) :
    synthesize m.sample ids ok = canonical m ids := by
  unfold synthesize canonical lift FootprintModel.canonicalRows OrderExport.sparse
  dsimp only
  rw [skip_empty _ _ _ ?_]
  · simp only [OrderExport.emit, List.flatMap_assoc, List.flatMap_map]
    apply congrArg (fun entries : List (Key M × Restriction) => entries.eraseDups.map emit)
    apply flat_congr
    intro a ha
    apply flat_congr
    intro b hb
    by_cases eq : a = b
    · simp [eq, OrderExport.row, Interaction.matches]
    have same (p) : ok a b p = (m.supportMask a b).permits p :=
      Bool.eq_iff_iff.mpr ((correct a ha b hb eq p).trans (m.supportMask_permits a b p).symm)
    simp [eq, same, Mask.permits, OrderExport.row, OrderExport.sample, Interaction.matches,
      Span.contains, Span.any, CalendarSyntax.Guard.eval, ha, hb]
  · intro r empty
    have nil : r.restrictions = [] := by simpa using empty
    simp [nil]

/-- The destination may have different occurrence identities, ranks,
guards and absolute times. A position survives at a key exactly when
every witness in the source inventory permits it. -/
theorem canonical_at (target : Sample J M G) {x y : J} (ne : x ≠ y)
    (lx : target.live x = true) (ly : target.live y = true) (p : Position) :
    Forbids target (canonical m ids) x y p ↔
      ∃ a ∈ ids, ∃ b ∈ ids, a ≠ b ∧ key m.sample a b = key target x y ∧
        ¬ m.Supports a b p := by
  rw [canonical, forbids_lift _ _ _ _ ne lx ly]
  exact exists_congr fun _ => and_congr_right fun ha =>
    exists_congr fun _ => and_congr_right fun hb =>
      and_congr_right fun diff => and_congr_right fun _ =>
        m.canonicalRows_forbids_iff ids m.sample.accept ha hb diff p

theorem canonical_forbids {x y : H} (ne : x ≠ y) (lx : m.sample.live x = true)
    (ly : m.sample.live y = true) (p : Position) :
    Forbids m.sample (canonical m ids) x y p ↔
      ∃ a ∈ ids, ∃ b ∈ ids, a ≠ b ∧ key m.sample a b = key m.sample x y ∧
        ¬ m.Supports a b p :=
  canonical_at ids m m.sample ne lx ly p

theorem covers (complete : ∀ a, m.sample.live a = true → a ∈ ids) :
    m.DirectRowsCoverFootprints (canonical m ids) := by
  intro a b ha hb ne p bad
  exact (canonical_forbids ids m ne ha hb p).mpr ⟨a,complete a ha,b,complete b hb,ne,rfl,bad⟩

/-- The projection is least restrictive among direct decisions
depending only on the key. This holds even for nonuniform support. -/
theorem principal_iff (full : ∀ a, m.sample.live a = true ↔ a ∈ ids)
    (ban : Key M → Position → Prop) :
    (∀ a b, m.sample.live a = true → m.sample.live b = true → a ≠ b →
      ∀ p, ¬ m.Supports a b p → ban (key m.sample a b) p) ↔
    (∀ a b, m.sample.live a = true → m.sample.live b = true → a ≠ b →
      ∀ p, Forbids m.sample (canonical m ids) a b p → ban (key m.sample a b) p) := by
  constructor
  · intro sound a b ha hb ne p forbidden
    obtain ⟨x,hx,y,hy,diff,same,bad⟩ := (canonical_forbids ids m ne ha hb p).mp forbidden
    rw [← same]
    exact sound x y ((full x).mpr hx) ((full y).mpr hy) diff p bad
  · intro contains a b ha hb ne p bad
    exact contains a b ha hb ne p (covers ids m (fun x => (full x).mp) a b ha hb ne p bad)

def Uniform : Prop :=
  ∀ a b x y, m.sample.live a = true → m.sample.live b = true →
    m.sample.live x = true → m.sample.live y = true → a ≠ b → x ≠ y →
    key m.sample a b = key m.sample x y → ∀ p, m.Supports a b p ↔ m.Supports x y p

/-- This criterion is for equality of the three direct decisions on
each pair. Other rows can mask a lost decision in a complete schedule. -/
theorem exact_iff (full : ∀ a, m.sample.live a = true ↔ a ∈ ids) :
    (∀ a b, m.sample.live a = true → m.sample.live b = true → a ≠ b → ∀ p,
      Forbids m.sample (canonical m ids) a b p ↔ ¬ m.Supports a b p) ↔ Uniform m := by
  constructor
  · intro exactRows a b x y ha hb hx hy ne diff same p
    have eq := exactRows a b ha hb ne p
    have other := exactRows x y hx hy diff p
    rw [canonical_forbids ids m ne ha hb, same] at eq
    rw [canonical_forbids ids m diff hx hy] at other
    have sameBan := eq.symm.trans other
    exact ⟨fun ok => Classical.byContradiction fun bad => sameBan.mpr bad ok,
      fun ok => Classical.byContradiction fun bad => sameBan.mp bad ok⟩
  · intro uniform a b ha hb ne p
    refine ⟨?_, covers ids m (fun x => (full x).mp) a b ha hb ne p⟩
    intro ban
    obtain ⟨x,hx,y,hy,diff,same,bad⟩ := (canonical_forbids ids m ne ha hb p).mp ban
    exact fun ok => bad ((uniform x y a b ((full _).mpr hx) ((full _).mpr hy)
      ha hb diff ne same p).mpr ok)

theorem agrees (full : ∀ a, m.sample.live a = true ↔ a ∈ ids) (uniform : Uniform m)
    (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies m.sample (canonical m ids) owner q ↔
      Satisfies (OrderExport.sample ids m.sample.accept) (m.canonicalRows ids) owner q := by
  rw [m.canonicalRows_exact ids _ full owner nd, satisfies_iff_not_forbids _ _ owner nd]
  constructor
  · rintro ⟨active,ok⟩
    refine ⟨fun h mem => active h ((full h).mpr mem), ?_⟩
    intro a b ha hb ne p pos
    exact Classical.byContradiction fun bad =>
      ok a b ha hb p pos (covers ids m (fun x => (full x).mp) a b ha hb ne p bad)
  · rintro ⟨active,ok⟩
    refine ⟨fun h live => active h ((full h).mp live), ?_⟩
    intro a b ha hb p pos ban
    by_cases eq : a = b
    · subst b; exact not_self _ _ _ _ ban
    exact ((exact_iff ids m full).mpr uniform a b ha hb eq p).mp ban (ok a b ha hb eq p pos)

end Multicycle.Annotations.MethodRows
#audit_multicycle
