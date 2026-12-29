import Interaction

/-! Representation theorem for one dynamic sample. The supplier chooses
    a finite public inventory and rows before the parent chooses any
    grouping or caller order. Only public occurrence labels cross. -/
namespace Multicycle.Annotations.OrderExport
open Grouping

variable {H U P : Type}

def row (a b : H) (ks : List Restriction) : Interaction H Empty :=
  {lhs := [a], rhs := [b], restrictions := ks, lag := .any}

def emit (names : List H) (f : H → H → List Restriction) :=
  names.flatMap fun a => names.map fun b => row a b (f a b)

variable [DecidableEq H]

def sample (names : List H) (cut : H → Calendar.Cut) : Sample H H Empty :=
  ⟨fun x => decide (x ∈ names), id, cut, fun _ _ e => nomatch e⟩

theorem produced (xs : List H) (cut : H → Calendar.Cut)
    (f : H → H → List Restriction) (a b : H) (k : Restriction) :
    k ∈ selected (sample xs cut) (emit xs f) a b ↔
      a ∈ xs ∧ b ∈ xs ∧ a ≠ b ∧ k ∈ f a b := by
  rw [selected_iff]
  constructor
  · rintro ⟨r,mem,h,use⟩
    obtain ⟨x,hx,m⟩ := List.mem_flatMap.mp mem
    obtain ⟨y,hy,rfl⟩ := List.mem_map.mp m
    simp [row,sample,Interaction.matches,Span.contains,Span.any,CalendarSyntax.Guard.eval] at h
    change k ∈ f x y at use
    grind
  · rintro ⟨ha,hb,ne,h⟩
    refine ⟨row a b (f a b),List.mem_flatMap.mpr
      ⟨a,ha,List.mem_map.mpr ⟨b,hb,rfl⟩⟩,?_,h⟩
    simp [row,sample,Interaction.matches,Span.contains,Span.any,CalendarSyntax.Guard.eval,ha,hb,ne]

/-- Empty cells can be omitted, including a cell for an isolated name.
    This transformation applies to arbitrary guarded group rows. -/
def sparse {M G : Type} (rows : List (Interaction M G)) :=
  rows.filter fun r => !r.restrictions.isEmpty

theorem sparsify {M G : Type} [DecidableEq M] (s : Sample H M G) (rows : List (Interaction M G))
    (a b : H) (k : Restriction) :
    k ∈ selected s (sparse rows) a b ↔ k ∈ selected s rows a b := by
  rw [selected_iff,selected_iff]
  constructor
  · rintro ⟨r,mem,h⟩
    exact ⟨r,(List.mem_filter.mp mem).1,h⟩
  · rintro ⟨r,mem,h,use⟩
    have ne : r.restrictions ≠ [] := List.ne_nil_of_mem use
    exact ⟨r,List.mem_filter.mpr ⟨mem,by simp [ne]⟩,h,use⟩

variable (child : Dynamic.Local H U)

omit [DecidableEq H] in
private theorem support {a b : H} (path : reachable child.edge a b) :
    a ∈ publics child.nodes ∧ b ∈ publics child.nodes ∧ a ≠ b := by
  have mem := path_scope (v := fun v => v ∈ child.nodes) child.scope path
  exact ⟨(public_member ..).mpr mem.1,(public_member ..).mpr mem.2,
    by rintro rfl; exact child.native _ path⟩

/-- No degree bound, no global priority, and no private name in the
    resulting type. A public name here identifies an occurrence slot.
    Classical selection of the table is an existence result. -/
theorem representable :
    ∃ rows : List (Interaction H Empty),
      (∀ r ∈ rows, r.restrictions ≠ []) ∧
      ∀ cut, lower (sample (publics child.nodes) cut) rows = child.publish := by
  classical
  let f := fun a b =>
    (if reachable child.edge a b then [Restriction.before] else []) ++
    (if barred child.edge a b then [Restriction.separate] else [])
  let xs := publics child.nodes
  refine ⟨sparse (emit xs f),fun r h => ?_,fun cut => ?_⟩
  · have ne := (List.mem_filter.mp h).2
    simpa using ne
  · unfold lower Dynamic.Local.publish
    congr 1
    · funext a
      exact propext (by simp [sample,public_member])
    · funext a b
      apply propext
      simp only [xs,sparsify,produced]
      have half (x y) : Restriction.before ∈ f x y ↔ reachable child.edge x y := by
        unfold f
        split <;> split <;> simp_all
      have no (x y) : Restriction.after ∉ f x y := by
        unfold f
        split <;> split <;> simp
      simp only [no,half,and_false,or_false]
      exact ⟨fun h => h.2.2.2,fun h =>
        let ok := support child h
        ⟨ok.1,ok.2.1,ok.2.2,h⟩⟩
    · funext a b
      apply propext
      have apart : Restriction.separate ∈ f a b ↔ barred child.edge a b := by
        unfold f
        split <;> split <;> simp_all
      simp only [xs,sparsify,produced,apart]
      refine ⟨fun h => h.2.2.2,fun h => ?_⟩
      obtain ⟨u,pre,post⟩ := h
      have ok := support child (pre.join post)
      exact ⟨ok.1,ok.2.1,ok.2.2,u,pre,post⟩

theorem all_groupings :
    ∃ rows : List (Interaction H Empty), ∀ (cut : H → Calendar.Cut)
      (owner : H → P) (q : List P), q.Nodup →
      (Satisfies (sample (publics child.nodes) cut) rows owner q ↔
        ∃ z, Dynamic.Expanded child owner q z) := by
  obtain ⟨rows,_,ok⟩ := representable child
  exact ⟨rows,fun cut owner q nd =>
    expansion_iff _ _ child (fun _ _ _ => by rw [ok cut]) owner nd⟩

end Multicycle.Annotations.OrderExport
#audit_multicycle
