import Std
import Modular

namespace Multicycle.PublicInteractions

/-- Obligations mention only public call occurrences (which may carry arguments).
Each required predicate must have a witness in the cycle. -/
structure Contract (P : Type) where
  single : P → Prop
  follow : P → P → Prop
  group : P → P → Prop
  required : (P → Prop) → Prop

/-- Calls in one list belong to one owner. Empty lists, repeated occurrences and idle
cycles are significant when the provider imposes a grouping or coverage obligation. -/
structure Accepts (c : Contract P) (owners : List (List P)) : Prop where
  single : ∀ x ∈ owners.flatten, c.single x
  order : owners.flatten.Pairwise c.follow
  group : ∀ g ∈ owners, g.Pairwise c.group
  cover : ∀ q, c.required q → ∃ x ∈ owners.flatten, q x

def ofAnn (a : Modular.Ann M) : Contract (M × V) where
  single _ := True
  follow := a.Follow
  group := a.Group
  required q := ∃ m, a.alwaysEn m = true ∧ q = fun x => x.1 = m

theorem native_exact (a : Modular.Ann M) (owners : List (List (M × V))) :
    Accepts (ofAnn a) owners ↔ Modular.Legal a owners := by
  constructor
  · intro h
    refine ⟨fun _ _ hs => h.order.forall_sublist hs,
      fun g hg _ _ hs => (h.group g hg).forall_sublist hs, ?_⟩
    intro m hm
    obtain ⟨⟨_,v⟩,hv,rfl⟩ := h.cover _ ⟨m,hm,rfl⟩
    exact ⟨v,hv⟩
  · intro h
    refine ⟨fun _ _ => trivial, List.pairwise_of_forall_sublist (fun hs => h.order _ _ hs),
      fun g hg => List.pairwise_of_forall_sublist (fun hs => h.group g hg _ _ hs), ?_⟩
    rintro _ ⟨m,hm,rfl⟩
    obtain ⟨v,hv⟩ := h.always m hm
    exact ⟨(m,v),hv,rfl⟩

def emits (body : P → List C) (q : C → Prop) (p : P) : Prop :=
  ∃ x ∈ body p, q x

def across (body : P → List C) (rel : C → C → Prop) (p q : P) : Prop :=
  ∀ x ∈ body p, ∀ y ∈ body q, rel x y

/-- A supplier computes its public contract once for its selected, ordered call
sites. The parent subsequently checks a contract on P, independent of C. -/
def pull (c : Contract C) (body : P → List C) : Contract P where
  single p := (∀ x ∈ body p, c.single x) ∧ (body p).Pairwise c.follow ∧ (body p).Pairwise c.group
  follow := across body c.follow
  group := across body c.group
  required hit := ∃ q, c.required q ∧ hit = emits body q

def expand (body : P → List C) (owners : List (List P)) : List (List C) :=
  owners.map (·.flatMap body)

theorem flatten_expand (body : P → List C) (owners : List (List P)) :
    (expand body owners).flatten = owners.flatten.flatMap body := by
  induction owners with
  | nil => rfl
  | cons g gs ih => simpa [expand, List.flatMap_append] using congrArg (g.flatMap body ++ ·) ih

theorem pull_exact (c : Contract C) (body : P → List C) (owners : List (List P)) :
    Accepts (pull c body) owners ↔ Accepts c (expand body owners) := by
  constructor
  · intro h
    constructor
    · intro x hx
      rw [flatten_expand] at hx
      obtain ⟨p,hp,hx⟩ := List.mem_flatMap.mp hx
      exact (h.single p hp).1 x hx
    · rw [flatten_expand, List.pairwise_flatMap]
      exact ⟨fun p hp => (h.single p hp).2.1,h.order⟩
    · intro g hg
      obtain ⟨ps,hps,rfl⟩ := List.mem_map.mp hg
      exact List.pairwise_flatMap.mpr
        ⟨fun p hp => (h.single p (List.mem_flatten.mpr ⟨ps,hps,hp⟩)).2.2,h.group ps hps⟩
    · intro q hq
      obtain ⟨p,hp,x,hx,hit⟩ := h.cover (emits body q) ⟨q,hq,rfl⟩
      exact ⟨x,flatten_expand body owners ▸ List.mem_flatMap.mpr ⟨p,hp,hx⟩,hit⟩
  · intro h
    have ordered := h.order
    rw [flatten_expand, List.pairwise_flatMap] at ordered
    have grouped (g : List P) (hg : g ∈ owners) :=
      List.pairwise_flatMap.mp (h.group (g.flatMap body) (List.mem_map_of_mem hg))
    constructor
    · intro p hp
      obtain ⟨g,hg,pg⟩ := List.mem_flatten.mp hp
      refine ⟨?_,ordered.1 p hp,(grouped g hg).1 p pg⟩
      intro x hx
      exact h.single x (flatten_expand body owners ▸ List.mem_flatMap.mpr ⟨p,hp,hx⟩)
    · exact ordered.2
    · exact fun g hg => (grouped g hg).2
    · rintro _ ⟨q,hq,rfl⟩
      obtain ⟨x,hx,hit⟩ := h.cover q hq
      rw [flatten_expand] at hx
      obtain ⟨p,hp,hx⟩ := List.mem_flatMap.mp hx
      exact ⟨p,hp,x,hx,hit⟩

theorem native_export_exact (a : Modular.Ann M) (body : P → List (M × V)) (owners) :
    Accepts (pull (ofAnn a) body) owners ↔ Modular.Legal a (expand body owners) :=
  (pull_exact _ _ _).trans (native_exact _ _)

/-- Publishing a contract at each boundary gives the same legal public traffic as
expanding both enclosing levels at once. No injectivity or disjoint-port premise. -/
theorem nested_export_exact (c : Contract C) (inner : B → List C) (outer : P → List B) (owners) :
    Accepts (pull (pull c inner) outer) owners ↔
      Accepts (pull c (fun p => (outer p).flatMap inner)) owners := by
  rw [pull_exact, pull_exact, pull_exact]
  simp [expand, List.map_map, Function.comp_def, List.flatMap_assoc]

/-- After each child exports to the same public call type, contracting a finite
family of children is just conjunction. Each child's required calls remain live. -/
def jointly (children : List (Contract P)) : Contract P where
  single x := ∀ c ∈ children, c.single x
  follow x y := ∀ c ∈ children, c.follow x y
  group x y := ∀ c ∈ children, c.group x y
  required q := ∃ c ∈ children, c.required q

theorem jointly_exact (children : List (Contract P)) (owners) :
    Accepts (jointly children) owners ↔ ∀ c ∈ children, Accepts c owners := by
  constructor
  · intro h c hc
    exact ⟨fun x hx => h.single x hx c hc,
      List.pairwise_of_forall_sublist (fun hs => h.order.forall_sublist hs c hc),
      fun g hg => List.pairwise_of_forall_sublist (fun hs => (h.group g hg).forall_sublist hs c hc),
      fun q hq => h.cover q ⟨c,hc,hq⟩⟩
  · intro h
    refine ⟨fun x hx c hc => (h c hc).single x hx, ?_, ?_, ?_⟩
    · exact List.pairwise_of_forall_sublist (fun hs c hc => (h c hc).order.forall_sublist hs)
    · exact fun g hg => List.pairwise_of_forall_sublist
        (fun hs c hc => ((h c hc).group g hg).forall_sublist hs)
    · rintro q ⟨c,hc,hq⟩
      exact (h c hc).cover q hq

end Multicycle.PublicInteractions
