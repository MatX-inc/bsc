import Multicycle.PrivateOrder

/-! A scheduling cut has an arbitrary set of selected method occurrences.
A child has its own scheduling order. The public contract contains only
the precedence and separation of method occurrences. A parent order can
contain owners which make no call at this child. -/
namespace Multicycle.Dynamic
open Grouping
open ProtectedCut (Before)

variable {H U P S : Type}

/-- The nodes are the selected occurrences on this sample. The local
    schedule may include further private nodes with no incident edges. -/
structure Local (H U : Type) where
  nodes : List (H ⊕ U)
  edge : Rel (H ⊕ U)
  scope : ∀ a b, edge a b → a ∈ nodes ∧ b ∈ nodes
  native : Acyclic edge

structure Ann (H : Type) where
  active : H → Prop
  prior : Rel H
  separate : Rel H

def Local.publish (c : Local H U) : Ann H where
  active h := Sum.inl h ∈ c.nodes
  prior := reachable c.edge
  separate := barred c.edge

/-- Distinct active owners must respect visible precedence. Two calls
    of one owner cannot straddle an intervening private operation. -/
def Ann.Accept (a : Ann H) (owner : H → P) (ps : List P) : Prop :=
  (∀ h, a.active h → owner h ∈ ps) ∧ Separate a.separate owner ∧
  ∀ p q, quotient a.prior owner p q → Before p q ps

def Respects (r : Rel P) (ps : List P) := ∀ a b, r a b → Before a b ps

theorem respects_acyclic {r : Rel P} {ps : List P} (nd : ps.Nodup)
    (order : Respects r ps) : Acyclic r := by
  intro x cycle
  exact before_acyclic nd x (cycle.lift id (fun _ _ h => .one (order _ _ h)))

/-- The mixed word is logical evidence. Private names are absent from
    the runtime interface. The inventory prevents losing isolated nodes. -/
def Expanded (c : Local H U) (owner : H → P) (ps : List P) (zs : List (P ⊕ U)) :=
  zs.Nodup ∧ publics zs = ps ∧
  (∀ v, v ∈ zs ↔ v ∈ c.nodes.map (rename owner) ++ ps.map Sum.inl) ∧
  Respects (full c.edge owner) zs

variable {c : Local H U} {owner : H → P} {ps : List P}

theorem project {zs : List (P ⊕ U)} (ok : Expanded c owner ps zs) :
    c.publish.Accept owner ps := by
  obtain ⟨nd,rfl,cover,order⟩ := ok
  refine ⟨fun h active => (public_member ..).mpr ((cover _).mpr
    (List.mem_append_left _ (List.mem_map_of_mem (f := rename owner) active))),
    (necessary (respects_acyclic nd order)).2,?_⟩
  intro p q edge
  apply (public_before ..).mpr
  have path : Path (full c.edge owner) (.inl p) (.inl q) :=
    public_path_lifts (Path.one edge)
  exact path.implies (t := fun a b => Before a b zs)
    (fun _ _ _ => Selection.transitive nd) order

theorem extend (nd : ps.Nodup) (ok : c.publish.Accept owner ps) :
    ∃ zs, Expanded c owner ps zs := by
  obtain ⟨active,sep,order⟩ := ok
  let inv := c.nodes.map (rename owner) ++ ps.map (Sum.inl : P → P ⊕ U)
  have bounded (x y) (e : full c.edge owner x y) : x ∈ inv ∧ y ∈ inv := by
    obtain ⟨a,b⟩ := quotient_inventory c.scope (rename owner) x y e
    exact ⟨List.mem_append_left _ a,List.mem_append_left _ b⟩
  have all (p : P) : p ∈ ps ↔ Sum.inl p ∈ inv := by
    constructor
    · exact fun h => List.mem_append_right _ (List.mem_map_of_mem h)
    intro h
    rcases List.mem_append.mp h with left | right
    · obtain ⟨v,hv,e⟩ := List.mem_map.mp left
      obtain ⟨a,rfl,rfl⟩ := (public_preimage ..).mp e
      exact active a hv
    · simpa using right
  have consistent : Acyclic (full c.edge owner) :=
    (grouping_exact c.native).mpr ⟨respects_acyclic nd order,sep⟩
  have compat : Compatible ps (full c.edge owner) := by
    intro p q h
    have path : Path (publicGraph c.edge owner) p q := public_reach sep h
    exact path.implies (t := fun a b => Before a b ps)
      (fun _ _ _ => Selection.transitive nd) order
  obtain ⟨zs,nz,cover,vis,edges⟩ := fixed_public_order inv bounded consistent nd all compat
  exact ⟨zs,nz,vis,cover,edges⟩

theorem boundary_iff (nd : ps.Nodup) :
    c.publish.Accept owner ps ↔ ∃ zs, Expanded c owner ps zs :=
  ⟨extend nd,fun ⟨_,h⟩ => project h⟩

/-- Only reachable pairs within a single actual sample are summarized.
    Closing the union of all possible *private* edges would conflate
    incompatible samples and reintroduce a global static order. -/
def Ann.union (allowed : S → Prop) (atState : S → Ann H) : Ann H where
  active h := ∃ s, allowed s ∧ (atState s).active h
  prior a b := ∃ s, allowed s ∧ (atState s).prior a b
  separate a b := ∃ s, allowed s ∧ (atState s).separate a b

theorem union_iff {allowed : S → Prop} {ann : S → Ann H} :
    (Ann.union allowed ann).Accept owner ps ↔
      ∀ s, allowed s → (ann s).Accept owner ps := by
  constructor
  · rintro ⟨active,sep,ord⟩ s hs
    refine ⟨fun h mem => active h ⟨s,hs,mem⟩,fun x y h => sep x y ⟨s,hs,h⟩,?_⟩
    rintro p q ⟨ne,x,y,h,px,qy⟩
    exact ord p q ⟨ne,x,y,⟨s,hs,h⟩,px,qy⟩
  · intro each
    constructor
    · rintro h ⟨s,hs,hx⟩
      exact (each s hs).1 h hx
    constructor
    · rintro x y ⟨s,hs,blocked⟩
      exact (each s hs).2.1 x y blocked
    · rintro p q ⟨ne,x,y,⟨s,hs,h⟩,px,qy⟩
      exact (each s hs).2.2 p q ⟨ne,x,y,h,px,qy⟩

/-- The parent chooses a single order based on its observation. Each
    indistinguishable child state can justify it by a different expansion. -/
theorem opaque_iff {O : Type} (child : S → Local H U) (allowed : S → Prop)
    (see : S → O) (orders : O → List P) (bind : O → H → P)
    (unique : ∀ o, (orders o).Nodup) :
    (∀ o, (Ann.union (fun s => allowed s ∧ see s = o)
      (fun s => (child s).publish)).Accept (bind o) (orders o)) ↔
    ∀ s, allowed s → ∃ zs, Expanded (child s) (bind (see s)) (orders (see s)) zs := by
  constructor
  · intro check s ok
    exact extend (unique _) (union_iff.mp (check (see s)) s ⟨ok,rfl⟩)
  · intro lift o
    apply union_iff.mpr
    rintro s ⟨ok,rfl⟩
    exact (boundary_iff (unique _)).mpr (lift s ok)

end Multicycle.Dynamic
#audit_multicycle
