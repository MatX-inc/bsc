import PublicInteractions

namespace Multicycle.PublicInteractions

structure Table (P : Type) where
  single : P → Bool
  follow : P → P → Bool
  group : P → P → Bool
  required : List (P → Bool)

def Table.meaning (t : Table P) : Contract P where
  single x := t.single x = true
  follow x y := t.follow x y = true
  group x y := t.group x y = true
  required hit := ∃ q ∈ t.required, hit = (fun x => q x = true)

def checkPairs (rel : P → P → Bool) : List P → Bool
  | [] => true
  | x :: xs => xs.all (rel x) && checkPairs rel xs

theorem checkPairs_exact (rel : P → P → Bool) (xs : List P) :
    checkPairs rel xs = true ↔ xs.Pairwise (fun x y => rel x y = true) := by
  induction xs with
  | nil => simp [checkPairs]
  | cons x xs ih => simp [checkPairs,ih,List.pairwise_cons]

def Table.check (t : Table P) (owners : List (List P)) : Bool :=
  let calls := owners.flatten
  calls.all t.single && checkPairs t.follow calls &&
    owners.all (checkPairs t.group) && t.required.all (fun q => calls.any q)

theorem Table.check_exact (t : Table P) (owners) :
    t.check owners = true ↔ Accepts t.meaning owners := by
  simp only [Table.check, Bool.and_eq_true, List.all_eq_true, List.any_eq_true, checkPairs_exact]
  constructor
  · rintro ⟨⟨⟨single,order⟩,group⟩,req⟩
    refine ⟨single,order,group,?_⟩
    rintro hit ⟨q,hq,rfl⟩
    exact req q hq
  · intro h
    exact ⟨⟨⟨h.single,h.order⟩,h.group⟩,fun q hq => h.cover _ ⟨q,hq,rfl⟩⟩

def Table.lift (t : Table C) (body : P → List C) : Table P where
  single p := (body p).all t.single && checkPairs t.follow (body p) && checkPairs t.group (body p)
  follow p q := (body p).all (fun x => (body q).all (t.follow x))
  group p q := (body p).all (fun x => (body q).all (t.group x))
  required := t.required.map (fun q p => (body p).any q)

theorem Table.lift_meaning (t : Table C) (body : P → List C) :
    (t.lift body).meaning = pull t.meaning body := by
  unfold meaning lift pull
  congr 1
  · funext p
    apply propext
    simp [checkPairs_exact, and_assoc]
  · funext p q
    apply propext
    simp [across]
  · funext p q
    apply propext
    simp [across]
  · funext hit
    apply propext
    constructor
    · rintro ⟨q,hq,rfl⟩
      obtain ⟨r,hr,rfl⟩ := List.mem_map.mp hq
      refine ⟨(fun x => r x = true),⟨r,hr,rfl⟩,?_⟩
      funext p
      exact propext List.any_eq_true
    · rintro ⟨_,⟨q,hq,rfl⟩,rfl⟩
      refine ⟨_,List.mem_map_of_mem hq,?_⟩
      funext p
      exact propext List.any_eq_true.symm

private local instance {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (x y : M × V) : Decidable (a.Follow x y) := by
  unfold Modular.Ann.Follow
  infer_instance

private local instance {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (x y : M × V) : Decidable (a.Group x y) := by
  unfold Modular.Ann.Group
  infer_instance

/-- Enumeration is needed only to generate the mandatory-call rows. Method and
argument equality are used by the original Follow/Group semantics (shared buses). -/
def nativeTable {M V : Type} [DecidableEq M] [DecidableEq V] (a : Modular.Ann M)
    (methods : List M) : Table (M × V) where
  single _ := true
  follow x y := decide (a.Follow x y)
  group x y := decide (a.Group x y)
  required := (methods.filter a.alwaysEn).map (fun m x => decide (x.1 = m))

theorem nativeTable_meaning {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (methods : List M) (complete : ∀ m, a.alwaysEn m = true → m ∈ methods) :
    (nativeTable (V := V) a methods).meaning = ofAnn a := by
  unfold Table.meaning nativeTable ofAnn
  congr 1
  · funext x
    exact propext (by simp)
  · funext x y
    exact propext (by simp)
  · funext x y
    exact propext (by simp)
  · funext hit
    apply propext
    constructor
    · rintro ⟨_,hq,rfl⟩
      obtain ⟨m,hm,rfl⟩ := List.mem_map.mp hq
      exact ⟨m,(List.mem_filter.mp hm).2,by funext x; simp⟩
    · rintro ⟨m,hm,rfl⟩
      exact ⟨_,List.mem_map_of_mem (List.mem_filter.mpr ⟨complete m hm,hm⟩),by funext x; simp⟩

theorem check_exported_native {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (methods : List M) (complete : ∀ m, a.alwaysEn m = true → m ∈ methods)
    (body : P → List (M × V)) (owners) :
    ((nativeTable a methods).lift body).check owners = true ↔ Modular.Legal a (expand body owners) := by
  rw [Table.check_exact,Table.lift_meaning,nativeTable_meaning a methods complete,native_export_exact]

/-- This serialized boundary consists entirely of parent-side keys. Missing singles
and pairs impose no restriction. A required row lists its alternative witnesses. -/
structure PublicRows (P : Type) where
  excluded : List P
  forbiddenOrder : List (P × P)
  forbiddenGroup : List (P × P)
  required : List (List P)

def PublicRows.table [DecidableEq P] (r : PublicRows P) : Table P where
  single x := decide (x ∉ r.excluded)
  follow x y := decide ((x,y) ∉ r.forbiddenOrder)
  group x y := decide ((x,y) ∉ r.forbiddenGroup)
  required := r.required.map (fun keys x => decide (x ∈ keys))

private def rejectedPairs (keys : List P) (rel : P → P → Bool) : List (P × P) :=
  keys.flatMap (fun x => (keys.filter (fun y => !(rel x y))).map (fun y => (x,y)))

def tabulate (t : Table P) (keys : List P) : PublicRows P where
  excluded := keys.filter (fun x => !(t.single x))
  forbiddenOrder := rejectedPairs keys t.follow
  forbiddenGroup := rejectedPairs keys t.group
  required := t.required.map (fun q => keys.filter q)

private theorem rejected_exact (keys : List P) (full : ∀ x, x ∈ keys)
    (rel : P → P → Bool) (x y : P) :
    (x,y) ∈ rejectedPairs keys rel ↔ rel x y = false := by
  simp [rejectedPairs,full,List.mem_flatMap,List.mem_map]

theorem tabulate_meaning [DecidableEq P] (t : Table P) (keys : List P)
    (full : ∀ x, x ∈ keys) : (tabulate t keys).table.meaning = t.meaning := by
  unfold Table.meaning PublicRows.table tabulate
  congr 1
  · funext x
    exact propext (by simp [full])
  · funext x y
    exact propext (by simp [rejected_exact keys full])
  · funext x y
    exact propext (by simp [rejected_exact keys full])
  · funext hit
    apply propext
    constructor
    · rintro ⟨_,hr,rfl⟩
      obtain ⟨_,hrow,rfl⟩ := List.mem_map.mp hr
      obtain ⟨q,hq,rfl⟩ := List.mem_map.mp hrow
      exact ⟨q,hq,by funext x; simp [full]⟩
    · rintro ⟨q,hq,rfl⟩
      exact ⟨_,List.mem_map_of_mem (List.mem_map_of_mem hq),by funext x; simp [full]⟩

/-- Two separate stages. The producer proves that the shipped rows have the stated
meaning. The parent runs a Boolean checker over the rows and its own grouped calls.
One sound export supports all subsequent caller schedules. -/
theorem shipped_rows_exact {M V P : Type} [DecidableEq M] [DecidableEq V] [DecidableEq P]
    (a : Modular.Ann M) (methods : List M) (complete : ∀ m, a.alwaysEn m = true → m ∈ methods)
    (body : P → List (M × V)) (keys : List P) (full : ∀ x, x ∈ keys)
    (rows : PublicRows P)
    (exported : rows = tabulate ((nativeTable a methods).lift body) keys) (owners) :
    rows.table.check owners = true ↔ Modular.Legal a (expand body owners) := by
  rw [exported,Table.check_exact,tabulate_meaning _ _ full,Table.lift_meaning,
    nativeTable_meaning a methods complete,native_export_exact]

namespace Example

/-- A and B share a self-conflicting port. B and C share a second such port. -/
inductive EndPoint where | a | b | c deriving DecidableEq

private def ann : Modular.Ann Bool where
  prec _ _ := false
  sbr _ _ := false
  conf p q := decide (p = q)
  share _ := false
  hasEn _ := true
  alwaysEn _ := false
  alwaysRdy _ := true

private def body : EndPoint → List (Bool × Unit)
  | .a => [(false,())]
  | .b => [(false,()),(true,())]
  | .c => [(true,())]

/-- The executable client artifact names only the three public methods.
These cells include self-conflicts and both orientations, but do not make the
two distinct conflicts transitive. -/
def rows : PublicRows EndPoint :=
  let pairs := [(.a,.a),(.a,.b),(.b,.a),(.b,.b),(.b,.c),(.c,.b),(.c,.c)]
  ⟨[],pairs,pairs,[]⟩

private theorem export_rows :
    rows = tabulate ((nativeTable ann [false,true]).lift body) [.a,.b,.c] := by
  rfl

theorem reusable (owners : List (List EndPoint)) :
    rows.table.check owners = true ↔ Modular.Legal ann (expand body owners) :=
  shipped_rows_exact ann [false,true] (by intro m; cases m <;> simp [ann]) body
    [.a,.b,.c] (by intro x; cases x <;> simp) rows export_rows owners

theorem client_decisions :
    rows.table.check [[.a],[.c]] = true ∧ rows.table.check [[.c,.a]] = true ∧
    rows.table.check [[.a],[.b]] = false ∧ rows.table.check [[.b,.c]] = false := by decide

end Example

end Multicycle.PublicInteractions
