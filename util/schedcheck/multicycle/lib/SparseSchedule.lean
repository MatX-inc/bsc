import PublicInteractionCheck
import Multicycle.ProofAudit

namespace Multicycle.SparseSchedule

open PublicInteractions

/-- A free row needs no payload test and can be omitted entirely. -/
inductive Guard (A : Type) where
  | free
  | test (predicate : A → Bool)

def Guard.run : Guard A → A → Bool
  | .free, _ => true
  | .test p, a => p a

def Guard.both : Guard A → Guard A → Guard A
  | .free, y => y
  | x, .free => x
  | .test p, .test q => .test (fun x => p x && q x)

def Guard.on (g : Guard B) (f : A → B) : Guard A :=
  match g with
  | .free => .free
  | .test p => .test (p ∘ f)

@[simp] theorem Guard.both_run (g h : Guard A) (a : A) :
    (g.both h).run a = (g.run a && h.run a) := by cases g <;> cases h <;> simp [both,run]

@[simp] theorem Guard.on_run (g : Guard B) (f : A → B) (a : A) :
    (g.on f).run a = g.run (f a) := by cases g <;> rfl

def every (xs : List X) (f : X → Guard A) : Guard A :=
  xs.foldr (fun x tail => (f x).both tail) .free

theorem every_run (xs : List X) (f : X → Guard A) (a : A) :
    (every xs f).run a = xs.all (fun x => (f x).run a) := by
  induction xs with
  | nil => rfl
  | cons x xs ih =>
    simpa only [every,List.foldr_cons,Guard.both_run,List.all_cons] using
      (congrArg (fun v => (f x).run a && v) ih)

def orderedPairs (f : X → X → Guard A) : List X → Guard A
  | [] => .free
  | x::xs => (every xs (f x)).both (orderedPairs f xs)

theorem pairs_run (f : X → X → Guard A) (xs : List X) (a : A) :
    (orderedPairs f xs).run a = checkPairs (fun x y => (f x y).run a) xs := by
  induction xs with
  | nil => rfl
  | cons x xs ih => simp only [orderedPairs,Guard.both_run,every_run,ih,checkPairs]

structure Profile (M A : Type) where
  one : M → Guard A
  follow : M → M → Guard (A × A)
  group : M → M → Guard (A × A)
  required : List (M → Bool)

def Profile.table (p : Profile M A) : Table (M × A) where
  single x := (p.one x.1).run x.2
  follow x y := (p.follow x.1 y.1).run (x.2,y.2)
  group x y := (p.group x.1 y.1).run (x.2,y.2)
  required := p.required.map (fun q x => q x.1)

/-- Fixed call sites in one schedule specialization. Argument functions are
    pure and can carry full-width payloads without an enumeration. -/
abbrev Site (N A B : Type) := N × (A → B)
def callAt (arg : A) (s : Site N A B) : N × B := (s.1,s.2 arg)
def calls (body : M → List (Site N A B)) (x : M × A) := (body x.1).map (callAt x.2)

def cross (f : N → N → Guard (B × B)) (xs ys : List (Site N A B)) : Guard (A × A) :=
  every xs fun x => every ys fun y => (f x.1 y.1).on (fun ab => (x.2 ab.1,y.2 ab.2))

def withinOwner (f : N → N → Guard (B × B)) (xs : List (Site N A B)) : Guard A :=
  orderedPairs (fun x y => (f x.1 y.1).on (fun a => (x.2 a,y.2 a))) xs

def Profile.lift (p : Profile N B) (body : M → List (Site N A B)) : Profile M A where
  one m := ((every (body m) fun s => (p.one s.1).on s.2).both
    (withinOwner p.follow (body m))).both (withinOwner p.group (body m))
  follow m n := cross p.follow (body m) (body n)
  group m n := cross p.group (body m) (body n)
  required := p.required.map (fun q m => (body m).any (fun s => q s.1))

private theorem checkPairs_map (rel : Y → Y → Bool) (f : X → Y) (xs : List X) :
    checkPairs rel (xs.map f) = checkPairs (fun x y => rel (f x) (f y)) xs := by
  induction xs with
  | nil => rfl
  | cons _ _ ih => simp [checkPairs,ih,List.all_map,Function.comp_def]

/-- Lifting symbolic method-keyed checks computes the same public decisions
    as the existing expanded-call checker, for all values simultaneously. -/
theorem lift_table (p : Profile N B) (body : M → List (Site N A B)) :
    (p.lift body).table = p.table.lift (calls body) := by
  unfold Profile.table Profile.lift Table.lift
  congr 1
  · funext x
    simp [every_run,withinOwner,pairs_run,calls,checkPairs_map,callAt,List.all_map,Function.comp_def]
  · funext x y
    simp [cross,every_run,calls,callAt,List.all_map,Function.comp_def]
  · funext x y
    simp [cross,every_run,calls,callAt,List.all_map,Function.comp_def]
  · simp [List.map_map,List.any_map,calls,callAt,Function.comp_def]

/-- Only method names are enumerated. Payload tests are carried at the keys
    on which they are needed. A missing key denotes no restriction. -/
structure Rows (M A : Type) where
  singles : List (M × (A → Bool))
  ordered : List ((M × M) × (A × A → Bool))
  grouped : List ((M × M) × (A × A → Bool))
  required : List (List M)

def rowsFor (keys : List K) (g : K → Guard A) : List (K × (A → Bool)) :=
  keys.filterMap fun k => match g k with
    | .free => none
    | .test f => some (k,f)

def atKey [DecidableEq K] (rows : List (K × (A → Bool))) (k : K) : Guard A :=
  every (rows.filter (fun r => decide (r.1 = k))) (fun r => .test r.2)

theorem rowsFor_exact [DecidableEq K] (keys : List K) (full : ∀ k, k ∈ keys)
    (g : K → Guard A) (k : K) (a : A) :
    (atKey (rowsFor keys g) k).run a = (g k).run a := by
  apply Bool.eq_iff_iff.mpr
  unfold atKey
  rw [every_run]
  simp only [List.all_eq_true,List.mem_filter,decide_eq_true_eq]
  constructor
  · intro h
    cases eq : g k with
    | free => rfl
    | test f =>
      apply h (k,f)
      exact ⟨List.mem_filterMap.mpr ⟨k,full k,by simp [eq]⟩,rfl⟩
  · intro h r hr
    obtain ⟨mem, key⟩ := hr
    obtain ⟨j, _, row⟩ := List.mem_filterMap.mp mem
    cases eq : g j with
    | free => simp [eq] at row
    | test f =>
      simp only [eq,Option.some.injEq] at row
      cases row
      cases key
      simpa [eq,Guard.run] using h

def keys2 (ms : List M) := ms.flatMap (fun m => ms.map (fun n => (m,n)))

def Profile.export [DecidableEq M] (p : Profile M A) (ms : List M) : Rows M A where
  singles := rowsFor ms p.one
  ordered := rowsFor (keys2 ms) (fun mn => p.follow mn.1 mn.2)
  grouped := rowsFor (keys2 ms) (fun mn => p.group mn.1 mn.2)
  required := p.required.map (fun q => ms.filter q)

def Rows.profile [DecidableEq M] (r : Rows M A) : Profile M A where
  one := atKey r.singles
  follow m n := atKey r.ordered (m,n)
  group m n := atKey r.grouped (m,n)
  required := r.required.map (fun ms m => decide (m ∈ ms))

theorem export_table [DecidableEq M] (p : Profile M A) (ms : List M) (full : ∀ m, m ∈ ms) :
    ((p.export ms).profile).table = p.table := by
  have full2 : ∀ k : M × M, k ∈ keys2 ms := by
    rintro ⟨m,n⟩
    exact List.mem_flatMap.mpr ⟨m,full m,List.mem_map.mpr ⟨n,full n,rfl⟩⟩
  unfold Profile.table Profile.export Rows.profile
  congr 1
  · funext x; exact rowsFor_exact ms full _ _ _
  · funext x y; exact rowsFor_exact _ full2 _ _ _
  · funext x y; exact rowsFor_exact _ full2 _ _ _
  · simp [List.map_map,Function.comp_def,full]

def Rows.check [DecidableEq M] (r : Rows M A) := r.profile.table.check

theorem export_lift_exact [DecidableEq M] (p : Profile N B) (body : M → List (Site N A B))
    (ms : List M) (full : ∀ m, m ∈ ms) (traffic : List (List (M × A))) :
    ((p.lift body).export ms).check traffic = true ↔
      p.table.check (expand (calls body) traffic) = true := by
  rw [Rows.check,export_table _ _ full,lift_table,Table.check_exact,Table.lift_meaning,
    pull_exact,Table.check_exact]

/-- Native SB, conflict and repeated-use argument restrictions in one directed row. -/
def nativeFollow {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (m n : M) : Guard (V × V) :=
  if (m ≠ n ∧ a.prec n m = true) ∨ a.conf m n = true ∨ a.conf n m = true then
    .test (fun _ => false)
  else if m = n ∧ a.share m = true then .test (fun v => decide (v.1 = v.2))
  else .free

def nativeGroup {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (m n : M) : Guard (V × V) :=
  if a.sbr m n || a.sbr n m then .test (fun _ => false) else nativeFollow a m n

theorem nativeFollow_exact {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (m n : M) (x y : V) :
    (nativeFollow a m n).run (x,y) = true ↔ a.Follow (m,x) (n,y) := by
  by_cases same : m = n
  · subst n
    cases c : a.conf m m <;> cases sh : a.share m <;>
      simp [nativeFollow,Modular.Ann.Follow,Guard.run,c,sh]
  · cases pr : a.prec n m <;> cases c : a.conf m n <;> cases d : a.conf n m <;>
      simp [nativeFollow,Modular.Ann.Follow,Guard.run,pr,c,d,same]

theorem nativeGroup_exact {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (m n : M) (x y : V) :
    (nativeGroup a m n).run (x,y) = true ↔ a.Group (m,x) (n,y) := by
  cases s : a.sbr m n <;> cases t : a.sbr n m <;>
    simp [nativeGroup,Modular.Ann.Group,s,t,nativeFollow_exact] <;> rfl

def fromNative {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (methods : List M) : Profile M V where
  one _ := .free
  follow := nativeFollow a
  group := nativeGroup a
  required := (methods.filter a.alwaysEn).map (fun m n => decide (n = m))

theorem fromNative_table {M V : Type} [DecidableEq M] [DecidableEq V]
    (a : Modular.Ann M) (methods : List M) :
    (fromNative (V := V) a methods).table = nativeTable a methods := by
  unfold Profile.table fromNative nativeTable
  congr 1
  · funext x y
    exact Bool.eq_iff_iff.mpr ((nativeFollow_exact a x.1 y.1 x.2 y.2).trans (by simp))
  · funext x y
    exact Bool.eq_iff_iff.mpr ((nativeGroup_exact a x.1 y.1 x.2 y.2).trans (by simp))
  · simp [List.map_map,Function.comp_def]

/-- All parent call lists, owner groupings and payloads share one exported interface.
    Only public method names are enumerated. -/
theorem export_native_exact {N M A B : Type} [DecidableEq N] [DecidableEq M] [DecidableEq B]
    (a : Modular.Ann N) (methods : List N) (complete : ∀ m, a.alwaysEn m = true → m ∈ methods)
    (body : M → List (Site N A B)) (ms : List M) (full : ∀ m, m ∈ ms)
    (traffic : List (List (M × A))) :
    (((fromNative (V := B) a methods).lift body).export ms).check traffic = true ↔
      Modular.Legal a (expand (calls body) traffic) := by
  rw [export_lift_exact _ _ _ full,fromNative_table,Table.check_exact,
    nativeTable_meaning a methods complete,native_exact]

/-- The grandparent consumes the actual shipped middle rows, including argument
    restrictions, without access to the middle implementation at checking time. -/
theorem reexport_exact {C M T A B D : Type} [DecidableEq M] [DecidableEq T]
    (p : Profile C D) (inner : M → List (Site C B D)) (outer : T → List (Site M A B))
    (mid : List M) (mf : ∀ m, m ∈ mid) (top : List T) (tf : ∀ t, t ∈ top)
    (traffic : List (List (T × A))) :
    (((((p.lift inner).export mid).profile).lift outer).export top).check traffic = true ↔
      p.table.check (expand (calls inner) (expand (calls outer) traffic)) = true := by
  rw [export_lift_exact _ _ _ tf,export_table _ _ mf,lift_table,Table.check_exact,
    Table.lift_meaning,pull_exact,Table.check_exact]

/-- Bound on method-key rows, independent of the size of the payload domain.
    The bound says nothing about the cost of evaluating an individual guard. -/
theorem export_size [DecidableEq M] (p : Profile M A) (ms : List M) :
    (p.export ms).singles.length ≤ ms.length ∧
    (p.export ms).ordered.length ≤ ms.length * ms.length ∧
    (p.export ms).grouped.length ≤ ms.length * ms.length := by
  have sq : (keys2 ms).length = ms.length * ms.length := by
    suffices all : ∀ ys : List M, (ys.flatMap (fun m => ms.map (fun n => (m,n)))).length = ys.length * ms.length from all ms
    intro ys
    induction ys with
    | nil => simp
    | cons y ys ih => simp [ih,Nat.add_mul,Nat.add_comm]
  refine ⟨List.length_filterMap_le ..,?_,?_⟩ <;> rw [← sq] <;> apply List.length_filterMap_le

end Multicycle.SparseSchedule

#audit_multicycle
