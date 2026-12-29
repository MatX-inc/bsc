import Multicycle.Calendar
import Multicycle.ProofAudit

/-! Public guarded exceptions for fixed-offset method calendars.
    Selectors contain only method names. Each row is an independent
    restriction. Omitting a pair adds no restriction. An observation
    fixes the guards for one calendar, shared by all its uses. -/
namespace Multicycle.Annotations.CalendarSyntax
open Calendar
universe u v w
variable {P : Type u} {G : Type v}

/-- Guard keys belong to the public observation alphabet. -/
inductive Guard (G : Type v) where
  | always
  | signal (key : G)
  | neg (g : Guard G)
  | both (g h : Guard G)
  deriving Repr

def Guard.eval (view : G → Bool) : Guard G → Bool
  | .always => true
  | .signal k => view k
  | .neg g => !(g.eval view)
  | .both g h => g.eval view && h.eval view

/-- The two kinds of exception have separate effects. A window tests
    signed target minus source lag, with inclusive bounds on rank lag.
    Same-owner separation applies at every lag within that owner only. -/
inductive Limit where
  | window (atLag : Window)
  | sameOwner
  deriving Repr

structure Clause (P : Type u) (G : Type v) where
  sources : List P
  targets : List P
  deny : Limit
  guard : Guard G := .always
  deriving Repr

structure Spec (P : Type u) (G : Type v) where
  domain : List P
  clauses : List (Clause P G) := []
  deriving Repr

namespace Clause

def forbidAt (sources targets : List P) (cycles : Int)
    (lo hi : Option Int := none) (guard : Guard G := .always) : Clause P G :=
  ⟨sources,targets,.window ⟨cycles,lo,hi⟩,guard⟩

def separate (sources targets : List P) (guard : Guard G := .always) : Clause P G :=
  ⟨sources,targets,.sameOwner,guard⟩

/-- A backend can expand the Cartesian product for the legacy table. -/
def pairs (e : Clause P G) (view : G → Bool) : List (P × P) :=
  if e.guard.eval view then
    e.sources.flatMap fun p => e.targets.map (p,·)
  else []

def rows (e : Clause P G) (view : G → Bool) : List (Row P) :=
  match e.deny with
  | .window w => (e.pairs view).map fun pq => ⟨pq.1,pq.2,w⟩
  | .sameOwner => []

def exclusions (e : Clause P G) (view : G → Bool) : List (P × P) :=
  match e.deny with
  | .window _ => []
  | .sameOwner => e.pairs view

variable [DecidableEq P]

/-- The direct evaluator never enumerates the Cartesian product. -/
def selects (e : Clause P G) (view : G → Bool) (p q : P) : Bool :=
  e.guard.eval view && decide (p ∈ e.sources) && decide (q ∈ e.targets)

def blocks (e : Clause P G) (view : G → Bool) (p q : P) (d : Delta) : Bool :=
  match e.deny with
  | .window w => e.selects view p q && w.hit d
  | .sameOwner => false

def separates (e : Clause P G) (view : G → Bool) (p q : P) : Bool :=
  match e.deny with
  | .window _ => false
  | .sameOwner => e.selects view p q

theorem pairs_iff (e : Clause P G) (view : G → Bool) (p q : P) :
    (p,q) ∈ e.pairs view ↔ e.selects view p q = true := by
  cases h : e.guard.eval view <;> simp [pairs,selects,h]

theorem rows_exact (e : Clause P G) (view : G → Bool) (p q : P) (d : Delta) :
    tableBad (e.rows view) p q d = e.blocks view p q d := by
  apply Bool.eq_iff_iff.mpr
  cases h : e.deny with
  | sameOwner => simp [rows,blocks,h,tableBad]
  | window w =>
    simp only [rows,blocks,h,tableBad,List.any_eq_true,List.mem_map,
      Bool.and_eq_true,decide_eq_true_eq]
    constructor
    · rintro ⟨_,⟨⟨a,b⟩,mem,rfl⟩,⟨rfl,rfl⟩,hit⟩
      exact ⟨(pairs_iff ..).mp mem,hit⟩
    · rintro ⟨ok,hit⟩
      exact ⟨_,⟨(p,q),(pairs_iff ..).mpr ok,rfl⟩,⟨rfl,rfl⟩,hit⟩

theorem exclusions_iff (e : Clause P G) (view : G → Bool) (p q : P) :
    (p,q) ∈ e.exclusions view ↔ e.separates view p q = true := by
  cases h : e.deny <;> simp [exclusions,separates,h,pairs_iff]

end Clause

def Spec.lower (s : Spec P G) (view : G → Bool) : Table P where
  enabled := s.domain
  rows := s.clauses.flatMap (·.rows view)
  separate := s.clauses.flatMap (·.exclusions view)

private def fromRow (r : Row P) : Clause P G := ⟨[r.source],[r.target],.window r.window,.always⟩
private def fromPair (pair : P × P) : Clause P G := .separate [pair.1] [pair.2]

/-- No equality test or well-formedness hypothesis is required to
    translate a legacy table. Empty and overlapping selectors are legal. -/
def ofTable (t : Table P) : Spec P G :=
  ⟨t.enabled,t.rows.map fromRow ++ t.separate.map fromPair⟩

/-- Literal round trip, including list order, unused names, duplicate
    and self rows, asymmetric entries, and even empty rank windows. -/
theorem lower_ofTable (t : Table P) (view : G → Bool) :
    (ofTable t).lower view = t := by
  obtain ⟨enabled,rows,separate⟩ := t
  have time :
      ((rows.map fromRow).flatMap (·.rows view) = rows) ∧
      ((rows.map fromRow).flatMap (·.exclusions view) = []) := by
    induction rows with
    | nil => simp
    | cons x xs ih =>
      rcases x with ⟨_,_,_⟩
      simp only [List.map_cons,List.flatMap_cons,ih.1,ih.2]
      exact ⟨rfl,rfl⟩
  have owner :
      ((separate.map fromPair).flatMap (·.rows view) = []) ∧
      ((separate.map fromPair).flatMap (·.exclusions view) = separate) := by
    induction separate with
    | nil => simp
    | cons x xs ih =>
      rcases x with ⟨_,_⟩
      simp only [List.map_cons,List.flatMap_cons,ih.1,ih.2]
      exact ⟨rfl,rfl⟩
  simp only [ofTable,Spec.lower,List.flatMap_append,time.1,time.2,owner.1,owner.2,
    List.append_nil,List.nil_append]

namespace Spec
variable [DecidableEq P]

def contract (s : Spec P G) (view : G → Bool) : Contract P where
  allow p := decide (p ∈ s.domain)
  bad p q d := s.clauses.any fun e => e.blocks view p q d
  separate p q := s.clauses.any fun e => e.separates view p q

theorem contract_exact (s : Spec P G) (view : G → Bool) :
    (s.lower view).contract = s.contract view := by
  have timing : tableBad (s.lower view).rows = (s.contract view).bad := by
    funext p q d
    apply Bool.eq_iff_iff.mpr
    change ((s.clauses.flatMap (·.rows view)).any _) = true ↔
        s.clauses.any (fun e => e.blocks view p q d) = true
    simp only [List.any_eq_true,List.mem_flatMap]
    constructor
    · rintro ⟨x,⟨e,mem,hx⟩,hit⟩
      refine ⟨e,mem,?_⟩
      rw [← Clause.rows_exact]
      exact List.any_eq_true.mpr ⟨x,hx,hit⟩
    · rintro ⟨e,mem,he⟩
      rw [← Clause.rows_exact] at he
      obtain ⟨x,hx,hit⟩ := List.any_eq_true.mp he
      exact ⟨x,⟨e,mem,hx⟩,hit⟩
  have sep : (fun p q => decide ((p,q) ∈ (s.lower view).separate)) = (s.contract view).separate := by
    funext p q
    apply Bool.eq_iff_iff.mpr
    simp only [lower,contract,decide_eq_true_eq,List.mem_flatMap,List.any_eq_true,Clause.exclusions_iff]
  unfold Table.contract
  rw [timing,sep]
  rfl

def timing (s : Spec P G) (view : G → Bool) (xs : List (Call P)) : Bool :=
  check (s.contract view).toTiming xs

def ownership (s : Spec P G) (view : G → Bool) (xs : List (Call P)) : Bool :=
  ownerCheck (s.contract view) xs

/-- Each inner list is one owner. Timing sees all occurrences. Ownership
    restarts at each group, including groups at identical cuts. -/
def traffic (s : Spec P G) (view : G → Bool) (owners : List (List (Call P))) : Bool :=
  s.timing view owners.flatten && owners.all (s.ownership view)

theorem timing_exact (s : Spec P G) (view : G → Bool) (xs : List (Call P)) :
    s.timing view xs = check (s.lower view).contract.toTiming xs := by
  rw [contract_exact]; rfl

theorem owner_exact (s : Spec P G) (view : G → Bool) (xs : List (Call P)) :
    s.ownership view xs = ownerCheck (s.lower view).contract xs := by
  rw [contract_exact]; rfl

theorem traffic_exact (s : Spec P G) (view : G → Bool) (owners : List (List (Call P))) :
    s.traffic view owners =
      (check (s.lower view).contract.toTiming owners.flatten &&
       owners.all (ownerCheck (s.lower view).contract)) := by
  rw [contract_exact]; rfl

/-- The pair predicate checks both orientations with their respective
    signed lags. It is applied to list positions, even when calls agree. -/
theorem timing_iff (s : Spec P G) (view : G → Bool) (xs : List (Call P)) :
    s.timing view xs = true ↔
    (∀ x ∈ xs, x.port ∈ s.domain) ∧
    xs.Pairwise (fun a b =>
      (∀ e ∈ s.clauses, e.blocks view a.port b.port (lag a.atCut b.atCut) = false) ∧
      (∀ e ∈ s.clauses, e.blocks view b.port a.port (lag b.atCut a.atCut) = false)) := by
  simp [timing,check_spec,contract,pairOK,List.any_eq_false]

/-- Owner-local reuse of the same public port is always forbidden.
    A directed separation clause excludes either textual order. -/
theorem owner_iff (s : Spec P G) (view : G → Bool) (xs : List (Call P)) :
    s.ownership view xs = true ↔
    (xs.map Call.port).Nodup ∧ (∀ x ∈ xs, x.port ∈ s.domain) ∧
    xs.Pairwise (fun a b =>
      (∀ e ∈ s.clauses, e.separates view a.port b.port = false) ∧
      (∀ e ∈ s.clauses, e.separates view b.port a.port = false)) := by
  let base : Timing P := ⟨(s.contract view).allow,fun p q _ => (s.contract view).separate p q⟩
  refine (check_self base xs).trans ?_
  simp [base,check_spec,contract,pairOK,List.any_eq_false]

/-- Explicit fixed-offset specialization and export. The result is an
    ordinary finite table of the parent's names. No guard is carried over
    as an implicit requirement on the caller of the parent. -/
def exportAt {Q : Type w} [DecidableEq Q] (s : Spec P G) (view : G → Bool)
    (methods : List Q) (body : Q → List (Call P)) : Table Q :=
  compileTable methods (s.lower view) body

theorem export_timing {Q : Type w} [DecidableEq Q] (s : Spec P G) (view : G → Bool)
    (methods : List Q) (body : Q → List (Call P)) (xs : List (Call Q))
    (known : ∀ x ∈ xs, x.port ∈ methods) :
    check (s.exportAt view methods body).contract.toTiming xs = true ↔
    s.timing view (expand body xs) = true ∧ ∀ x ∈ xs, s.ownership view (body x.port) = true := by
  unfold exportAt
  rw [Calendar.sealed_timing _ _ _ known, contract_exact]
  rfl

theorem export_owner {Q : Type w} [DecidableEq Q] (s : Spec P G) (view : G → Bool)
    (methods : List Q) (body : Q → List (Call P)) (xs : List (Call Q))
    (known : ∀ x ∈ xs, x.port ∈ methods) :
    ownerCheck (s.exportAt view methods body).contract xs = true ↔
    ((xs.map Call.port).Nodup ∧ s.ownership view (expand body xs) = true) ∧
    ∀ x ∈ xs, s.timing view (body x.port) = true := by
  unfold exportAt
  rw [Calendar.sealed_ownership _ _ _ known, contract_exact]
  rfl

end Spec

variable [DecidableEq P]

theorem legacy_contract (t : Table P) (view : G → Bool) :
    (ofTable t).contract view = t.contract := by
  rw [← Spec.contract_exact,lower_ofTable]

theorem legacy_traffic (t : Table P) (view : G → Bool) (owners : List (List (Call P))) :
    (ofTable t).traffic view owners =
      (check t.contract.toTiming owners.flatten && owners.all (ownerCheck t.contract)) := by
  rw [Spec.traffic_exact,lower_ofTable]

namespace Example

inductive Port | put | alias | get | peek | disabled deriving DecidableEq, Repr
inductive Key | shared | bypass deriving DecidableEq, Repr

def api : Spec Port Key where
  domain := [.put,.alias,.get,.peek]
  clauses := [
    .forbidAt [.put,.alias] [.get,.peek] (-2) (some (-1)) (some 0)
      (.both (.signal .shared) (.neg (.signal .bypass))),
    .forbidAt [.get] [.get] 0,
    .separate [.put] [.alias,.peek]
  ]

def pins (shared bypass : Bool) : Key → Bool
  | .shared => shared
  | .bypass => bypass

def put : Call Port := ⟨.put,⟨5,2⟩⟩
def get (r : Nat) : Call Port := ⟨.get,⟨3,r⟩⟩
def alias : Call Port := ⟨.alias,⟨3,1⟩⟩

/-- Both endpoints of the rank interval are forbidden. Changing the
    list order preserves the physical lag test. -/
theorem signed :
    api.timing (pins true false) [put,get 1] = false ∧
    api.timing (pins true false) [get 2,put] = false ∧
    api.timing (pins true false) [put,get 3] = true ∧
    api.timing (pins true true) [put,get 1] = true ∧
    api.timing (pins false false) [put,get 2] = true := by decide

/-- Explicit self timing can restrict separate owners. An omitted
    self timing still leaves the built-in one-use ownership rule. -/
theorem owners :
    api.traffic (pins false false) [[get 1],[get 1]] = false ∧
    api.traffic (pins false false) [[put],[],[put]] = true ∧
    api.traffic (pins false false) [[put,⟨.put,⟨12,0⟩⟩]] = false ∧
    api.traffic (pins true false) [[put],[alias]] = true ∧
    api.traffic (pins true false) [[alias,put]] = false ∧
    api.traffic (pins true false) [[⟨.disabled,⟨0,0⟩⟩]] = false := by decide

theorem sizes :
    api.clauses.length = 3 ∧ (api.lower (pins true false)).rows.length = 5 ∧
    (api.lower (pins true false)).separate.length = 2 ∧
    (api.lower (pins true true)).rows.length = 1 := by decide

end Example
end Multicycle.Annotations.CalendarSyntax
#audit_multicycle
