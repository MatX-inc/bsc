import Std

/-! Fixed-offset method calendars. The parent hides its call sites when it exports a finite table. -/
namespace Multicycle.Calendar

structure Cut where
  cycle : Nat
  rank : Nat
  deriving DecidableEq, Repr, Inhabited

structure Delta where
  cycle : Int
  rank : Int
  deriving DecidableEq, Repr, Inhabited

structure Call (P : Type u) where
  port : P
  atCut : Cut
  deriving DecidableEq, Repr

def lag (l r : Cut) : Delta := ⟨(r.cycle : Int) - l.cycle, (r.rank : Int) - l.rank⟩

def translate (d : Delta) (l r : Cut) : Delta :=
  ⟨d.cycle + r.cycle - l.cycle, d.rank + r.rank - l.rank⟩

def shift (base : Cut) (s : Call P) : Call P :=
  ⟨s.port, ⟨base.cycle + s.atCut.cycle, base.rank + s.atCut.rank⟩⟩

@[simp] theorem shift_port (l : Cut) (x : Call P) : (shift l x).port = x.port := rfl

@[simp] theorem lag_shifts (l r : Cut) (a : Call P) (b : Call Q) :
    lag (shift l a).atCut (shift r b).atCut = translate (lag l r) a.atCut b.atCut := by
  simp [lag, shift, translate, Int.natCast_add]; constructor <;> omega

@[simp] theorem translate_zero (l r : Cut) : translate ⟨0,0⟩ l r = lag l r := by
  simp [translate, lag]

abbrev Bad (P : Type u) := P → P → Delta → Bool

structure Timing (P : Type u) where
  allow : P → Bool
  bad : Bad P

def pairOK (bad : Bad P) (l r : Call P) : Bool :=
  !bad l.port r.port (lag l.atCut r.atCut) && !bad r.port l.port (lag r.atCut l.atCut)

def check (C : Timing P) (xs : List (Call P)) : Bool :=
  xs.all (fun c => C.allow c.port) && decide (xs.Pairwise fun a b => pairOK C.bad a b = true)

theorem check_spec : check C xs = true ↔
    (∀ a ∈ xs, C.allow a.port = true) ∧ xs.Pairwise (fun a b => pairOK C.bad a b = true) := by
  simp [check]

def expand (body : P → List (Call Q)) (xs : List (Call P)) : List (Call Q) :=
  xs.flatMap fun x => (body x.port).map (shift x.atCut)

def exportBad (bad : Bad Q) (body : P → List (Call Q)) (p q : P) (d : Delta) : Bool :=
  (body p).any fun a => (body q).any fun b => bad a.port b.port (translate d a.atCut b.atCut)

def exportTiming (C : Timing Q) (body : P → List (Call Q)) : Timing P :=
  ⟨fun p => check C (body p), exportBad C.bad body⟩

theorem block_pair (bad : Bad Q) (body : P → List (Call Q)) (x y : Call P) :
    pairOK (exportBad bad body) x y = true ↔
      ∀ a ∈ body x.port, ∀ b ∈ body y.port,
        pairOK bad (shift x.atCut a) (shift y.atCut b) = true := by
  simp [pairOK, exportBad]
  grind

theorem check_shift (C : Timing Q) (xs : List (Call Q)) (base : Cut) :
    check C (xs.map (shift base)) = check C xs := by
  have h (l r : Call Q) : pairOK C.bad (shift base l) (shift base r) = pairOK C.bad l r := by
    have zero : lag base base = ⟨0, 0⟩ := by simp [lag]
    simp only [pairOK, shift_port, lag_shifts, zero, translate_zero]
  apply Bool.eq_iff_iff.mpr
  simp [check_spec, List.pairwise_map, h]

theorem check_append (C : Timing Q) (xs ys : List (Call Q)) :
    check C (xs ++ ys) = true ↔ check C xs = true ∧ check C ys = true ∧
      ∀ a ∈ xs, ∀ b ∈ ys, pairOK C.bad a b = true := by
  simp only [check_spec, List.pairwise_append, List.mem_append]
  grind

/-- Checking individual parent launches with the exported contract is exactly checking all physical
    child calls, including two otherwise identical occurrences in different positions in the list. -/
theorem check_expand (C : Timing Q) (body : P → List (Call Q)) (xs : List (Call P)) :
    check (exportTiming C body) xs = check C (expand body xs) := by
  apply Bool.eq_iff_iff.mpr
  induction xs with
  | nil => simp [check, expand]
  | cons x xs ih =>
    rw [show expand body (x :: xs) = (body x.port).map (shift x.atCut) ++ expand body xs by rfl,
        check_append, check_shift, ← ih]
    have cross : (∀ y ∈ xs, pairOK (exportBad C.bad body) x y = true) ↔
        ∀ a ∈ (body x.port).map (shift x.atCut), ∀ b ∈ expand body xs, pairOK C.bad a b = true := by
      constructor
      · intro h a ha b hb
        obtain ⟨u, hu, rfl⟩ := List.mem_map.mp ha
        obtain ⟨y, hy, hb⟩ := List.mem_flatMap.mp hb
        obtain ⟨v, hv, rfl⟩ := List.mem_map.mp hb
        exact (block_pair _ _ _ _).mp (h y hy) u hu v hv
      · intro h y hy
        apply (block_pair _ _ _ _).mpr
        intro u hu v hv
        exact h _ (List.mem_map.mpr ⟨u, hu, rfl⟩) _
          (List.mem_flatMap.mpr ⟨y, hy, List.mem_map.mpr ⟨v, hv, rfl⟩⟩)
    have consCheck (c : Timing P) : check c (x :: xs) = true ↔
        c.allow x.port = true ∧ (∀ y ∈ xs, pairOK c.bad x y = true) ∧ check c xs = true := by
      simp only [check_spec, List.mem_cons, forall_eq_or_imp, List.pairwise_cons]
      grind
    rw [consCheck]
    change (check C (body x.port) = true ∧ _ ∧ _) ↔ _
    grind [exportTiming]

def ownerTiming [DecidableEq P] (allow : P → Bool) (sep : P → P → Bool) : Timing P :=
  ⟨allow, fun p q _ => decide (p=q) || sep p q⟩

def separateExport [DecidableEq Q] (sep : Q → Q → Bool) (body : P → List (Call Q)) (p q : P) : Bool :=
  exportBad (ownerTiming (fun _ => true) sep).bad body p q ⟨0,0⟩

structure Contract (P : Type u) extends Timing P where
  separate : P → P → Bool

def ownerCheck [DecidableEq P] (C : Contract P) (xs : List (Call P)) : Bool :=
  check (ownerTiming C.allow C.separate) xs

def exportContract [DecidableEq Q] (C : Contract Q) (body : P → List (Call Q)) : Contract P where
  allow p := check C.toTiming (body p) && ownerCheck C (body p)
  bad := exportBad C.bad body
  separate := separateExport C.separate body

theorem check_add_allow (C : Timing P) (extra : P → Bool) (xs : List (Call P)) :
    check ⟨fun p => C.allow p && extra p, C.bad⟩ xs = true ↔
      check C xs = true ∧ ∀ x ∈ xs, extra x.port = true := by
  simp only [check_spec, Bool.and_eq_true]
  grind

/-- Across owners, timing covers the full expansion. Only calls of the same body share the
    one-use-per-port and inter-port ownership restrictions. -/
theorem timing_and_ownership [DecidableEq Q] (C : Contract Q) (body : P → List (Call Q))
    (xs : List (Call P)) :
    check (exportContract C body).toTiming xs = true ↔
    check C.toTiming (expand body xs) = true ∧ ∀ x ∈ xs, ownerCheck C (body x.port) = true := by
  exact (check_add_allow (exportTiming C.toTiming body) (fun p => ownerCheck C (body p)) xs).trans
    (by rw [check_expand])

/-- Adding a timing-independent self-conflict excludes repeated public names in one owner.
    Duplicates at separate cycles are still duplicates of the same physical port. -/
theorem check_self [DecidableEq P] (C : Timing P) (xs : List (Call P)) :
    check ⟨C.allow, fun p q d => decide (p=q) || C.bad p q d⟩ xs = true ↔
      (xs.map Call.port).Nodup ∧ check C xs = true := by
  have rel :
      (fun a b : Call P => pairOK (fun p q d => decide (p=q) || C.bad p q d) a b = true) =
      (fun a b => a.port ≠ b.port ∧ pairOK C.bad a b = true) := by
    funext a b
    apply propext
    by_cases e : a.port = b.port
    · simp [pairOK, e]
    · simp [pairOK, e, Ne.symm e]
  simp only [check_spec, rel, List.pairwise_and_iff, List.Nodup, List.pairwise_map]
  grind

theorem one_owner_exact [DecidableEq P] [DecidableEq Q]
    (C : Contract Q) (body : P → List (Call Q)) (xs : List (Call P)) :
    check (ownerTiming (fun p => ownerCheck C (body p)) (separateExport C.separate body)) xs = true ↔
      (xs.map Call.port).Nodup ∧ ownerCheck C (expand body xs) = true := by
  let child := ownerTiming C.allow C.separate
  have h := check_self (exportTiming child body) xs
  rw [check_expand] at h
  exact h


structure Window where
  cycle : Int
  lo : Option Int
  hi : Option Int
  deriving DecidableEq, Repr

structure Row (P : Type u) where
  source : P
  target : P
  window : Window
  deriving DecidableEq, Repr

def Window.hit (w : Window) (d : Delta) : Bool :=
  decide (d.cycle = w.cycle ∧ w.lo.getD d.rank ≤ d.rank ∧ d.rank ≤ w.hi.getD d.rank)

def moveWindow (w : Window) (l r : Cut) : Window :=
  ⟨w.cycle + l.cycle - r.cycle,
   w.lo.map (fun n => n + l.rank - r.rank),
   w.hi.map (fun n => n + l.rank - r.rank)⟩

theorem move_hit (w : Window) (l r : Cut) (d : Delta) :
    (moveWindow w l r).hit d = w.hit (translate d l r) := by
  apply Bool.eq_iff_iff.mpr
  simp only [Window.hit, decide_eq_true_eq]
  obtain ⟨k, lo, hi⟩ := w
  cases lo <;> cases hi <;> simp [moveWindow, translate] <;> omega

def tableBad [DecidableEq P] (rows : List (Row P)) (p q : P) (d : Delta) : Bool :=
  rows.any fun row => decide (row.source = p ∧ row.target = q) && row.window.hit d

def windows [DecidableEq Q] (rows : List (Row Q)) (body : P → List (Call Q)) (p q : P) :
    List Window :=
  (body p).flatMap fun l => (body q).flatMap fun r =>
    (rows.filter fun row => decide (row.source = l.port ∧ row.target = r.port)).map
      fun row => moveWindow row.window l.atCut r.atCut

theorem windows_exact [DecidableEq Q] (rows : List (Row Q)) (body : P → List (Call Q))
    (p q : P) (d : Delta) :
    ((windows rows body p q).any (·.hit d)) = exportBad (tableBad rows) body p q d := by
  apply Bool.eq_iff_iff.mpr
  simp [windows, exportBad, tableBad, List.any_eq_true, move_hit]

def project [DecidableEq Q] (methods : List P) (rows : List (Row Q)) (body : P → List (Call Q)) :
    List (Row P) :=
  methods.flatMap fun p => methods.flatMap fun q =>
    (windows rows body p q).map fun window => ⟨p, q, window⟩

theorem project_exact [DecidableEq P] [DecidableEq Q] (rows : List (Row Q))
    (body : P → List (Call Q)) (hp : p ∈ methods) (hq : q ∈ methods) (d : Delta) :
    tableBad (project methods rows body) p q d = exportBad (tableBad rows) body p q d := by
  rw [← windows_exact]
  apply Bool.eq_iff_iff.mpr
  simp [project, tableBad, List.any_eq_true]
  constructor
  · rintro ⟨a, ha, b, hb, w, hw, eqs, hit⟩
    obtain ⟨rfl, rfl⟩ := eqs
    exact ⟨w, hw, hit⟩
  · rintro ⟨w, hw, hit⟩
    exact ⟨p,hp,q,hq,w,hw,⟨rfl,rfl⟩,hit⟩

/-- The only type mentioned by a compiled table is the public port type. -/
structure Table (P : Type u) where
  enabled : List P
  rows : List (Row P)
  separate : List (P × P)
  deriving Repr

def Table.contract [DecidableEq P] (t : Table P) : Contract P where
  allow p := decide (p ∈ t.enabled)
  bad := tableBad t.rows
  separate p q := decide ((p,q) ∈ t.separate)

def compileTable [DecidableEq P] [DecidableEq Q] (methods : List P) (t : Table Q)
    (body : P → List (Call Q)) : Table P :=
  let e := exportContract t.contract body
  ⟨methods.filter e.allow, project methods t.rows body,
   methods.flatMap fun p => (methods.filter fun q => p != q && e.separate p q).map (p, ·)⟩

theorem sealed_allow [DecidableEq P] [DecidableEq Q] (methods : List P) (t : Table Q)
    (body : P → List (Call Q)) (known : p ∈ methods) :
    (compileTable methods t body).contract.allow p = (exportContract t.contract body).allow p := by
  apply Bool.eq_iff_iff.mpr
  simp [Table.contract, compileTable, known]

theorem sealed_separate [DecidableEq P] [DecidableEq Q] (t : Table Q) (body : P → List (Call Q))
    (hp : p ∈ methods) (hq : q ∈ methods) (different : p ≠ q) :
    (compileTable methods t body).contract.separate p q = (exportContract t.contract body).separate p q := by
  apply Bool.eq_iff_iff.mpr
  simp [Table.contract, compileTable, List.mem_flatMap, hp, hq, different]

theorem check_congr (C D : Timing P) (xs : List (Call P))
    (allow : ∀ x ∈ xs, C.allow x.port = D.allow x.port)
    (bad : ∀ x ∈ xs, ∀ y ∈ xs, ∀ d, C.bad x.port y.port d = D.bad x.port y.port d) :
    check C xs = check D xs := by
  apply Bool.eq_iff_iff.mpr
  rw [check_spec, check_spec]
  have cross : ∀ a ∈ xs, ∀ b ∈ xs, pairOK C.bad a b = pairOK D.bad a b := by
    intro a ha b hb
    simp only [pairOK, bad a ha b hb, bad b hb a ha]
  constructor
  · rintro ⟨a, h⟩
    exact ⟨fun x hx => (allow x hx) ▸ a x hx,
      h.imp_of_mem (fun {x y} hx hy r => (cross x hx y hy) ▸ r)⟩
  · rintro ⟨a, h⟩
    exact ⟨fun x hx => (allow x hx).symm ▸ a x hx,
      h.imp_of_mem (fun {x y} hx hy r => (cross x hx y hy).symm ▸ r)⟩

theorem sealed_timing [DecidableEq P] [DecidableEq Q] (t : Table Q) (body : P → List (Call Q))
    (xs : List (Call P)) (known : ∀ x ∈ xs, x.port ∈ methods) :
    check (compileTable methods t body).contract.toTiming xs = true ↔
      check t.contract.toTiming (expand body xs) = true ∧
      ∀ x ∈ xs, ownerCheck t.contract (body x.port) = true := by
  rw [← timing_and_ownership]
  exact congrArg (· = true) (check_congr _ _ _ (fun x hx => sealed_allow _ _ _ (known x hx))
    (fun x hx y hy d => project_exact _ _ (known x hx) (known y hy) d)) |> Iff.of_eq


theorem exported_owner [DecidableEq P] [DecidableEq Q] (C : Contract Q) (body : P → List (Call Q))
    (xs : List (Call P)) :
    ownerCheck (exportContract C body) xs = true ↔
      ((xs.map Call.port).Nodup ∧ ownerCheck C (expand body xs) = true) ∧
      ∀ x ∈ xs, check C.toTiming (body x.port) = true := by
  let base := ownerTiming (fun p => ownerCheck C (body p)) (separateExport C.separate body)
  have h := check_add_allow base (fun p => check C.toTiming (body p)) xs
  have allow (p : P) : (exportContract C body).allow p = (base.allow p && check C.toTiming (body p)) := by
    exact Bool.and_comm _ _
  have eq := check_congr (ownerTiming (exportContract C body).allow (exportContract C body).separate)
      ⟨fun p => base.allow p && check C.toTiming (body p),base.bad⟩ xs
      (fun x _ => allow x.port) (fun _ _ _ _ _ => rfl)
  change check _ xs = true ↔ _
  rw [eq, h]
  exact and_congr_left (fun _ => one_owner_exact C body xs)

theorem sealed_ownership [DecidableEq P] [DecidableEq Q] (t : Table Q) (body : P → List (Call Q))
    (xs : List (Call P)) (known : ∀ x ∈ xs, x.port ∈ methods) :
    ownerCheck (compileTable methods t body).contract xs = true ↔
      ((xs.map Call.port).Nodup ∧ ownerCheck t.contract (expand body xs) = true) ∧
      ∀ x ∈ xs, check t.contract.toTiming (body x.port) = true := by
  rw [← exported_owner]
  apply Iff.of_eq; apply congrArg (· = true)
  apply check_congr
  · intro x hx
    exact sealed_allow _ _ _ (known x hx)
  · intro x hx y hy d
    by_cases e : x.port = y.port
    · simp [ownerTiming, e]
    · simp [ownerTiming, e, sealed_separate t body (known x hx) (known y hy) e]

/- A two-level example with a rigid result bus, one delayed reader, and two public names
    for that reader. The compiled parent table has only names from the public interface. -/
namespace Example

inductive Wire | bus | input deriving DecidableEq, Repr
inductive Method | start | probe | alias | twice deriving DecidableEq, Repr
def child : Table Wire := ⟨[.bus, .input], [⟨.bus,.bus,0,none,none⟩], []⟩
def body : Method → List (Call Wire)
  | .start => [⟨.input,⟨0,0⟩⟩,⟨.bus,⟨2,0⟩⟩]
  | .probe => [⟨.bus,⟨0,0⟩⟩]
  | .alias => [⟨.bus,⟨4,0⟩⟩]
  | .twice => [⟨.bus,⟨0,0⟩⟩,⟨.bus,⟨3,0⟩⟩]
def api := compileTable [.start,.probe,.alias,.twice] child body

theorem signedCollision : api.contract.bad .start .probe ⟨2,-3⟩ = true ∧
    api.contract.bad .probe .start ⟨-2,3⟩ = true := by decide
theorem bubble : check api.contract.toTiming [⟨.start,⟨0,0⟩⟩,⟨.probe,⟨1,0⟩⟩] = true := by decide
theorem repeatedPort : api.contract.allow .twice = false := by decide
theorem aliasAcrossOwners :
    check api.contract.toTiming [⟨.probe,⟨0,0⟩⟩,⟨.alias,⟨0,0⟩⟩] = true ∧
    ownerCheck api.contract [⟨.probe,⟨0,0⟩⟩,⟨.alias,⟨0,0⟩⟩] = false := by decide

end Example
end Multicycle.Calendar
