import Placement
import CalendarSyntax
import TimingSyntax

/-! Grouped, guarded, offset-sensitive interactions. The same rules
    apply to ports and to rule occurrences after routing. An occurrence
    identifier is distinct from its method name and its payload. -/
namespace Multicycle.Annotations
open CalendarSyntax (Guard)

variable {M H G P U : Type}

structure Span where
  lo : Option Int
  hi : Option Int
  deriving DecidableEq, Repr

def Span.contains (s : Span) (d : Int) : Bool :=
  s.lo.all (fun a => decide (a ≤ d)) && s.hi.all (fun b => decide (d ≤ b))

def Span.atCycle (n : Int) : Span := ⟨some n,some n⟩
def Span.any : Span := ⟨none,none⟩

structure Interaction (M G : Type) where
  lhs : List M
  rhs : List M
  restrictions : List Restriction
  lag : Span := .atCycle 0
  phaseLag : Span := .any
  guard : Guard G := .always

structure Sample (H M G : Type) where
  live : H → Bool
  method : H → M
  accept : H → Calendar.Cut
  observe : H → H → G → Bool

variable [DecidableEq M] [DecidableEq H]
  (s : Sample H M G) (rows : List (Interaction M G))

def Interaction.matches (r : Interaction M G) (a b : H) : Bool :=
  let d := Calendar.lag (s.accept a) (s.accept b)
  decide (a ≠ b) && s.live a && s.live b &&
  decide (s.method a ∈ r.lhs) && decide (s.method b ∈ r.rhs) &&
  r.lag.contains d.cycle && r.phaseLag.contains d.rank && r.guard.eval (s.observe a b)

/-- All rows apply, including when groups or guards overlap. -/
def selected (a b : H) : List Restriction :=
  rows.flatMap fun r => if r.matches s a b then r.restrictions else []

theorem selected_iff (a b : H) (k : Restriction) :
    k ∈ selected s rows a b ↔
      ∃ r ∈ rows, r.matches s a b = true ∧ k ∈ r.restrictions := by
  simp only [selected,List.mem_flatMap]
  apply exists_congr
  intro r
  apply and_congr_right
  intro _
  split <;> simp_all

/-- A signed pair is evaluated in its written orientation. Reverse
    constraints are transposed once, without duplicating a self-pair. -/
def lower : Dynamic.Ann H where
  active a := s.live a = true
  separate a b := .separate ∈ selected s rows a b
  prior a b := .before ∈ selected s rows a b ∨ .after ∈ selected s rows b a

def Satisfies (owner : H → P) (q : List P) :=
  (∀ a, s.live a = true → owner a ∈ q) ∧
  ∀ a b r, r ∈ rows → r.matches s a b = true →
    ∀ k ∈ r.restrictions, Holds (owner a) (owner b) q k

theorem lower_iff (owner : H → P) (q : List P) :
    (lower s rows).Accept owner q ↔ Satisfies s rows owner q := by
  rw [← public_iff]
  constructor
  · rintro ⟨active,apart,earlier⟩
    refine ⟨active,?_⟩
    intro a b r mem hit k use
    have h := (selected_iff s rows a b k).mpr ⟨r,mem,hit,use⟩
    cases k with
    | separate => exact apart _ _ h
    | before => exact earlier a b (.inl h)
    | after => exact fun ne => earlier b a (.inr h) (Ne.symm ne)
  · rintro ⟨active,all⟩
    have get (a b k) (h : k ∈ selected s rows a b) : Holds (owner a) (owner b) q k := by
      obtain ⟨r,mem,hit,used⟩ := (selected_iff s rows a b k).mp h
      exact all _ _ _ mem hit _ used
    refine ⟨active,fun a b h => get a b .separate h,?_⟩
    rintro a b (h|h)
    · exact get a b .before h
    · exact fun ne => get b a .after h (Ne.symm ne)

/-- A producer may certify semantic equivalence of the exported order
    tests. Syntactic equality of the graphs would prohibit redundant
    edge elimination and regrouping. -/
theorem expansion_iff (child : Dynamic.Local H U)
    (faithful : ∀ (owner : H → P) (q : List P), q.Nodup →
      ((lower s rows).Accept owner q ↔ child.publish.Accept owner q))
    (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies s rows owner q ↔ ∃ z, Dynamic.Expanded child owner q z :=
  (lower_iff s rows owner q).symm.trans ((faithful owner q nd).trans (Dynamic.boundary_iff nd))

/-- All matching rows constrain the same position of the same pair.
    This version uses one mask per ordered pair. -/
theorem mask_iff (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies s rows owner q ↔
    (∀ a, s.live a = true → owner a ∈ q) ∧
    ∀ a b, s.live a = true → s.live b = true → ∀ p, At (owner a) (owner b) q p →
      (Mask.lower (selected s rows a b)).permits p = true := by
  constructor
  · rintro ⟨active,all⟩
    refine ⟨active,fun a b _ _ p atPos => (rows_iff nd atPos _).mp ?_⟩
    intro k mem
    obtain ⟨r,hr,hit,hk⟩ := (selected_iff s rows a b k).mp mem
    exact all _ _ _ hr hit _ hk
  · rintro ⟨active,valid⟩
    refine ⟨active,?_⟩
    intro a b r hr hit k hk
    have both : s.live a = true ∧ s.live b = true := by
      simp only [Interaction.matches,Bool.and_eq_true] at hit
      grind
    obtain ⟨p,pos,_⟩ := position_unique nd (active a both.1) (active b both.2)
    exact (rows_iff nd pos _).mpr (valid _ _ both.1 both.2 p pos) _
      ((selected_iff s rows a b k).mpr ⟨r,hr,hit,hk⟩)

end Multicycle.Annotations
#audit_multicycle
