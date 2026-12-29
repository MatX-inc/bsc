import DynamicOrder

/-! Atomic grouping and logical order. "Before" constrains different
    owners. It never sequences two evaluations inside an atomic rule. -/
namespace Multicycle.Annotations
open ProtectedCut (Before before_asymm before_total)
open Grouping

inductive Position where
  | joint | forward | reverse
  deriving DecidableEq, Repr

/-- The user can orient before either way. These are the three ways
    to remove one possibility at a fixed pair of actual occurrences. -/
inductive Restriction where
  | separate | before | after
  deriving DecidableEq, Repr

structure Mask where
  joint : Bool
  forward : Bool
  reverse : Bool
  deriving DecidableEq, Repr

namespace Mask

def free : Mask := ⟨true,true,true⟩
def meet (r s : Mask) : Mask :=
  ⟨r.joint && s.joint,r.forward && s.forward,r.reverse && s.reverse⟩

def permits (m : Mask) : Position → Bool
  | .joint => m.joint
  | .forward => m.forward
  | .reverse => m.reverse

def atom : Restriction → Mask
  | .separate => ⟨false,true,true⟩
  | .before => ⟨true,true,false⟩
  | .after => ⟨true,false,true⟩

def lower : List Restriction → Mask
  | [] => free
  | r :: rs => (atom r).meet (lower rs)

def spell (m : Mask) : List Restriction :=
  (if m.joint then [] else [.separate]) ++
  (if m.forward then [] else [.after]) ++
  (if m.reverse then [] else [.before])

theorem roundtrip (m : Mask) : lower (spell m) = m := by
  rcases m with ⟨a,b,c⟩
  cases a <;> cases b <;> cases c <;> rfl

theorem meet_exact (r s : Mask) (p : Position) :
    (r.meet s).permits p = true ↔ r.permits p = true ∧ s.permits p = true := by
  cases p <;> simp [meet,permits]

theorem lower_exact (rs : List Restriction) (p : Position) :
    (lower rs).permits p = true ↔ ∀ r ∈ rs, (atom r).permits p = true := by
  induction rs with
  | nil => cases p <;> simp [lower,free,permits]
  | cons r rs ih => simp only [lower,meet_exact,ih,List.forall_mem_cons]

theorem together : lower [.before,.after] = ⟨true,false,false⟩ := rfl
theorem conflict : lower [.before,.after,.separate] = ⟨false,false,false⟩ := rfl

/-- Simultaneously bound self-pair occurrences need an orientation.
    Applying a directed clause in both orientations is stronger. -/
def swap (m : Mask) : Mask := ⟨m.joint,m.reverse,m.forward⟩
def eitherDirection (m : Mask) : Mask :=
  ⟨m.joint,m.forward || m.reverse,m.reverse || m.forward⟩

theorem either_exact (m : Mask) (p : Position) :
    m.eitherDirection.permits p = true ↔
      m.permits p = true ∨ m.swap.permits p = true := by
  cases p <;> simp [eitherDirection,permits,swap]

end Mask

/-- Ordinary resolved relations. Same-port multiplicity, argument
    agreement, paths and method meaning remain independent restrictions. -/
inductive Legacy where
  | CF | SB | SBR | C
  deriving DecidableEq, Repr

namespace Legacy
def allows : Legacy → Position → Bool
  | .CF, _ => true
  | .SB, .reverse => false
  | .SB, _ => true
  | .SBR, .forward => true
  | _, _ => false

def translate : Legacy → List Restriction
  | .CF => []
  | .SB => [.before]
  | .SBR => [.before,.separate]
  | .C => [.before,.after,.separate]

theorem exact (r : Legacy) (p : Position) :
    (Mask.lower r.translate).permits p = r.allows p := by cases r <;> cases p <;> rfl

theorem self_sbr :
    (Mask.lower SBR.translate).eitherDirection = Mask.lower [.separate] := rfl

theorem self_wrong :
    Mask.lower [.before,.separate,.after] ≠ (Mask.lower SBR.translate).eitherDirection := by decide
end Legacy

variable {P H U : Type}

/-- Logical explanation in a supplied word. A joint position says
    nothing about intra-owner dataflow, update priority or legality
    of a particular joint meaning. -/
def At (x y : P) (q : List P) : Position → Prop
  | .joint => x = y
  | .forward => Before x y q
  | .reverse => Before y x q

theorem position_unique {x y : P} {q : List P} (nd : q.Nodup)
    (hx : x ∈ q) (hy : y ∈ q) : ∃ p, At x y q p ∧ ∀ r, At x y q r → r = p := by
  classical
  by_cases e : x = y
  · subst y
    refine ⟨.joint,rfl,?_⟩
    intro r h
    cases r with
    | joint => rfl
    | forward | reverse => exact (before_asymm nd h h).elim
  · rcases before_total e hx hy with h|h
    · refine ⟨.forward,h,?_⟩
      intro r k
      cases r with
      | joint => exact (e k).elim
      | forward => rfl
      | reverse => exact (before_asymm nd h k).elim
    · refine ⟨.reverse,h,?_⟩
      intro r k
      cases r with
      | joint => exact (e k).elim
      | forward => exact (before_asymm nd k h).elim
      | reverse => rfl

def Holds (x y : P) (q : List P) : Restriction → Prop
  | .separate => x ≠ y
  | .before => x ≠ y → Before x y q
  | .after => x ≠ y → Before y x q

theorem atom_iff {x y : P} {q : List P} {p : Position} (nd : q.Nodup)
    (atPos : At x y q p) (r : Restriction) :
    Holds x y q r ↔ (Mask.atom r).permits p = true := by
  cases p with
  | joint =>
    change x = y at atPos
    subst y
    cases r <;> simp [Holds,Mask.atom,Mask.permits]
  | forward =>
    have ab : Before x y q := atPos
    have ne : x ≠ y := by rintro rfl; exact before_asymm nd ab ab
    have ba : ¬ Before y x q := before_asymm nd ab
    cases r <;> simp [Holds,Mask.atom,Mask.permits,ab,ne,ba]
  | reverse =>
    have ba : Before y x q := atPos
    have ne : x ≠ y := by rintro rfl; exact before_asymm nd ba ba
    have ab : ¬ Before x y q := before_asymm nd ba
    cases r <;> simp [Holds,Mask.atom,Mask.permits,ab,ne,ba]

theorem rows_iff {x y : P} {q : List P} {p : Position} (nd : q.Nodup)
    (pos : At x y q p) (rs : List Restriction) :
    (∀ r ∈ rs, Holds x y q r) ↔ (Mask.lower rs).permits p = true := by
  simp only [Mask.lower_exact,atom_iff nd pos]

/-- Translate dynamic occurrence relations after activation and routing.
    In particular a hidden private intervening operation gives a
    separation clause in addition to precedence. -/
def Public (ann : Dynamic.Ann H) (owner : H → P) (q : List P) :=
  (∀ h, ann.active h → owner h ∈ q) ∧
  (∀ a b, ann.separate a b → Holds (owner a) (owner b) q .separate) ∧
  (∀ a b, ann.prior a b → Holds (owner a) (owner b) q .before)

theorem public_iff (ann : Dynamic.Ann H) (owner : H → P) (q : List P) :
    Public ann owner q ↔ ann.Accept owner q := by
  constructor
  · rintro ⟨listed,sep,order⟩
    refine ⟨listed,sep,?_⟩
    rintro x y ⟨ne,a,b,h,rfl,rfl⟩
    exact order a b h ne
  · rintro ⟨listed,sep,order⟩
    exact ⟨listed,sep,fun a b h ne => order _ _ ⟨ne,a,b,h,rfl,rfl⟩⟩

theorem opaque_iff (child : Dynamic.Local H U) (owner : H → P) {q : List P} (nd : q.Nodup) :
    Public child.publish owner q ↔ ∃ z, Dynamic.Expanded child owner q z :=
  (public_iff ..).trans (Dynamic.boundary_iff nd)

end Multicycle.Annotations
#audit_multicycle
