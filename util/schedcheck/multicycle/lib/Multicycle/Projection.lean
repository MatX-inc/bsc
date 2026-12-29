import Std

namespace Multicycle.Projection

/- An edge u→v of weight k means clock(v) ≤ clock(u) + k. -/
structure Edge (V : Type) where
  src : V
  dst : V
  weight : Int
  deriving Repr

def holds (s : V → Int) (e : Edge V) := s e.dst ≤ s e.src + e.weight

structure Graph (V : Type) where
  ok : Bool := true
  edges : List (Edge V) := []

def Sat (s : V → Int) (g : Graph V) := g.ok = true ∧ ∀ e ∈ g.edges, holds s e

def assign (s : V → Int) (z : Int) : Option V → Int
  | none => z
  | some v => s v

structure Split (V : Type) where
  fixed : List (Edge V) := []
  upper : List (V × Int) := []
  lower : List (V × Int) := []
  ok : Bool := true

def insertEdge (e : Edge (Option V)) (b : Split V) : Split V :=
  match e.src, e.dst with
  | some i, some j => { b with fixed := ⟨i,j,e.weight⟩ :: b.fixed }
  | some i, none => { b with upper := (i,e.weight) :: b.upper }
  | none, some j => { b with lower := (j,e.weight) :: b.lower }
  | none, none => { b with ok := decide (0 ≤ e.weight) && b.ok }

def split (edges : List (Edge (Option V))) : Split V := edges.foldr insertEdge {}

def Local (s : V → Int) (z : Int) (b : Split V) :=
  b.ok = true ∧ (∀ e ∈ b.fixed, holds s e) ∧
  (∀ u ∈ b.upper, z ≤ s u.1 + u.2) ∧ (∀ l ∈ b.lower, s l.1 - l.2 ≤ z)

theorem insert_exact (s : V → Int) (z) (e : Edge (Option V)) (b) :
    Local s z (insertEdge e b) ↔ holds (assign s z) e ∧ Local s z b := by
  obtain ⟨src,dst,k⟩ := e
  cases src <;> cases dst <;>
    simp [Local, insertEdge, holds, assign, and_assoc, and_left_comm, and_comm] <;> omega

theorem split_exact (s : V → Int) (z) (es : List (Edge (Option V))) :
    Local s z (split es) ↔ ∀ e ∈ es, holds (assign s z) e := by
  induction es with
  | nil => simp [split, Local]
  | cons e es ih => simpa only [split, List.foldr_cons, insert_exact, List.forall_mem_cons] using
                       and_congr_right (a := holds (assign s z) e) (fun _ => ih)

private theorem upper_witness (us : List Int) : ∃ z : Int, ∀ u ∈ us, z ≤ u := by
  induction us with
  | nil => exact ⟨0, by simp⟩
  | cons u us ih =>
    obtain ⟨z,h⟩ := ih
    exact ⟨min u z, by
      intro x hx; rcases List.mem_cons.mp hx with rfl | hx
      · omega
      · have := h x hx; omega⟩

theorem sandwich (ls us : List Int) :
    (∃ z : Int, (∀ l ∈ ls, l ≤ z) ∧ (∀ u ∈ us, z ≤ u)) ↔
      ∀ l ∈ ls, ∀ u ∈ us, l ≤ u := by
  constructor
  · rintro ⟨z,h₁,h₂⟩ l hl u hu; exact Int.le_trans (h₁ _ hl) (h₂ _ hu)
  · induction ls with
    | nil => intro _; obtain ⟨z,h⟩ := upper_witness us; exact ⟨z,by simp,h⟩
    | cons l ls ih =>
      intro h
      obtain ⟨z,h₁,h₂⟩ := ih (fun x hx => h x (by simp [hx]))
      refine ⟨max l z, ?_, ?_⟩
      · intro x hx; rcases List.mem_cons.mp hx with rfl | hx
        · omega
        · have := h₁ x hx; omega
      · intro u hu; have := h _ (List.mem_cons_self ..) _ hu; have := h₂ _ hu; omega

def compressed (b : Split V) : Graph V :=
  ⟨b.ok, b.fixed ++ b.upper.flatMap fun u =>
    b.lower.map fun l => ⟨u.1,l.1,u.2+l.2⟩⟩

theorem compressed_exact (s : V → Int) (b : Split V) :
    Sat s (compressed b) ↔ ∃ z, Local s z b := by
  simp only [Sat, compressed, List.forall_mem_append, List.forall_mem_flatMap,
    List.forall_mem_map, holds, Local]
  constructor
  · rintro ⟨ok, fixed, cross⟩
    obtain ⟨z, lower, upper⟩ := (sandwich (b.lower.map (fun l => s l.1 - l.2))
      (b.upper.map (fun u => s u.1 + u.2))).mpr (by
        simp only [List.forall_mem_map]
        intro l hl u hu; have := cross u hu l hl; omega)
    exact ⟨z,ok,fixed,fun u hu => upper _ (List.mem_map_of_mem hu),
      fun l hl => lower _ (List.mem_map_of_mem hl)⟩
  · rintro ⟨z,ok,fixed,upper,lower⟩
    exact ⟨ok,fixed,by intro u hu l hl; have := upper u hu; have := lower l hl; omega⟩

def hide (g : Graph (Option V)) : Graph V :=
  let h := compressed (split g.edges)
  { h with ok := g.ok && h.ok }

theorem hide_exact (g : Graph (Option V)) (s : V → Int) :
    Sat s (hide g) ↔ ∃ z, Sat (assign s z) g := by
  have front : Sat s (hide g) ↔ g.ok = true ∧ Sat s (compressed (split g.edges)) := by
    simp [hide, Sat, and_assoc]
  rw [front,compressed_exact]
  constructor
  · rintro ⟨ok,z,h⟩; exact ⟨z,ok,(split_exact s z g.edges).mp h⟩
  · rintro ⟨z,ok,h⟩; exact ⟨ok,z,(split_exact s z g.edges).mpr h⟩

def Vars (V : Type) : Nat → Type | 0 => V | n+1 => Option (Vars V n)
def project : (k : Nat) → Graph (Vars V k) → Graph V
  | 0,g => g
  | k+1,g => project k (hide g)

def extendsAssignment : (k : Nat) → (Vars V k → Int) → (V → Int) → Prop
  | 0, t,s => t=s
  | k+1,t,s => extendsAssignment k (fun v => t (some v)) s

theorem project_exact (k : Nat) (g : Graph (Vars V k)) (s : V → Int) :
    Sat s (project k g) ↔ ∃ t, extendsAssignment k t s ∧ Sat t g := by
  induction k with
  | zero =>
    constructor
    · intro h; exact ⟨s,rfl,h⟩
    · rintro ⟨t,he,h⟩; change t = s at he; cases he; exact h
  | succ k ih =>
    rw [project,ih]
    constructor
    · rintro ⟨t,h,hg⟩
      obtain ⟨z,hz⟩ := (hide_exact g t).mp hg
      exact ⟨assign t z,h,hz⟩
    · rintro ⟨t,h,hg⟩
      refine ⟨fun v => t (some v), h, (hide_exact g _).mpr ⟨t none, ?_⟩⟩
      have eq : assign (fun v => t (some v)) (t none) = t := by funext v; cases v <;> rfl
      rw [eq]; exact hg

theorem principal (k : Nat) (g : Graph (Vars V k)) (candidate : (V → Int) → Prop)
    (sound : ∀ s, candidate s → ∃ t, extendsAssignment k t s ∧ Sat t g) :
    ∀ s, candidate s → Sat s (project k g) := fun s h => (project_exact k g s).mpr (sound s h)

end Multicycle.Projection
