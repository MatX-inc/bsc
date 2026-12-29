import Multicycle.Timing

namespace Multicycle.Lexicographic

abbrev Time := Int × Int
abbrev Endpoint := Int × Option Int

def Lower (t : Time) (e : Endpoint) := e.1 ≤ t.1 ∧ ∀ p, e.1 = t.1 → e.2 = some p → p ≤ t.2
def Upper (t : Time) (e : Endpoint) := t.1 ≤ e.1 ∧ ∀ p, e.1 = t.1 → e.2 = some p → t.2 ≤ p
def Compatible (l u : Endpoint) := l.1 ≤ u.1 ∧
  ∀ p q, l.1 = u.1 → l.2 = some p → u.2 = some q → p ≤ q

def phases (c : Int) (es : List Endpoint) := (es.filter fun e => e.1 = c).filterMap Prod.snd

theorem phase_mem (c p : Int) (es : List Endpoint) :
    p ∈ phases c es ↔ (c,some p) ∈ es := by
  simp only [phases,List.mem_filterMap,List.mem_filter,decide_eq_true_eq]
  constructor
  · rintro ⟨⟨d,w⟩,⟨mem,eq⟩,someEq⟩
    simp_all
  · intro h
    exact ⟨(c,some p),⟨h,rfl⟩,rfl⟩

theorem pair_sandwich (ls us : List Endpoint) :
    (∃ t, (∀ l ∈ ls, Lower t l) ∧ (∀ u ∈ us, Upper t u)) ↔
    ∀ l ∈ ls, ∀ u ∈ us, Compatible l u := by
  constructor
  · rintro ⟨t,lo,hi⟩ l hl u hu
    obtain ⟨il,pl⟩ := lo l hl
    obtain ⟨iu,pu⟩ := hi u hu
    refine ⟨by omega,?_⟩
    intro p q same lp uq
    exact Int.le_trans (pl p (by omega) lp) (pu q (by omega) uq)
  · intro h
    obtain ⟨c,lo,hi⟩ := (Projection.sandwich (ls.map Prod.fst) (us.map Prod.fst)).mpr (by
      simp only [List.forall_mem_map]
      exact fun l hl u hu => (h l hl u hu).1)
    obtain ⟨p,plo,phi⟩ := (Projection.sandwich (phases c ls) (phases c us)).mpr (by
      intro a ha b hb
      exact (h _ ((phase_mem ..).mp ha) _ ((phase_mem ..).mp hb)).2 _ _ rfl rfl rfl)
    refine ⟨(c,p),?_,?_⟩
    · rintro ⟨d,q⟩ mem
      refine ⟨lo _ (List.mem_map_of_mem mem),?_⟩
      rintro w rfl rfl
      exact plo w ((phase_mem ..).mpr mem)
    · rintro ⟨d,q⟩ mem
      refine ⟨hi _ (List.mem_map_of_mem mem),?_⟩
      rintro w rfl rfl
      exact phi w ((phase_mem ..).mpr mem)

inductive Bound where
  | lex (c p : Int) | clock (c : Int)
  deriving DecidableEq, Repr

def fits : Bound → Time → Time → Prop
  | .lex c p, x,y => y.1 - x.1 ≤ c ∧ (y.1 - x.1 = c → y.2 - x.2 ≤ p)
  | .clock c, x,y => y.1 - x.1 ≤ c

def add : Bound → Bound → Bound
  | .lex c p, .lex d q => .lex (c+d) (p+q)
  | .lex c _, .clock d | .clock c, .lex d _ | .clock c, .clock d => .clock (c+d)

def lower : Bound → Time → Endpoint
  | .lex c p, y => (y.1-c,some (y.2-p))
  | .clock c,y => (y.1-c,none)

def upper : Bound → Time → Endpoint
  | .lex c p, x => (x.1+c,some (x.2+p))
  | .clock c,x => (x.1+c,none)

theorem lower_exact (b : Bound) (x y : Time) : Lower x (lower b y) ↔ fits b x y := by
  cases b <;> simp [lower,Lower,fits] <;> omega

theorem upper_exact (b : Bound) (x y : Time) : Upper y (upper b x) ↔ fits b x y := by
  cases b <;> simp [upper,Upper,fits] <;> omega

theorem cross_exact (a b : Bound) (x y : Time) :
    Compatible (lower b y) (upper a x) ↔ fits (add a b) x y := by
  cases a <;> cases b <;> simp [lower,upper,add,Compatible,fits] <;> omega

def self : Bound → Bool
  | .lex c p => decide (0 ≤ c ∧ (0 = c → 0 ≤ p))
  | .clock c => decide (0 ≤ c)

theorem self_exact (b : Bound) (t : Time) : self b = true ↔ fits b t t := by
  cases b <;> simp [self,fits] <;> omega

structure Edge (V : Type) where
  src : V
  dst : V
  bound : Bound

structure Graph (V : Type) where
  ok : Bool := true
  edges : List (Edge V) := []

def holds (s : V → Time) (e : Edge V) := fits e.bound (s e.src) (s e.dst)
def Sat (s : V → Time) (g : Graph V) := g.ok = true ∧ ∀ e ∈ g.edges, holds s e

def assign (s : V → Time) (z : Time) : Option V → Time
  | none => z
  | some v => s v

structure Split (V : Type) where
  fixed : List (Edge V) := []
  highs : List (V × Bound) := []
  lows : List (V × Bound) := []
  ok : Bool := true

def insert (e : Edge (Option V)) (b : Split V) : Split V :=
  match e.src,e.dst with
  | some i,some j => {b with fixed := ⟨i,j,e.bound⟩ :: b.fixed}
  | some i,none => {b with highs := (i,e.bound) :: b.highs}
  | none,some j => {b with lows := (j,e.bound) :: b.lows}
  | none,none => {b with ok := self e.bound && b.ok}

def split (es : List (Edge (Option V))) : Split V := es.foldr insert {}
def Local (s : V → Time) (t : Time) (b : Split V) :=
  b.ok = true ∧ (∀ e ∈ b.fixed, holds s e) ∧
    (∀ u ∈ b.highs, Upper t (upper u.2 (s u.1))) ∧ (∀ l ∈ b.lows, Lower t (lower l.2 (s l.1)))

theorem insert_exact (s : V → Time) (t) (e : Edge (Option V)) (b) :
    Local s t (insert e b) ↔ holds (assign s t) e ∧ Local s t b := by
  obtain ⟨src,dst,k⟩ := e
  cases src <;> cases dst <;>
    simp [Local,insert,holds,assign,upper_exact,lower_exact,self_exact k t,and_assoc,and_left_comm,and_comm]

theorem split_exact (s : V → Time) (t) (es : List (Edge (Option V))) :
    Local s t (split es) ↔ ∀ e ∈ es, holds (assign s t) e := by
  induction es with
  | nil => simp [split,Local]
  | cons e es ih => simpa only [split,List.foldr_cons,insert_exact,List.forall_mem_cons] using
                       and_congr_right (a := holds (assign s t) e) (fun _ => ih)

def compressed (b : Split V) : Graph V :=
  ⟨b.ok,b.fixed ++ b.highs.flatMap fun u =>
    b.lows.map fun l => ⟨u.1,l.1,add u.2 l.2⟩⟩

theorem compressed_exact (s : V → Time) (b : Split V) :
    Sat s (compressed b) ↔ ∃ t, Local s t b := by
  simp only [Sat,compressed,List.forall_mem_append,List.forall_mem_flatMap,List.forall_mem_map,holds,Local]
  constructor
  · rintro ⟨ok,fix,cross⟩
    obtain ⟨t,lo,hi⟩ := (pair_sandwich (b.lows.map fun l => lower l.2 (s l.1))
      (b.highs.map fun u => upper u.2 (s u.1))).mpr (by
        simp only [List.forall_mem_map]
        exact fun l hl u hu => (cross_exact ..).mpr (cross u hu l hl))
    exact ⟨t,ok,fix,fun u hu => hi _ (List.mem_map_of_mem hu),fun l hl => lo _ (List.mem_map_of_mem hl)⟩
  · rintro ⟨t,ok,fix,hi,lo⟩
    refine ⟨ok,fix,?_⟩
    intro u hu l hl
    apply (cross_exact ..).mp
    have box := (pair_sandwich [lower l.2 (s l.1)] [upper u.2 (s u.1)]).mp
      ⟨t,by simpa using lo l hl,by simpa using hi u hu⟩
    exact box _ (by simp) _ (by simp)

def hide (g : Graph (Option V)) : Graph V :=
  let h := compressed (split g.edges)
  {h with ok := g.ok && h.ok}

theorem hide_exact (g : Graph (Option V)) (s : V → Time) :
    Sat s (hide g) ↔ ∃ t, Sat (assign s t) g := by
  have front : Sat s (hide g) ↔ g.ok = true ∧ Sat s (compressed (split g.edges)) := by
    simp [hide,Sat,and_assoc]
  rw [front,compressed_exact]
  constructor
  · rintro ⟨ok,t,h⟩; exact ⟨t,ok,(split_exact s t g.edges).mp h⟩
  · rintro ⟨t,ok,h⟩; exact ⟨ok,t,(split_exact s t g.edges).mpr h⟩

open Projection (Vars)
def project : (k : Nat) → Graph (Vars V k) → Graph V
  | 0,g => g
  | k+1,g => project k (hide g)

def extendsTime : (k : Nat) → (Vars V k → Time) → (V → Time) → Prop
  | 0,t,s => t = s
  | k+1,t,s => extendsTime k (fun v => t (some v)) s

theorem project_exact (k : Nat) (g : Graph (Vars V k)) (s : V → Time) :
    Sat s (project k g) ↔ ∃ t, extendsTime k t s ∧ Sat t g := by
  induction k with
  | zero =>
    constructor
    · exact fun h => ⟨s,rfl,h⟩
    · rintro ⟨t,hp,h⟩; change t = s at hp; cases hp; exact h
  | succ k ih =>
    rw [project,ih]
    constructor
    · rintro ⟨t,he,h⟩; obtain ⟨z,hz⟩ := (hide_exact g t).mp h
      exact ⟨assign t z,he,hz⟩
    · rintro ⟨t,he,h⟩
      refine ⟨fun v => t (some v),he,(hide_exact g _).mpr ⟨t none,?_⟩⟩
      have eq : assign (fun v => t (some v)) (t none) = t := by funext v; cases v <;> rfl
      rw [eq]; exact h

def axes (s : V → Time) : Timing.Val V
  | (v,.clock) => (s v).1
  | (v,.phase) => (s v).2

def compileClause : Timing.Clause V → List (Edge V)
  | .before a b => [⟨b,a,.lex 0 (-1)⟩]
  | .notAfter a b => [⟨b,a,.lex 0 0⟩]
  | .cycles a b lo hi => [⟨b,a,.clock (-lo)⟩,⟨a,b,.clock hi⟩]

def compile (cs : List (Timing.Clause V)) : Graph V := ⟨true,cs.flatMap compileClause⟩

theorem compile_exact (s : V → Time) (cs : List (Timing.Clause V)) :
    Sat s (compile cs) ↔ ∀ c ∈ cs, Timing.Meaning (axes s) c := by
  simp only [Sat,compile,true_and,List.forall_mem_flatMap]
  apply forall_congr'; intro c
  apply forall_congr'; intro _
  cases c <;> simp [compileClause,holds,fits,Timing.Meaning,Timing.lePhase,axes] <;> omega

def strongest : Bound → Bound → Bound
  | .lex c p,.lex d q => if c < d then .lex c p else if d < c then .lex d q else .lex c (min p q)
  | .lex c p,.clock d => if c ≤ d then .lex c p else .clock d
  | .clock c,.lex d q => if d ≤ c then .lex d q else .clock c
  | .clock c,.clock d => .clock (min c d)

theorem strongest_exact (a b : Bound) (x y : Time) :
    fits (strongest a b) x y ↔ fits a x y ∧ fits b x y := by
  cases a <;> cases b <;> simp only [strongest] <;> (repeat' split) <;> simp [fits] <;> omega

def tightest : List Bound → Option Bound
  | [] => none
  | b::bs => some (match tightest bs with | none => b | some c => strongest b c)

def checkBound : Option Bound → Time → Time → Prop
  | none,_,_ => True
  | some b,x,y => fits b x y

theorem tightest_exact (bs : List Bound) (x y : Time) :
    checkBound (tightest bs) x y ↔ ∀ b ∈ bs, fits b x y := by
  induction bs with
  | nil => simp [tightest,checkBound]
  | cons b bs ih =>
    rw [List.forall_mem_cons,← ih]
    cases h : tightest bs <;> simp [tightest,h,checkBound,strongest_exact]

structure Row (V : Type) where
  src : V
  dst : V
  bound : Option Bound

def rows [DecidableEq V] (es : List (Edge V)) (srcs dsts : List V) : List (Row V) :=
  srcs.flatMap fun i => dsts.map fun j => ⟨i,j,tightest <|
    (es.filter fun e => decide (e.src = i ∧ e.dst = j)).map Edge.bound⟩

theorem rows_length [DecidableEq V] (es : List (Edge V)) (srcs dsts : List V) :
    (rows es srcs dsts).length = srcs.length * dsts.length := by
  induction srcs with
  | nil => simp [rows]
  | cons i is ih =>
    simp only [rows,List.flatMap_cons,List.length_append,List.length_map,List.length_cons,Nat.succ_mul]
    change dsts.length + (rows es is dsts).length = is.length * dsts.length + dsts.length
    rw [ih,Nat.add_comm]

structure Summary (V : Type) where
  ok : Bool
  table : List (Row V)

def Admits (s : V → Time) (q : Summary V) :=
  q.ok = true ∧ ∀ r ∈ q.table, checkBound r.bound (s r.src) (s r.dst)

def summarize [DecidableEq V] (ports : List V) (g : Graph V) : Summary V :=
  ⟨g.ok,rows g.edges ports ports⟩

theorem summarize_exact [DecidableEq V] (ports : List V) (known : ∀ i, i ∈ ports)
    (g : Graph V) (s : V → Time) : Admits s (summarize ports g) ↔ Sat s g := by
  simp only [Admits,summarize,rows,List.forall_mem_flatMap,List.forall_mem_map,tightest_exact,
    List.forall_mem_map,List.mem_filter,decide_eq_true_eq,Sat]
  constructor
  · rintro ⟨ok,h⟩
    exact ⟨ok,fun e he => h e.src (known _) e.dst (known _) e ⟨he,rfl,rfl⟩⟩
  · rintro ⟨ok,h⟩
    refine ⟨ok,?_⟩
    rintro i _ j _ e ⟨he,rfl,rfl⟩
    exact h e he

def exportProfile [DecidableEq V] (k : Nat) (ports : List V) (cs : List (Timing.Clause (Vars V k))) :=
  summarize ports (project k (compile cs))

/-- One public conjunctive graph, with the private clock and phase of every event hidden. -/
theorem export_exact [DecidableEq V] (k : Nat) (ports : List V) (known : ∀ i, i ∈ ports)
    (cs : List (Timing.Clause (Vars V k))) (s : V → Time) :
    Admits s (exportProfile k ports cs) ↔ ∃ t, extendsTime k t s ∧ ∀ c ∈ cs, Timing.Meaning (axes t) c := by
  simp only [exportProfile,summarize_exact ports known,project_exact,compile_exact]

theorem export_size [DecidableEq V] (k : Nat) (ports : List V) (cs : List (Timing.Clause (Vars V k))) :
    (exportProfile k ports cs).table.length = ports.length * ports.length := rows_length ..

def sparse (rs : List (Row V)) : List (Edge V) :=
  rs.filterMap fun r => r.bound.map (fun b => ⟨r.src,r.dst,b⟩)

theorem sparse_exact (s : V → Time) (rs : List (Row V)) :
    (∀ e ∈ sparse rs, holds s e) ↔ ∀ r ∈ rs, checkBound r.bound (s r.src) (s r.dst) := by
  induction rs with
  | nil => simp [sparse]
  | cons r rs ih =>
    obtain ⟨i,j,b⟩ := r
    cases b <;> simp_all [sparse,checkBound,holds]

def normalized [DecidableEq V] (ports : List V) (g : Graph V) : Graph V :=
  ⟨g.ok,sparse (rows g.edges ports ports)⟩

theorem normalized_exact [DecidableEq V] (ports : List V) (known : ∀ i, i ∈ ports)
    (g : Graph V) (s : V → Time) : Sat s (normalized ports g) ↔ Sat s g := by
  exact (and_congr_right fun _ => sparse_exact ..).trans (summarize_exact ports known g s)

theorem normalized_size [DecidableEq V] (ports : List V) (g : Graph V) :
    (normalized ports g).edges.length ≤ ports.length * ports.length := by
  rw [← rows_length g.edges ports ports]
  exact List.length_filterMap_le ..

def catalogue (ports : List V) : (k : Nat) → List (Vars V k)
  | 0 => ports
  | k+1 => none :: (catalogue ports k).map some

theorem catalogue_complete (ports : List V) (known : ∀ i, i ∈ ports) :
    ∀ k (v : Vars V k), v ∈ catalogue ports k := by
  intro k
  induction k with
  | zero => exact known
  | succ k ih =>
    intro v
    cases v with
    | none => exact List.mem_cons_self
    | some w => exact List.mem_cons_of_mem _ (List.mem_map_of_mem (ih w))

theorem catalogue_size (ports : List V) (k : Nat) : (catalogue ports k).length = ports.length + k := by
  induction k with
  | zero => rfl
  | succ k ih =>
    change ((catalogue ports k).map some).length + 1 = (ports.length + k) + 1
    rw [List.length_map,ih]

def varEq [DecidableEq V] : (k : Nat) → DecidableEq (Vars V k)
  | 0 => inferInstanceAs (DecidableEq V)
  | k+1 =>
    letI : DecidableEq (Vars V k) := varEq k
    inferInstanceAs (DecidableEq (Option (Vars V k)))

def oneStep [DecidableEq V] (ports : List V) (k : Nat) (g : Graph (Vars V (k+1))) : Graph (Vars V k) :=
  @normalized _ (varEq k) (catalogue ports k) (hide g)

theorem oneStep_exact [DecidableEq V] (ports : List V) (known : ∀ i, i ∈ ports) (k : Nat)
    (g : Graph (Vars V (k+1))) (s : Vars V k → Time) : Sat s (oneStep ports k g) ↔ Sat s (hide g) :=
  @normalized_exact _ (varEq k) _ (catalogue_complete ports known k) _ _

/-- Every individual elimination step passes at most the square of the remaining
    landmark count to the next step. Empty rows take no edges in the sparse graph. -/
theorem oneStep_size [DecidableEq V] (ports : List V) (k : Nat) (g : Graph (Vars V (k+1))) :
    (oneStep ports k g).edges.length ≤ (ports.length+k)*(ports.length+k) := by
  unfold oneStep
  simpa only [catalogue_size] using @normalized_size _ (varEq k) (catalogue ports k) (hide g)

def incremental [DecidableEq V] (ports : List V) : (k : Nat) → Graph (Vars V k) → Graph V
  | 0,g => normalized ports g
  | k+1,g => incremental ports k (oneStep ports k g)

theorem incremental_equiv [DecidableEq V] (ports : List V) (known : ∀ i, i ∈ ports)
    (k : Nat) (g : Graph (Vars V k)) (s : V → Time) :
    Sat s (incremental ports k g) ↔ Sat s (project k g) := by
  induction k with
  | zero => exact normalized_exact ports known g s
  | succ k ih => simp only [incremental,ih,project,project_exact,oneStep_exact ports known]

theorem incremental_export [DecidableEq V] (ports : List V) (known : ∀ i, i ∈ ports)
    (k : Nat) (cs : List (Timing.Clause (Vars V k))) (s : V → Time) :
    Sat s (incremental ports k (compile cs)) ↔ ∃ t, extendsTime k t s ∧ ∀ c ∈ cs, Timing.Meaning (axes t) c := by
  simp only [incremental_equiv ports known,project_exact,compile_exact]

private def bridgeClauses : List (Timing.Clause (Option Bool)) :=
  [.before (some false) none,.notAfter none (some true)]

/-- A free private landmark after the left end and no later than the right end can
    be hidden exactly. This covers both same-clock and cross-clock handoffs. -/
theorem bridge_example (s : Bool → Time) :
    Admits s (exportProfile 1 [false,true] bridgeClauses) ↔
      Timing.Meaning (axes s) (.before false true) := by
  change Admits s ⟨true,[⟨false,false,none⟩,⟨false,true,none⟩,
    ⟨true,false,some (.lex 0 (-1))⟩,⟨true,true,none⟩]⟩ ↔ _
  simp [Admits,checkBound,fits,Timing.Meaning,Timing.lePhase,axes] <;> omega

end Multicycle.Lexicographic
