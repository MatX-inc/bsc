import Multicycle.Lexicographic
import Multicycle.ProofAudit

namespace Multicycle.PrincipalSource

open Lexicographic
abbrev Valuation := Nat → Time

def nodes (g : Graph V) := g.edges.flatMap fun e => [e.src,e.dst]

theorem endpoint_mem {g : Graph V} {e : Edge V} (he : e ∈ g.edges) :
    e.src ∈ nodes g ∧ e.dst ∈ nodes g :=
  ⟨List.mem_flatMap.mpr ⟨e,he,by simp⟩,List.mem_flatMap.mpr ⟨e,he,by simp⟩⟩

def rename (f : V → W) (g : Graph V) : Graph W :=
  ⟨g.ok, g.edges.map fun e => ⟨f e.src,f e.dst,e.bound⟩⟩

theorem rename_exact (f : V → W) (g : Graph V) (s : W → Time) :
    Sat s (rename f g) ↔ Sat (s ∘ f) g := by simp [Sat,rename,holds]

abbrev named (g : Graph Nat) (x : Nat) := {v : Nat // v ∈ nodes g ∧ v ≠ x}

def encode (g : Graph Nat) (x v : Nat) (h : v ∈ nodes g) : Option (named g x) :=
  if eq : v = x then none else some ⟨v,h,eq⟩

def splitName (g : Graph Nat) (x : Nat) : Graph (Option (named g x)) :=
  ⟨g.ok,g.edges.attach.map fun e => ⟨encode g x e.val.src (endpoint_mem e.property).1,
    encode g x e.val.dst (endpoint_mem e.property).2,e.val.bound⟩⟩

def override (s : Valuation) (x : Nat) (z : Time) (v : Nat) := if v = x then z else s v

theorem splitName_exact (g : Graph Nat) (x : Nat) (s : Valuation) (z : Time) :
    Sat (assign (fun i : named g x => s i.val) z) (splitName g x) ↔ Sat (override s x z) g := by
  have lookup (i : Nat) (hi : i ∈ nodes g) :
      assign (fun v : named g x => s v.val) z (encode g x i hi) = override s x z i := by
    by_cases eq : i = x <;> simp [encode,override,eq,assign]
  simp only [Sat,splitName,List.forall_mem_map,holds,lookup]
  exact and_congr_right fun _ =>
    ⟨fun h e he => h ⟨e,he⟩ (List.mem_attach ..),fun h e _ => h e e.property⟩

def hideName (x : Nat) (g : Graph Nat) : Graph Nat := rename Subtype.val (hide (splitName g x))

theorem hideName_exact (x : Nat) (g : Graph Nat) (s : Valuation) :
    Sat s (hideName x g) ↔ ∃ z, Sat (override s x z) g := by
  exact (rename_exact _ _ _).trans ((hide_exact (splitName g x) (fun v => s v.val)).trans
    (exists_congr (splitName_exact g x s)))

theorem hideName_nodes (x : Nat) (g : Graph Nat) {v} (h : v ∈ nodes (hideName x g)) :
    v ∈ nodes g ∧ v ≠ x := by
  simp only [nodes,hideName,rename,List.mem_flatMap,List.mem_map,List.mem_cons,List.not_mem_nil,
    or_false] at h
  obtain ⟨_,⟨e,_,rfl⟩,rfl | rfl⟩ := h
  · exact e.src.property
  · exact e.dst.property

def Agrees (hidden : List Nat) (s t : Valuation) := ∀ x, x ∉ hidden → s x = t x

def hideNames : List Nat → Graph Nat → Graph Nat
  | [], g => g
  | x::xs, g => hideName x (hideNames xs g)

theorem hideNames_exact (hidden : List Nat) (g : Graph Nat) (s : Valuation) :
    Sat s (hideNames hidden g) ↔ ∃ t, Agrees hidden s t ∧ Sat t g := by
  induction hidden generalizing s with
  | nil =>
    constructor
    · intro h; exact ⟨s,fun _ _ => rfl,h⟩
    · rintro ⟨t,h,sat⟩
      have eq : s = t := funext fun i => h i (by simp)
      exact eq ▸ sat
  | cons x xs ih =>
    simp only [hideNames,hideName_exact,ih]
    constructor
    · rintro ⟨z,t,h,st⟩
      refine ⟨t,?_,st⟩
      intro i hi
      obtain ⟨ne,absent⟩ := (show i ≠ x ∧ i ∉ xs by simpa using hi)
      simpa [override,ne] using h i absent
    · rintro ⟨t,h,st⟩
      refine ⟨t x,t,?_,st⟩
      intro i hi
      by_cases eq : i = x
      · simp [eq,override]
      · simpa [override,eq] using h i (by simp [eq,hi])

theorem hideNames_nodes (xs : List Nat) (g : Graph Nat) {v} (h : v ∈ nodes (hideNames xs g)) :
    v ∈ nodes g ∧ v ∉ xs := by
  induction xs with
  | nil => exact ⟨h,by simp⟩
  | cons x xs ih =>
    obtain ⟨mem,ne⟩ := hideName_nodes x _ h
    exact ⟨(ih mem).1,by simp [ne,(ih mem).2]⟩

/-- The catalogue need contain only the actual endpoints. The ambient type can be infinite. -/
theorem normalize_supported (ports : List Nat) (g : Graph Nat)
    (covered : ∀ v ∈ nodes g, v ∈ ports) (s : Valuation) :
    Sat s (normalized ports g) ↔ Sat s g := by
  unfold normalized
  rw [Sat,sparse_exact]
  simp only [rows,List.forall_mem_flatMap,List.forall_mem_map,tightest_exact,List.mem_filter,
    decide_eq_true_eq,Sat]
  constructor
  · rintro ⟨ok,h⟩
    exact ⟨ok,fun e he => h e.src (covered _ (endpoint_mem he).1) e.dst
      (covered _ (endpoint_mem he).2) e ⟨he,rfl,rfl⟩⟩
  · rintro ⟨ok,h⟩
    exact ⟨ok,fun _ _ _ _ e ⟨he,hs,hd⟩ => hs ▸ hd ▸ h e he⟩

theorem normalized_nodes (ports : List Nat) (g : Graph Nat) {v}
    (h : v ∈ nodes (normalized ports g)) : v ∈ ports := by
  simp only [nodes,normalized,sparse,rows,List.mem_flatMap,List.mem_filterMap,List.mem_map,
    List.mem_cons,List.not_mem_nil,or_false] at h
  obtain ⟨_,⟨r,⟨i,hi,j,hj,rfl⟩,someEdge⟩,hv⟩ := h
  simp only [Option.map_eq_some_iff] at someEdge
  obtain ⟨_,_,rfl⟩ := someEdge
  rcases hv with rfl | rfl <;> assumption


def Hidden (xs : List Nat) (p : Valuation → Prop) (s : Valuation) :=
  ∃ t, Agrees xs s t ∧ p t

def Principal (xs : List Nat) (p q : Valuation → Prop) :=
  (∀ s, q s → Hidden xs p s) ∧
  ∀ candidate : Valuation → Prop, (∀ s, candidate s → Hidden xs p s) → ∀ s, candidate s → q s

def patch (ids : List Nat) (s t : Valuation) (i : Nat) := if i ∈ ids then t i else s i

theorem hidden_append (xs ys : List Nat) (p : Valuation → Prop) (s : Valuation) :
    Hidden xs (Hidden ys p) s ↔ Hidden (xs ++ ys) p s := by
  constructor
  · rintro ⟨u,hu,t,ht,ok⟩
    exact ⟨t,fun i hi => (hu i (fun h => hi (List.mem_append_left _ h))).trans
      (ht i (fun h => hi (List.mem_append_right _ h))),ok⟩
  · rintro ⟨t,h,ok⟩
    refine ⟨patch xs s t,fun i hi => by simp [patch,hi],t,?_,ok⟩
    intro i hi
    by_cases hx : i ∈ xs
    · simp [patch,hx]
    · simpa [patch,hx] using h i (by simp [hi,hx])

def Stable (names : List Nat) (p : Valuation → Prop) :=
  ∀ s t, (∀ i ∈ names, s i = t i) → (p s ↔ p t)

def Separate (hidden names : List Nat) := ∀ i ∈ names, i ∉ hidden

theorem independent_hidden (ls rs ln rn cn : List Nat) (p q c : Valuation → Prop)
    (ps : Stable ln p) (qs : Stable rn q) (cs : Stable cn c)
    (lp : Separate rs ln) (rq : Separate ls rn) (lc : Separate ls cn) (rc : Separate rs cn)
    (s : Valuation) :
    (c s ∧ Hidden ls p s ∧ Hidden rs q s) ↔
      Hidden (ls ++ rs) (fun t => c t ∧ p t ∧ q t) s := by
  constructor
  · rintro ⟨csat,⟨u,hu,pu⟩,⟨v,hv,qv⟩⟩
    let t := patch ls v u
    refine ⟨t,?_,(cs s t ?_).mp csat,(ps u t ?_).mp pu,(qs v t ?_).mp qv⟩
    · intro i hi
      have hl : i ∉ ls := fun h => hi (List.mem_append_left _ h)
      have hr : i ∉ rs := fun h => hi (List.mem_append_right _ h)
      simpa [t,patch,hl] using hv i hr
    · intro i hi; simpa [t,patch,lc i hi] using hv i (rc i hi)
    · intro i hi
      by_cases h : i ∈ ls
      · simp [t,patch,h]
      · simpa [t,patch,h] using (hu i h).symm.trans (hv i (lp i hi))
    · intro i hi; simp [t,patch,rq i hi]
  · rintro ⟨t,ht,ct,pt,qt⟩
    refine ⟨(cs s t ?_).mpr ct,⟨patch ls s t,fun i hi => by simp [patch,hi],(ps _ t ?_).mpr pt⟩,
      ⟨patch rs s t,fun i hi => by simp [patch,hi],(qs _ t ?_).mpr qt⟩⟩
    · intro i hi; exact ht i (by simp [lc i hi,rc i hi])
    · intro i hi
      by_cases h : i ∈ ls
      · simp [patch,h]
      · simpa [patch,h] using ht i (by simp [h,lp i hi])
    · intro i hi
      by_cases h : i ∈ rs
      · simp [patch,h]
      · simpa [patch,h] using ht i (by simp [h,rq i hi])

def conj (a b : Graph Nat) : Graph Nat := ⟨a.ok && b.ok,a.edges ++ b.edges⟩

theorem conj_exact (a b : Graph Nat) (s : Valuation) :
    Sat s (conj a b) ↔ Sat s a ∧ Sat s b := by
  simp only [Sat,conj,Bool.and_eq_true,List.forall_mem_append]
  grind

theorem sat_stable (g : Graph Nat) : Stable (nodes g) (fun s => Sat s g) := by
  intro s t st
  have h (e) (he : e ∈ g.edges) : holds s e ↔ holds t e := by
    simp [holds,st e.src (endpoint_mem he).1,st e.dst (endpoint_mem he).2]
  exact and_congr_right fun _ => forall_congr' fun e => forall_congr' (h e)

def normal (g : Graph Nat) := normalized (nodes g).eraseDups g

theorem normal_exact (g : Graph Nat) (s : Valuation) : Sat s (normal g) ↔ Sat s g :=
  normalize_supported _ _ (fun i h => by simpa using h) _

/-- Each private-event elimination gives a normalized sparse graph to the next stage. -/
def eraseStages : List Nat → Graph Nat → Graph Nat
  | [], g => normal g
  | x::xs, g => normal (hideName x (eraseStages xs g))

theorem eraseStages_equiv (xs : List Nat) (g : Graph Nat) (s : Valuation) :
    Sat s (eraseStages xs g) ↔ Sat s (hideNames xs g) := by
  induction xs generalizing s with
  | nil => exact normal_exact ..
  | cons x xs ih => simp only [eraseStages,normal_exact,hideNames,hideName_exact,ih]

theorem eraseStages_exact (xs : List Nat) (g : Graph Nat) (s : Valuation) :
    Sat s (eraseStages xs g) ↔ Hidden xs (fun t => Sat t g) s :=
  (eraseStages_equiv xs g s).trans (hideNames_exact xs g s)

theorem normal_nodes (g : Graph Nat) {v} (h : v ∈ nodes (normal g)) : v ∈ nodes g := by
  simpa using normalized_nodes _ _ h

theorem eraseStages_nodes (xs : List Nat) (g : Graph Nat) {v} (h : v ∈ nodes (eraseStages xs g)) :
    v ∈ nodes g ∧ v ∉ xs := by
  induction xs with
  | nil => exact ⟨normal_nodes _ h,by simp⟩
  | cons x xs ih =>
    obtain ⟨mem,ne⟩ := hideName_nodes x _ (normal_nodes _ h)
    exact ⟨(ih mem).1,by simp [ne,(ih mem).2]⟩

inductive Event (Role : Type) where
  | internal (location : Option Nat) (identifier : Nat)
  | boundary (location : Option Nat) (method : Nat) (role : Role)
  deriving DecidableEq

/-- Both private primitive actions and public method roles have distinct occurrence identities. -/
inductive Source (E : Type) where
  | skip
  | atom (e : E)
  | seq (left right : Source E)
  | hide (names : List Nat) (body : Source E)

def Source.reference : Source E → List E
  | .skip => []
  | .atom a => [a]
  | .seq a b => a.reference ++ b.reference
  | .hide _ s => s.reference

def Source.hidden : Source E → List Nat
  | .skip | .atom _ => []
  | .seq a b => a.hidden ++ b.hidden
  | .hide ns s => ns ++ s.hidden

structure Layout (E : Type) where
  index : E → Nat
  launch : E → Nat
  publication : E → Nat
  conflict : E → E → Bool

def Interferes (R W : E → Cell → Prop) (a b : E) :=
  (∃ k, W a k ∧ (R b k ∨ W b k)) ∨ (∃ k, W b k ∧ (R a k ∨ W a k))

/-- Arbitrary source footprints may be supplied extensionally, with a decision
    procedure for their overlap when an executable source compiler is wanted. -/
def fromFootprints (index : E → Nat) (launch publication : O → Nat) (owner : E → O)
    (R W : E → Cell → Prop) [DecidableRel (Interferes R W)] : Layout E :=
  ⟨index,launch ∘ owner,publication ∘ owner,fun a b => decide (Interferes R W a b)⟩

/-- Mathematical footprints can be arbitrary predicates, as in the source theorem. -/
noncomputable def extensionalFootprints (index : E → Nat) (launch publication : O → Nat)
    (owner : E → O) (R W : E → Cell → Prop) : Layout E := by
  classical exact fromFootprints index launch publication owner R W

@[simp] theorem extensional_conflict (index : E → Nat) (launch publication : O → Nat)
    (owner : E → O) (R W : E → Cell → Prop) (a b) :
    (extensionalFootprints index launch publication owner R W).conflict a b = true ↔
      Interferes R W a b := by
  classical simp [extensionalFootprints,fromFootprints]

def earlier [DecidableEq E] (a b : E) : List E → Prop
  | [] => False
  | x::xs => if x = a then b ∈ xs else earlier a b xs

def pairs : List E → List (E × E)
  | [] => []
  | a::xs => xs.map (a,·) ++ pairs xs

theorem pair_members {xs : List E} (h : (a,b) ∈ pairs xs) : a ∈ xs ∧ b ∈ xs := by
  induction xs with
  | nil => simp [pairs] at h
  | cons u us ih =>
    simp only [pairs,List.mem_append,List.mem_map,Prod.mk.injEq] at h
    rcases h with ⟨_,hx,rfl,rfl⟩ | hp
    · simp [hx]
    · exact ⟨List.mem_cons_of_mem _ (ih hp).1,List.mem_cons_of_mem _ (ih hp).2⟩

theorem pairs_exact [DecidableEq E] (a b : E) (xs : List E) :
    (a,b) ∈ pairs xs ↔ earlier a b xs := by
  induction xs with
  | nil => simp [pairs,earlier]
  | cons x xs ih =>
    simp only [pairs,earlier,List.mem_append,List.mem_map,Prod.mk.injEq]
    by_cases eq : x = a
    · subst x
      simp only [ite_true,true_and,exists_eq_right]
      exact ⟨fun h => h.elim id (fun p => (pair_members p).2),Or.inl⟩
    · simp [eq,ih]

def Strict (a b : Time) := a.1 < b.1 ∨ a.1 = b.1 ∧ a.2 < b.2
def Weak (a b : Time) := a.1 < b.1 ∨ a.1 = b.1 ∧ a.2 ≤ b.2

@[simp] theorem before_iff (s : Valuation) (a b) :
    Timing.Meaning (axes s) (.before a b) ↔ Strict (s a) (s b) := by
  simp [Timing.Meaning,Timing.lePhase,axes,Strict]; omega

@[simp] theorem notAfter_iff (s : Valuation) (a b) :
    Timing.Meaning (axes s) (.notAfter a b) ↔ Weak (s a) (s b) := by
  simp [Timing.Meaning,Timing.lePhase,axes,Weak]

def Window (m : Layout E) (s : Valuation) (e : E) :=
  Weak (s (m.launch e)) (s (m.index e)) ∧ Weak (s (m.index e)) (s (m.publication e))

def Order (m : Layout E) (s : Valuation) (a b : E) :=
  m.conflict a b = true → Strict (s (m.index a)) (s (m.index b)) ∧
    Weak (s (m.publication a)) (s (m.publication b))

def Feasible [DecidableEq E] (m : Layout E) (ref : List E) (s : Valuation) :=
  (∀ e ∈ ref, Window m s e) ∧ ∀ a b, earlier a b ref → Order m s a b

theorem ordered_iff [DecidableEq E] (m : Layout E) (ref : List E) (s : Valuation) :
    Feasible m ref s ↔ (∀ e ∈ ref, Window m s e) ∧ ref.Pairwise (Order m s) := by
  unfold Feasible
  apply and_congr_right
  intro _
  simp only [← pairs_exact]
  have h (xs : List E) : (∀ a b, (a,b) ∈ pairs xs → Order m s a b) ↔ xs.Pairwise (Order m s) := by
    induction xs with
    | nil => simp [pairs]
    | cons x xs ih =>
      rw [List.pairwise_cons,← ih]
      simp only [pairs,List.mem_append,List.mem_map,Prod.mk.injEq]
      grind
  exact h ref

def atomClauses (m : Layout E) (e : E) : List (Timing.Clause Nat) :=
  [.notAfter (m.launch e) (m.index e),.notAfter (m.index e) (m.publication e)]

def cross (m : Layout E) (ls rs : List E) : List (E × E) :=
  ls.flatMap fun a => (rs.filter (m.conflict a)).map (a,·)

def coupling (m : Layout E) (ls rs : List E) : List (Timing.Clause Nat) :=
  (cross m ls rs).flatMap fun (a,b) =>
    [.before (m.index a) (m.index b),.notAfter (m.publication a) (m.publication b)]

theorem atom_exact (m : Layout E) (e : E) (s : Valuation) :
    Sat s (compile (atomClauses m e)) ↔ Window m s e := by
  rw [compile_exact]; simp [atomClauses,Window]

theorem coupling_exact (m : Layout E) (ls rs : List E) (s : Valuation) :
    Sat s (compile (coupling m ls rs)) ↔ ∀ a ∈ ls, ∀ b ∈ rs, Order m s a b := by
  rw [compile_exact]
  simp [coupling,cross,Order]
  constructor
  · intro h a ha b hb hc
    exact ⟨(before_iff s _ _).mp (h _ a b ha hb hc (Or.inl rfl)),
      (notAfter_iff s _ _).mp (h _ a b ha hb hc (Or.inr rfl))⟩
  · intro h c a b ha hb hc eq
    rcases eq with rfl | rfl
    · exact (before_iff ..).mpr (h a ha b hb hc).1
    · exact (notAfter_iff ..).mpr (h a ha b hb hc).2


def vocab (m : Layout E) (es : List E) := es.flatMap fun e => [m.index e,m.launch e,m.publication e]

theorem feasible_stable [DecidableEq E] (m : Layout E) (es : List E) :
    Stable (vocab m es) (Feasible m es) := by
  intro s t agree
  have equal e (he : e ∈ es) :
      s (m.index e) = t (m.index e) ∧ s (m.launch e) = t (m.launch e) ∧
        s (m.publication e) = t (m.publication e) :=
    ⟨agree _ (List.mem_flatMap.mpr ⟨e,he,by simp⟩),
     agree _ (List.mem_flatMap.mpr ⟨e,he,by simp⟩),agree _ (List.mem_flatMap.mpr ⟨e,he,by simp⟩)⟩
  unfold Feasible
  apply and_congr
  · exact forall_congr' fun e => forall_congr' fun he => by
      obtain ⟨i,l,p⟩ := equal e he
      simp only [Window,i,l,p]
  · exact forall_congr' fun a => forall_congr' fun b => forall_congr' fun h => by
      obtain ⟨ha,hb⟩ := pair_members ((pairs_exact a b es).mpr h)
      simp only [Order,(equal a ha).1,(equal a ha).2.2,(equal b hb).1,(equal b hb).2.2]

theorem feasible_append [DecidableEq E] (m : Layout E) (a b : List E) (s : Valuation) :
    Feasible m (a ++ b) s ↔ Sat s (compile (coupling m a b)) ∧ Feasible m a s ∧ Feasible m b s := by
  rw [coupling_exact]
  simp only [ordered_iff,List.forall_mem_append,List.pairwise_append]
  grind

theorem hidden_congr (xs : List Nat) {p q : Valuation → Prop} (eq : ∀ t, p t ↔ q t) (s) :
    Hidden xs p s ↔ Hidden xs q s :=
  exists_congr fun t => and_congr_right fun _ => eq t

@[simp] theorem hidden_nil (p : Valuation → Prop) (s : Valuation) : Hidden [] p s ↔ p s := by
  constructor
  · rintro ⟨t,h,pt⟩
    exact (funext fun i => h i (by simp)) ▸ pt
  · intro h; exact ⟨s,fun _ _ => rfl,h⟩

def Source.scoped (m : Layout E) : Source E → Prop
  | .skip | .atom _ => True
  | .seq a b =>
    a.scoped m ∧ b.scoped m ∧ Separate a.hidden b.hidden ∧
    Separate a.hidden (vocab m b.reference) ∧ Separate b.hidden (vocab m a.reference) ∧
    Separate a.hidden (nodes (compile (coupling m a.reference b.reference))) ∧
    Separate b.hidden (nodes (compile (coupling m a.reference b.reference)))
  | .hide xs b => b.scoped m ∧ Separate xs b.hidden

def Source.graph (m : Layout E) : Source E → Graph Nat
  | .skip => normal (compile [])
  | .atom e => normal (compile (atomClauses m e))
  | .seq a b => normal (conj (compile (coupling m a.reference b.reference))
      (conj (a.graph m) (b.graph m)))
  | .hide xs b => normal (eraseStages xs (b.graph m))

theorem source_exact [DecidableEq E] (m : Layout E) (src : Source E) (scope : src.scoped m) (s) :
    Sat s (src.graph m) ↔ Hidden src.hidden (Feasible m src.reference) s := by
  induction src generalizing s with
  | skip => simp [Source.graph,normal_exact,Source.hidden,Source.reference,ordered_iff,compile_exact]
  | atom e => simp [Source.graph,normal_exact,atom_exact,Source.hidden,Source.reference,ordered_iff]
  | seq a b ia ib =>
    obtain ⟨sa,sb,_,ra,lb,la,rb⟩ := scope
    simp only [Source.graph,normal_exact,conj_exact,ia sa,ib sb,Source.hidden,Source.reference]
    exact (independent_hidden _ _ _ _ _ _ _ _ (feasible_stable m _) (feasible_stable m _)
      (sat_stable _) lb ra la rb s).trans (hidden_congr _ (fun t => (feasible_append m _ _ t).symm) s)
  | hide xs b ih =>
    simp only [Source.graph,normal_exact,eraseStages_exact,Hidden,Source.hidden,Source.reference]
    exact (exists_congr fun t => and_congr_right fun _ => ih scope.1 t).trans (hidden_append ..)

def clauseNodes : Timing.Clause Nat → List Nat
  | .before a b | .notAfter a b | .cycles a b _ _ => [a,b]

theorem compile_nodes (cs : List (Timing.Clause Nat)) (v) :
    v ∈ nodes (compile cs) ↔ ∃ c ∈ cs, v ∈ clauseNodes c := by
  simp only [nodes,compile,List.mem_flatMap]
  constructor
  · rintro ⟨e,⟨c,hc,he⟩,hv⟩
    refine ⟨c,hc,?_⟩
    cases c <;> simp [compileClause] at he <;> grind [clauseNodes]
  · rintro ⟨c,hc,hv⟩
    cases c with
    | before a b => exact ⟨⟨b,a,.lex 0 (-1)⟩,⟨_,hc,by simp [compileClause]⟩,by simpa [clauseNodes,or_comm] using hv⟩
    | notAfter a b => exact ⟨⟨b,a,.lex 0 0⟩,⟨_,hc,by simp [compileClause]⟩,by simpa [clauseNodes,or_comm] using hv⟩
    | cycles a b lo hi => exact ⟨⟨a,b,.clock hi⟩,⟨_,hc,by simp [compileClause]⟩,by simpa [clauseNodes] using hv⟩

theorem coupling_nodes (m : Layout E) (as bs : List E) (v) :
    v ∈ nodes (compile (coupling m as bs)) → v ∈ vocab m (as ++ bs) := by
  rw [compile_nodes]
  simp only [coupling,cross,List.mem_flatMap,List.mem_map,List.mem_filter,List.mem_cons,
    List.not_mem_nil,or_false,vocab,List.mem_append]
  rintro ⟨c,⟨p,⟨a,ha,_,⟨hb,_⟩,rfl⟩,rfl | rfl⟩,hc⟩ <;>
    simp [clauseNodes] at hc <;> grind

theorem node_union (a b : Graph Nat) (v) : v ∈ nodes (conj a b) ↔ v ∈ nodes a ∨ v ∈ nodes b := by
  simp [conj,nodes,List.flatMap_append]

theorem source_nodes (m : Layout E) (src : Source E) (scope : src.scoped m) {v}
    (h : v ∈ nodes (src.graph m)) : v ∈ vocab m src.reference ∧ v ∉ src.hidden := by
  induction src with
  | skip => simpa [Source.graph,nodes,compile,normal_nodes] using normal_nodes _ h
  | atom e =>
    have hh := (compile_nodes _ _).mp (normal_nodes _ h)
    simpa [Source.reference,Source.hidden,vocab,atomClauses,clauseNodes,or_comm,or_left_comm,or_assoc] using hh
  | seq a b ia ib =>
    obtain ⟨sa,sb,_,ra,lb,lc,rc⟩ := scope
    have hn := (node_union _ _ _).mp (normal_nodes _ h)
    simp only [Source.reference,Source.hidden,List.mem_append,not_or]
    rcases hn with localMem | kids
    · exact ⟨coupling_nodes _ _ _ _ localMem,lc _ localMem,rc _ localMem⟩
    · rcases (node_union _ _ _).mp kids with hl | hr
      · obtain ⟨hn,absent⟩ := ia sa hl
        exact ⟨by simpa [vocab] using List.mem_append_left (vocab m b.reference) hn,absent,lb _ hn⟩
      · obtain ⟨hn,absent⟩ := ib sb hr
        exact ⟨by simpa [vocab] using List.mem_append_right (vocab m a.reference) hn,ra _ hn,absent⟩
  | hide xs b ih =>
    obtain ⟨hn,absent⟩ := eraseStages_nodes _ _ (normal_nodes _ h)
    obtain ⟨hv,hb⟩ := ih scope.1 hn
    exact ⟨hv,by simpa [Source.hidden] using And.intro absent hb⟩

def sourceExport (m : Layout E) (src : Source E) (imported : List (Timing.Clause Nat)) (outer : List Nat) :=
  normal (eraseStages outer (conj (compile imported) (src.graph m)))

def FeasibleImported [DecidableEq E] (m : Layout E) (src : Source E) (im : List (Timing.Clause Nat)) (s) :=
  Feasible m src.reference s ∧ ∀ c ∈ im, Timing.Meaning (axes s) c

def Scoped (m : Layout E) (src : Source E) (im : List (Timing.Clause Nat)) (outer : List Nat) :=
  src.scoped m ∧ Separate outer src.hidden ∧ Separate src.hidden (nodes (compile im))

theorem source_imported_exact [DecidableEq E] (m : Layout E) (src : Source E)
    (im : List (Timing.Clause Nat)) (outer : List Nat) (scope : Scoped m src im outer) (s) :
    Sat s (sourceExport m src im outer) ↔
      Hidden (outer ++ src.hidden) (FeasibleImported m src im) s := by
  unfold sourceExport
  rw [normal_exact,eraseStages_exact]
  apply Iff.trans _ (hidden_append ..)
  apply exists_congr
  intro t
  apply and_congr_right
  intro _
  change Sat t (conj (compile im) (src.graph m)) ↔ _
  rw [conj_exact,source_exact m src scope.1]
  constructor
  · rintro ⟨captured,u,hu,fu⟩
    have same := (sat_stable (compile im)) t u (fun i hi => hu i (scope.2.2 i hi))
    exact ⟨u,hu,fu,(compile_exact u im).mp (same.mp captured)⟩
  · rintro ⟨u,hu,fu,clauses⟩
    have same := (sat_stable (compile im)) t u (fun i hi => hu i (scope.2.2 i hi))
    exact ⟨same.mpr ((compile_exact u im).mpr clauses),u,hu,fu⟩


/-- The vocabulary condition permits ambient names outside the public interface
    whenever they are either unused or private. -/
def Supported (m : Layout E) (src : Source E) (im : List (Timing.Clause Nat)) (outer boundary : List Nat) :=
  ∀ v, (v ∈ vocab m src.reference ∨ ∃ c ∈ im, v ∈ clauseNodes c) →
    v ∉ outer ++ src.hidden → v ∈ boundary

theorem projected_endpoints (m : Layout E) (src : Source E) (im : List (Timing.Clause Nat))
    (outer boundary : List Nat) (scope : Scoped m src im outer)
    (support : Supported m src im outer boundary) {v}
    (member : v ∈ nodes (eraseStages outer (conj (compile im) (src.graph m)))) : v ∈ boundary := by
  obtain ⟨hn,noOuter⟩ := eraseStages_nodes outer _ member
  rcases (node_union _ _ _).mp hn with hi | hs
  · exact support v (.inr ((compile_nodes im v).mp hi)) (by simp [noOuter,scope.2.2 v hi])
  · obtain ⟨hs,notPrivate⟩ := source_nodes m src scope.1 hs
    exact support v (.inl hs) (by simp [noOuter,notPrivate])

private theorem unique_catalogue : (xs : List Nat) → xs.eraseDups.Nodup
  | [] => by simp
  | a::xs => by
    rw [List.eraseDups_cons,List.nodup_cons]
    exact ⟨by simp,unique_catalogue _⟩
termination_by xs => xs.length
decreasing_by
  have bound := List.length_filter_le (fun b : Nat => !b == a) xs
  simp; omega

/-- The `ok` bit is counted as one extra optional contradiction, as in the
    Isabelle edge-list representation. Repeated names in a supplied list of
    boundary names are counted only once. -/
theorem bounded_source_inference [DecidableEq E] (m : Layout E) (src : Source E)
    (im : List (Timing.Clause Nat)) (outer boundary : List Nat)
    (scope : Scoped m src im outer) (support : Supported m src im outer boundary) :
    let g := sourceExport m src im outer
    Principal (outer ++ src.hidden) (FeasibleImported m src im) (fun s => Sat s g) ∧
    (∀ v ∈ nodes g, v ∈ boundary) ∧
    g.edges.length + 1 ≤ boundary.eraseDups.length ^ 2 + 1 := by
  let raw := eraseStages outer (conj (compile im) (src.graph m))
  have covers {v} (hv : v ∈ nodes raw) : v ∈ boundary := projected_endpoints _ _ _ _ _ scope support hv
  have same := source_imported_exact m src im outer scope
  refine ⟨⟨fun s => (same s).mp,fun _ hc s accepted => (same s).mpr (hc s accepted)⟩,
    fun _ hv => covers (normal_nodes raw hv),?_⟩
  have nd := unique_catalogue (nodes raw)
  have size : (nodes raw).eraseDups.length ≤ boundary.eraseDups.length :=
    nd.length_le_of_subset (fun _ h => by simpa using covers (by simpa using h))
  have square := Nat.mul_le_mul size size
  exact Nat.add_le_add_right (Nat.le_trans (normalized_size (nodes raw).eraseDups raw)
    (by simpa [Nat.pow_two] using square)) 1

/-- Specialization by a public predicate retains exactly those source witnesses
    whose public binding the caller selected. -/
theorem specialization_exact [DecidableEq E] (m : Layout E) (src : Source E)
    (im : List (Timing.Clause Nat)) (outer : List Nat) (scope : Scoped m src im outer)
    (select : Valuation → Prop) (s) :
    (select s ∧ Sat s (sourceExport m src im outer)) ↔
      select s ∧ Hidden (outer ++ src.hidden) (FeasibleImported m src im) s :=
  and_congr_right fun _ => source_imported_exact m src im outer scope s

/-- The enclosing module projects its own names and consumes only the shipped child graph. -/
theorem opaque_consumer [DecidableEq E] (m : Layout E) (src : Source E)
    (im : List (Timing.Clause Nat)) (outer : List Nat) (scope : Scoped m src im outer)
    (parent : Graph Nat) (parentHidden : List Nat) (s : Valuation) :
    Sat s (eraseStages parentHidden (conj (sourceExport m src im outer) parent)) ↔
      Hidden parentHidden (fun t => Sat t parent ∧
        Hidden (outer ++ src.hidden) (FeasibleImported m src im) t) s := by
  exact (eraseStages_exact ..).trans (hidden_congr _ (fun t => by
    rw [conj_exact,source_imported_exact m src im outer scope,and_comm]) s)

end Multicycle.PrincipalSource

#audit_multicycle
