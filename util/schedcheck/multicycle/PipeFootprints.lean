import PipeRows

/-! The private handoff is the accumulator's saved value for call h.
Scale reads that value at +3. Its result belongs to h and is observed
at +5. The launch slot is indexed by clock, so overlapping operations
in different slots do not interfere just because they use one scaler. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.PrincipalSource
namespace Schedcheck.Multicycle.PipeRows
open Contract_Pipe (Method)
open RowFootprintExamples

abbrev Event (H : Type) := AccEv H ⊕ H
abbrev Key (H : Type) := AccKey H ⊕ (H ⊕ Nat)

variable {H P : Type} [DecidableEq H]

def saved (h : H) : Key H := .inl (.inr h)
def result (h : H) : Key H := .inr (.inl h)
def slot (H : Type) (t : Nat) : Key H := .inr (.inr t)

namespace Scaler
variable {t : Sample H Contract_Scale.Method String} (calls : Inventory t) (factor : Nat)

def reads (h : H) (k : Key H) := k = saved h

def writes (t : Sample H Contract_Scale.Method String) (h : H) (k : Key H) :=
  k = result h ∨ k = slot H (t.accept h).cycle

def apply (t : Sample H Contract_Scale.Method String) (factor : Nat) : Step H (Key H) Nat :=
  fun h st => some fun k =>
    if k = result h ∨ k = slot H (t.accept h).cycle then factor * st (saved h) else st k

theorem locality (t : Sample H Contract_Scale.Method String) (h : H) :
    Local (reads h) (writes t h) (apply t factor h) := by
  constructor
  · intro st u eq k untouched
    cases Option.some.inj eq
    simp [writes] at untouched
    simp [untouched]
  · intro st st' agree
    refine ⟨by simp [apply], ?_⟩
    intro u v hu hv k write
    cases Option.some.inj hu
    cases Option.some.inj hv
    unfold writes at write
    simp [write, agree (saved h) rfl]

def stamp (t : Sample H Contract_Scale.Method String) (h : H) : CutTime :=
  ⟨(t.accept h).cycle, 0⟩

def model : FootprintModel H Contract_Scale.Method String H (Key H) Nat CutTime where
  sample := t
  R := reads
  W := writes t
  step := apply t factor
  locality := locality factor t
  phys := calls.trace (fun h => [h]) (stamp t)
  physNodup := calls.nodup _ _ id (by simp) (by simp)
  stamp := stamp t
  chronological := calls.chronological _ _
  callEvents h := [h]
  eventCall := id
  callOwned := by simp
  callNodup := by simp
  inventory := calls.mem_trace _ _
  callPublish := callPublishTime Contract_Scale.contract t (fun _ => 1)
  callDeadline h _ e mem := by
    cases List.mem_singleton.mp mem
    left
    cases m : t.method h <;>
      simp [stamp, callPublishTime, Contract_Scale.contract, Contract_Scale.clock, m] <;> omega
  callInternal := by simp

omit [DecidableEq H] in
theorem interfere_iff {a b : H} (ne : a ≠ b) :
    Interferes reads (writes t) a b ↔ (t.accept a).cycle = (t.accept b).cycle := by
  constructor
  · rintro (⟨k,wa,rw⟩ | ⟨k,wb,rw⟩) <;>
      simp only [reads, writes, saved, result, slot] at * <;> grind
  · intro eq
    exact .inl ⟨_, .inr rfl, .inr (.inr (congrArg (slot H) eq))⟩

theorem cover : (model calls factor).DirectRowsCoverFootprints Contract_Scale.contract.rows := by
  intro a b la lb ne p unsupported
  have same : (t.accept a).cycle = (t.accept b).cycle := by
    apply Classical.byContradiction
    intro diff
    have indep := mt (interfere_iff (t := t) ne).mp diff
    apply unsupported
    cases p <;> intro e he f hf dep <;>
      cases List.mem_singleton.mp he <;> cases List.mem_singleton.mp hf <;> exact (indep dep).elim
  have all (k : Restriction) : k ∈ selected t Contract_Scale.contract.rows a b := by
    change t.live a = true at la
    change t.live b = true at lb
    cases ma : t.method a <;> cases mb : t.method b <;> cases k <;>
      simp [selected_iff, Contract_Scale.contract, Interaction.matches, Span.contains, Span.any,
        Option.all, CalendarSyntax.Guard.eval, Multicycle.Calendar.lag, ne, la, lb, ma, same]
  change Forbids t _ _ _ _
  cases p with
  | joint => exact (forbids_joint_iff ..).mpr (.inl (all .separate))
  | forward => exact (forbids_forward_iff ..).mpr (.inr (all .after))
  | reverse => exact (forbids_reverse_iff ..).mpr (.inl (all .before))

end Scaler

variable {s : Sample H Method String} (i : Inventory s) (delta : H → Nat) (factor : Nat)

def accCalls : Inventory (acc s) := ⟨i.ids, i.unique, i.full⟩

def scaleCalls : Inventory (scale s) where
  ids := i.ids.filter (fun h => decide (s.method h = .m_step))
  unique := List.Pairwise.filter _ i.unique
  full h := by simp [scale, i.full]

def body (s : Sample H Method String) (h : H) : List H :=
  if s.method h = .m_step then [h] else []

def events (s : Sample H Method String) (h : H) : List (Event H) :=
  match s.method h with
  | .m_step => [.inl (h,false), .inr h, .inl (h,true)]
  | .m_clear => [.inl (h,false)]

def call : Event H → H := Sum.elim Prod.fst id

def stamp (s : Sample H Method String) : Event H → CutTime :=
  Sum.elim (accStamp (acc s)) (Scaler.stamp (scale s))

private def emptyAccess (_ : H) (_ : H ⊕ Nat) := False

def reads (s : Sample H Method String) : Event H → Key H → Prop
  | .inl e => sumFootprint (accR (acc s)) emptyAccess (.inl e)
  | .inr h => Scaler.reads h

def writes (s : Sample H Method String) : Event H → Key H → Prop
  | .inl e => sumFootprint (accW (acc s)) emptyAccess (.inl e)
  | .inr h => Scaler.writes (scale s) h

def step (s : Sample H Method String) (delta : H → Nat) (factor : Nat) :
    Step (Event H) (Key H) Nat
  | .inl e => sumStep (accStep (acc s) delta) (fun _ : H => fun st => some st) (.inl e)
  | .inr h => Scaler.apply (scale s) factor h

theorem locality (s : Sample H Method String) (e : Event H) :
    Local (reads s e) (writes s e) (step s delta factor e) := by
  cases e with
  | inl e =>
    have idle (h : H) : Local (emptyAccess h) (emptyAccess h)
        (fun st : Store (H ⊕ Nat) Nat => some st) := by
      constructor
      · intro st u eq k _
        cases Option.some.inj eq
        rfl
      · intro st st' _
        refine ⟨by simp, ?_⟩
        intro _ _ _ _ _ impossible
        exact False.elim impossible
    exact sumStep_local (accStep_local (acc s) delta) idle (.inl e)
  | inr h => exact Scaler.locality factor (scale s) h

omit [DecidableEq H] in
theorem owned (s : Sample H Method String) (h : H) (e : Event H) (mem : e ∈ events s h) :
    call e = h := by
  cases m : s.method h <;> simp [events,m] at mem <;> rcases mem with rfl | rfl | rfl <;> rfl

private theorem le_iff (x i y j : Int) :
    (⟨x,i⟩ : CutTime) ≤ ⟨y,j⟩ ↔ x < y ∨ (x = y ∧ i ≤ j) := Iff.rfl

def model : FootprintModel H Method String (Event H) (Key H) Nat CutTime where
  sample := s
  R := reads s
  W := writes s
  step := step s delta factor
  locality := locality delta factor s
  phys := i.trace (events s) (stamp s)
  physNodup := i.nodup _ _ call (by intro h; cases m : s.method h <;> simp [events,m]) (owned s)
  stamp := stamp s
  chronological := i.chronological _ _
  callEvents := events s
  eventCall := call
  callOwned h _ := owned s h
  callNodup h _ := by cases m : s.method h <;> simp [events,m]
  inventory := i.mem_trace _ _
  callPublish := publish s
  callDeadline h _ e mem := by
    cases m : s.method h <;> simp [events,m] at mem <;> rcases mem with rfl | rfl | rfl <;>
      simp [stamp, accStamp, acc, accName, scale, Scaler.stamp, publish, callPublishTime,
        Contract_Pipe.contract, Contract_Pipe.clock, m, le_iff] <;> omega
  callInternal h _ := by
    cases m : s.method h <;>
      simp [events, stamp, accStamp, acc, accName, scale, Scaler.stamp, m, le_iff] <;> grind

omit [DecidableEq H] in
private theorem body_iff (a x : H) : x ∈ body s a ↔ x = a ∧ s.method a = .m_step := by
  cases ma : s.method a <;> simp [body, ma]

omit [DecidableEq H] in
private theorem acc_event (a : H) (e : AccEv H) :
    .inl e ∈ events s a ↔ e ∈ accEvents (acc s) a := by
  cases ma : s.method a <;> simp [events, accEvents, acc, accName, ma]

omit [DecidableEq H] in
private theorem scale_event (a h : H) :
    .inr h ∈ events s a ↔ h ∈ body s a := by
  cases ma : s.method a <;> simp [events, body, ma]

omit [DecidableEq H] in
/-- A scaler read and an accumulator write can meet only on the
saved value of the very same occurrence. -/
private theorem handoff (s : Sample H Method String) (e : AccEv H) (h : H)
    (dep : Interferes (reads s) (writes s) (.inl e) (.inr h)) : e.1 = h := by
  rcases dep with ⟨k,write,read|other⟩ | ⟨k,write,use⟩
  · change k = saved h at read
    subst k
    change accW (acc s) e (.inr h) at write
    cases m : (acc s).method e.1 <;> cases phase : e.2 <;>
      simp [accW,m,phase] at write
    exact write.symm
  · rcases (show Scaler.writes (scale s) h k from other) with rfl | rfl <;> exact False.elim write
  · rcases (show Scaler.writes (scale s) h k from write) with rfl | rfl <;>
      exact False.elim (use.elim id id)

/-- The public rows cover the combined implementation, including
delayed publication of the accumulator and the private +3 handoff. -/
theorem cover : (model i delta factor).RowsCoverFootprints Contract_Pipe.contract.rows := by
  refine enclose_two_children_rows_cover (model i delta factor)
    (AccRows.physical (accCalls i) delta) (Scaler.model (scaleCalls i) factor)
    CutTime.le_total (AccRows.physical_cover _ _).toRowsCover (Scaler.cover _ _).toRowsCover
    (fun h => [h]) (body s) ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
  · intro a la x hx
    cases List.mem_singleton.mp hx
    exact la
  · intro a la x hx
    obtain ⟨rfl,step⟩ := (body_iff ..).mp hx
    exact Bool.and_eq_true_iff.mpr ⟨la, decide_eq_true step⟩
  · intro a b _ _ ne x hx y hy
    rw [List.mem_singleton.mp hx, List.mem_singleton.mp hy]
    exact ne
  · intro a b _ _ ne x hx y hy
    rw [((body_iff ..).mp hx).1, ((body_iff ..).mp hy).1]
    exact ne
  · intro a b _ _ ne e he f hf dep
    change e ∈ events s a at he
    change f ∈ events s b at hf
    change Interferes (reads s) (writes s) e f at dep
    have diff : call e ≠ call f := by rw [owned s a e he, owned s b f hf]; exact ne
    cases e with
    | inl x =>
      cases f with
      | inl y =>
        have accDep := (sumInterferes_inl_inl (R₁ := accR (acc s)) (W₁ := accW (acc s))
          (R₂ := emptyAccess) (W₂ := emptyAccess) x y).mp dep
        exact .inl ⟨a,List.mem_cons_self,b,List.mem_cons_self,
          x,(acc_event ..).mp he,y,(acc_event ..).mp hf,accDep,rfl,rfl,Iff.rfl,Iff.rfl⟩
      | inr y => exact False.elim (diff (handoff s x y dep))
    | inr x =>
      cases f with
      | inl y => exact False.elim (diff (handoff s y x dep.symm).symm)
      | inr y =>
        exact .inr ⟨x,(scale_event ..).mp he,y,(scale_event ..).mp hf,
          x,List.mem_cons_self,y,List.mem_cons_self,dep,rfl,rfl,Iff.rfl,Iff.rfl⟩
  · intro a b _ _ ne x hx y hy p
    rw [List.mem_singleton.mp hx, List.mem_singleton.mp hy]
    exact acc_transport s ne p
  · intro a b _ _ ne x hx y hy p
    rw [((body_iff ..).mp hx).1, ((body_iff ..).mp hy).1]
    exact scale_transport s ne p
  · exact fun _ _ la lb ne _ _ _ _ _ => visible s la lb ne
  · exact fun _ _ la lb ne _ _ _ _ _ => visible s la lb ne

/-- All guards have been resolved by admission. Every prefix of
the resulting physical event stream executes from any initial store. -/
theorem run_total (s : Sample H Method String) (es : List (Event H)) (st : Store (Key H) Nat) :
    ∃ out, run (step s delta factor) es st = some out := by
  induction es generalizing st with
  | nil => exact ⟨_,rfl⟩
  | cons e es ih =>
    have total : ∃ u, step s delta factor e st = some u := by
      rcases e with ⟨h,b⟩ | h
      · cases m : (acc s).method h <;> cases b <;> simp [step, sumStep, accStep, m]
      · exact ⟨_,rfl⟩
    obtain ⟨u,eq⟩ := total
    rw [run, eq, Option.bind_some]
    exact ih u

/-- With one owner per call the physical projection is the actual
method body, including the handoff. Idle owners have empty bodies. -/
theorem block_eq (h : H) :
    (model i delta factor).physBlock id h = if s.live h then events s h else [] := by
  let m := model i delta factor
  have mem (e : Event H) : e ∈ m.physBlock id h ↔ s.live h = true ∧ e ∈ events s h := by
    simp only [FootprintModel.physBlock, List.mem_filter, decide_eq_true_eq, id_eq, m.inventory]
    constructor
    · rintro ⟨⟨x,lx,hx⟩,eq⟩
      rw [m.callOwned x lx e hx] at eq
      subst x
      exact ⟨lx,hx⟩
    · rintro ⟨lh,he⟩
      exact ⟨⟨h,lh,he⟩,owned s h e he⟩
  split
  next lh =>
    have perm := (List.perm_ext_iff_of_nodup (m.physNodup.filter _) (m.callNodup h lh)).mpr
      (fun e => (mem e).trans (and_iff_right lh))
    have order : (events s h).Pairwise (fun a b => stamp s a ≤ stamp s b) := by
      cases name : s.method h <;>
        simp [events, stamp, accStamp, acc, accName, scale, Scaler.stamp, name, le_iff] <;> omega
    refine perm.eq_of_pairwise ?_ (m.chronological.filter _) order
    intro a b ha hb ab ba
    have ma : a ∈ events s h := ((mem a).mp ha).2
    change b ∈ events s h at hb
    change stamp s a ≤ stamp s b at ab
    change stamp s b ≤ stamp s a at ba
    cases name : s.method h <;> simp [events,name] at ma hb <;>
      rcases ma with rfl | rfl | rfl <;> rcases hb with rfl | rfl | rfl <;>
      simp [stamp, accStamp, acc, accName, scale, Scaler.stamp, name, le_iff] at ab ba ⊢ <;> omega
  next lh =>
    exact List.eq_nil_iff_forall_not_mem.mpr fun e he => lh ((mem e).mp he).1

/-- An isolated step forwards the new sum to the scaler before
writeback. The product and the committed sum use the same version. -/
theorem step_value {h : H} (stepCall : s.method h = .m_step) (st : Store (Key H) Nat) :
    let total := st (.inl (.inl false)) + delta h
    ∃ u, run (step s delta factor) (events s h) st = some u ∧
      u (result h) = factor * total ∧
      u (.inl (.inl false)) = total ∧ u (.inl (.inl true)) = total := by
  simp [events, stepCall, run, step, sumStep, accStep, acc, accName,
    Scaler.apply, saved, result, slot]

theorem clear_value {h : H} (clear : s.method h = .m_clear) (st : Store (Key H) Nat) :
    ∃ u, run (step s delta factor) (events s h) st = some u ∧
      u (.inl (.inl false)) = 0 ∧ u (.inl (.inl true)) = 0 ∧
      ∀ a, u (result a) = st (result a) := by
  simp [events, clear, run, step, sumStep, accStep, acc, accName, result]

def recordOwner (owner : H → P) : Key H → Option P
  | .inr (.inl h) => some (owner h)
  | _ => none

/-- Every native publication cut agrees on all public step results
with execution in atomic owner order. No realization is assumed. -/
theorem publishes [DecidableEq P] (owner : H → P) {q : List P} (nd : q.Nodup)
    (sat : Satisfies s Contract_Pipe.contract.rows owner q)
    (publication : P → CutTime)
    (native : ∀ h, s.live h = true → publication (owner h) = publish s h)
    (cut : CutTime) (st out : Store (Key H) Nat)
    (ran : run (step s delta factor)
      ((model i delta factor).phys.filter (fun e => decide (stamp s e ≤ cut))) st = some out) :
    let done := q.filter (fun o => decide (publication o ≤ cut))
    ∃ atomic, run (fun o => run (step s delta factor) ((model i delta factor).physBlock owner o))
        done st = some atomic ∧ Agree (Observed (recordOwner owner) done) out atomic := by
  refine rows_publish_atomically_physical (model i delta factor) CutTime.le_refl CutTime.le_trans
    (cover i delta factor) (fun _ _ => Iff.rfl) nd sat publication native (recordOwner owner)
    ?_ cut st out ran
  intro e _ k write
  cases k with
  | inl => exact .inl rfl
  | inr k =>
    cases k with
    | inr => exact .inl rfl
    | inl h =>
      cases e with
      | inl => exact False.elim write
      | inr x =>
        change Scaler.writes (scale s) x (.inr (.inl h)) at write
        simp [Scaler.writes, result, slot] at write
        subst x
        exact .inr rfl

end Schedcheck.Multicycle.PipeRows
