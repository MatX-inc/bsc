import Multicycle.PrincipalSource

namespace Multicycle.ProtectedCut

open PrincipalSource (Interferes pairs pair_members)

abbrev Store (K V : Type) := K → V
abbrev Step (E K V : Type) := E → Store K V → Option (Store K V)

def Agree (keys : K → Prop) (s t : Store K V) := ∀ k, keys k → s k = t k

/-- These are the native local frame, guard and written-value obligations. -/
structure Local (R W : K → Prop) (f : Store K V → Option (Store K V)) : Prop where
  frame : ∀ {s u}, f s = some u → ∀ k, ¬ W k → u k = s k
  reads : ∀ {s t}, Agree R s t → (f s = none ↔ f t = none) ∧
    ∀ {u v}, f s = some u → f t = some v → Agree W u v

private theorem succeeds {f : S → Option S} {s t u : S} (ok : f s = some u)
    (eq : f s = none ↔ f t = none) : ∃ v, f t = some v := by
  cases h : f t with
  | none => have := eq.mpr h; simp_all
  | some v => exact ⟨v,rfl⟩

theorem swap_success {R W : E → K → Prop} {f : Step E K V} {a b : E}
    (la : Local (R a) (W a) (f a)) (lb : Local (R b) (W b) (f b))
    (free : ¬ Interferes R W a b) {s u v} (one : f a s = some u) (two : f b u = some v) :
    ∃ w, f b s = some w ∧ f a w = some v := by
  have rb : Agree (R b) u s := fun k rd => la.frame one k
    (fun wr => free (.inl ⟨k,wr,.inl rd⟩))
  obtain ⟨w,first⟩ := succeeds two (lb.reads rb).1
  have ra : Agree (R a) s w := fun k rd => (lb.frame first k
    (fun wr => free (.inr ⟨k,wr,.inl rd⟩))).symm
  obtain ⟨z,last⟩ := succeeds one (la.reads ra).1
  have agreeA := (la.reads ra).2 one last
  have agreeB := (lb.reads rb).2 two first
  have eq : z = v := by
    funext k
    by_cases wa : W a k
    · have wb : ¬ W b k := fun wb => free (.inl ⟨k,wa,.inr wb⟩)
      exact (agreeA k wa).symm.trans (lb.frame two k wb).symm
    · rw [la.frame last k wa]
      by_cases wb : W b k
      · exact (agreeB k wb).symm
      · rw [lb.frame first k wb,lb.frame two k wb,la.frame one k wa]
  exact ⟨w,first,eq ▸ last⟩

def run (step : E → S → Option S) : List E → S → Option S
  | [],s => some s
  | e::es,s => (step e s).bind (run step es)

theorem run_append (f : E → S → Option S) (xs ys : List E) (s) :
    run f (xs ++ ys) s = (run f xs s).bind (run f ys) := by
  induction xs generalizing s with
  | nil => rfl
  | cons x xs ih =>
    simp only [List.cons_append,run]
    cases h : f x s <;> simp [ih]

def Before (a b : E) (xs : List E) := (a,b) ∈ pairs xs

@[simp] theorem before_nil (a b : E) : ¬ Before a b [] := by simp [Before,pairs]

@[simp] theorem before_cons (a b x : E) (xs : List E) :
    Before a b (x::xs) ↔ a = x ∧ b ∈ xs ∨ Before a b xs := by
  simp [Before,pairs,eq_comm]; grind

theorem before_append (a b : E) (xs ys : List E) :
    Before a b (xs ++ ys) ↔ Before a b xs ∨ (a ∈ xs ∧ b ∈ ys) ∨ Before a b ys := by
  induction xs with
  | nil => simp
  | cons x xs ih => simp only [List.cons_append,before_cons,ih,List.mem_cons,List.mem_append]; grind

theorem before_filter (p : E → Bool) (a b : E) (xs : List E) :
    Before a b (xs.filter p) ↔ p a = true ∧ p b = true ∧ Before a b xs := by
  induction xs with
  | nil => simp
  | cons x xs ih =>
    by_cases h : p x = true <;> simp [h,ih] <;> grind

theorem before_asymm (nd : xs.Nodup) (ab : Before a b xs) (ba : Before b a xs) : False := by
  induction xs with
  | nil => exact before_nil _ _ ab
  | cons x xs ih =>
    obtain ⟨hn,ht⟩ := List.nodup_cons.mp nd
    rcases (before_cons ..).mp ab with ⟨rfl,h⟩ | h
    · rcases (before_cons ..).mp ba with ⟨rfl,h'⟩ | h'
      · exact hn h
      · exact hn (pair_members h').2
    · rcases (before_cons ..).mp ba with ⟨rfl,h'⟩ | h'
      · exact hn (pair_members h).2
      · exact ih ht h h'

theorem before_total [DecidableEq E] {a b : E} (ne : a ≠ b) (ha : a ∈ xs) (hb : b ∈ xs) :
    Before a b xs ∨ Before b a xs := by
  induction xs with
  | nil => simp at ha
  | cons x xs ih =>
    simp only [List.mem_cons] at ha hb
    simp only [before_cons]
    rcases ha with (rfl | ha) <;> rcases hb with (eq | hb) <;> grind

private theorem free_symm {R W : E → K → Prop} {a b} :
    ¬ Interferes R W a b → ¬ Interferes R W b a := by simp [Interferes,or_comm]

theorem push_front {R W : E → K → Prop} {f : Step E K V}
    (locality : ∀ e, Local (R e) (W e) (f e)) (before after : List E) (x : E)
    (free : ∀ y ∈ before, ¬ Interferes R W y x) (s t)
    (st : run f (before ++ x :: after) s = some t) :
    run f (x :: before ++ after) s = some t := by
  induction before generalizing s with
  | nil => exact st
  | cons y ys ih =>
    change (f y s).bind (run f (ys ++ x :: after)) = some t at st
    obtain ⟨u,fy,rest⟩ := Option.bind_eq_some_iff.mp st
    have moved := ih (fun z hz => free z (List.mem_cons_of_mem y hz)) u rest
    change (f x u).bind (run f (ys ++ after)) = some t at moved
    obtain ⟨v,fx,tail⟩ := Option.bind_eq_some_iff.mp moved
    obtain ⟨w,fx',fy'⟩ := swap_success (locality y) (locality x) (free y (by simp)) fy fx
    simpa [run,fx',fy'] using tail

/-- A realization may invert only independent event pairs. No explicit chain of
    allowed swaps is required from the schedule's producer. -/
theorem reorder {R W : E → K → Prop} {f : Step E K V}
    (locality : ∀ e, Local (R e) (W e) (f e)) {orig target : List E}
    (n₁ : orig.Nodup) (n₂ : target.Nodup) (same : ∀ e, e ∈ orig ↔ e ∈ target)
    (inversion : ∀ a b, Before a b orig → Before b a target → ¬ Interferes R W a b)
    (s t) (st : run f orig s = some t) : run f target s = some t := by
  induction target generalizing orig s with
  | nil =>
    cases orig with
    | nil => exact st
    | cons e es => have := (same e).mp (by simp); simp at this
  | cons x xs ih =>
    obtain ⟨pre,post,eq⟩ := List.append_of_mem ((same x).mpr (by simp))
    subst orig
    have xt := List.nodup_cons.mp n₂
    have nd : (pre ++ post).Nodup := List.Sublist.nodup ((List.append_sublist_append_left _).mpr (List.sublist_cons_self ..)) n₁
    have px : ∀ y ∈ pre, ¬ Interferes R W y x := by
      intro y hy
      have yx : Before y x (pre ++ x::post) := (before_append ..).mpr (.inr (.inl ⟨hy,by simp⟩))
      have ne : y ≠ x := by rintro rfl; exact before_asymm n₁ yx yx
      have mem : y ∈ xs := (List.mem_cons.mp ((same y).mp (List.mem_append_left _ hy))).resolve_left ne
      exact inversion y x yx ((before_cons ..).mpr (.inl ⟨rfl,mem⟩))
    have moved := push_front locality pre post x px s t st
    obtain ⟨u,head,tail⟩ := Option.bind_eq_some_iff.mp moved
    have hx : x ∉ pre ++ post := by
      intro h
      rcases List.mem_append.mp h with mem | mem
      · have twice : Before x x (pre ++ x::post) := (before_append ..).mpr (.inr (.inl ⟨mem,by simp⟩))
        exact before_asymm n₁ twice twice
      · have twice : Before x x (pre ++ x::post) := (before_append ..).mpr (.inr (.inr ((before_cons ..).mpr (.inl ⟨rfl,mem⟩))))
        exact before_asymm n₁ twice twice
    have same' e : e ∈ pre ++ post ↔ e ∈ xs := by
      have eq := same e
      by_cases ne : e = x
      · subst e; simp [hx,xt.1]
      · simpa [ne] using eq
    have inv' a b (ab : Before a b (pre ++ post)) (ba : Before b a xs) : ¬ Interferes R W a b := by
      apply inversion a b _ ((before_cons ..).mpr (.inr ba))
      simp only [before_append,before_cons,List.mem_cons] at ab ⊢
      grind
    exact Option.bind_eq_some_iff.mpr ⟨u,head,ih nd xt.2 same' inv' u tail⟩


def PrefixTarget (done keep : E → Bool) (ref phys : List E) :=
  ref.filter done ++ (phys.filter keep).filter fun e => !(done e)

theorem prefix_target_run [DecidableEq E] {R W : E → K → Prop} {f : Step E K V}
    (locality : ∀ e, Local (R e) (W e) (f e)) (ref phys : List E) (done keep : E → Bool)
    (dr : ref.Nodup) (dp : phys.Nodup) (inv : ∀ e, e ∈ ref ↔ e ∈ phys)
    (ordered : ∀ a b, Before a b ref → Before b a phys → ¬ Interferes R W a b)
    (deadlines : ∀ e ∈ ref, done e = true → keep e = true)
    (publish : ∀ a b, Before a b ref → Interferes R W a b → done b = true → done a = true)
    (s t) (ran : run f (phys.filter keep) s = some t) :
    run f (PrefixTarget done keep ref phys) s = some t := by
  let prefixEvents := phys.filter keep
  have np : prefixEvents.Nodup := List.filter_sublist.nodup dp
  apply reorder locality np _ _ _ s t ran
  · apply List.nodup_append.mpr
    exact ⟨List.filter_sublist.nodup dr,List.filter_sublist.nodup np,by
      intro e he b hb same
      subst b
      simp only [List.mem_filter,Bool.not_eq_true'] at he hb
      simp_all⟩
  · intro e
    simp only [PrefixTarget,List.mem_append,List.mem_filter,Bool.not_eq_true',prefixEvents]
    have scope := inv e
    have late := deadlines e
    cases h : done e <;> simp_all
  · intro a b early after
    have physical := (before_filter keep a b phys).mp early |>.2.2
    rcases (before_append ..).mp after with prior | mixed | pending
    · exact free_symm (ordered b a ((before_filter ..).mp prior).2.2 physical)
    · obtain ⟨complete,other⟩ := mixed
      have bd := (List.mem_filter.mp complete).2
      have ad : done a = false := by simpa using (List.mem_filter.mp other).2
      obtain ⟨ha,hb⟩ := pair_members physical
      have ne : a ≠ b := by rintro rfl; simp_all
      rcases before_total ne ((inv a).mpr ha) ((inv b).mpr hb) with ab | ba
      · exact fun conflict => Bool.noConfusion ((publish a b ab conflict bd).symm.trans ad)
      · exact free_symm (ordered b a ba physical)
    · exact False.elim (before_asymm np early ((before_filter ..).mp pending).2.2)

theorem filtered_blocks (os : List H) (blocks : H → List E) (owner : E → H)
    (owned : ∀ h ∈ os, ∀ e ∈ blocks h, owner e = h) (closed : H → Bool) :
    (os.flatMap blocks).filter (closed ∘ owner) = (os.filter closed).flatMap blocks := by
  induction os with
  | nil => rfl
  | cons h hs ih =>
    have eq (e) (he : e ∈ blocks h) : (closed ∘ owner) e = closed h := by
      simp [owned h (by simp) e he]
    have tail := ih (fun i hi => owned i (List.mem_cons_of_mem h hi))
    cases hc : closed h
    · have empty : (blocks h).filter (closed ∘ owner) = [] := by
        apply List.filter_eq_nil_iff.mpr; intro e he ht; exact Bool.noConfusion (ht.symm.trans ((eq e he).trans hc))
      simp [hc,List.filter_append,empty,tail]
    · have all : (blocks h).filter (closed ∘ owner) = blocks h := by
        apply List.filter_eq_self.mpr; intro e he; exact (eq e he).trans hc
      simp [hc,List.filter_append,all,tail]

theorem collapse {f : E → S → Option S} {method : H → S → Option S} (os : List H)
    (blocks : H → List E) (contract : ∀ h ∈ os, ∀ s, run f (blocks h) s = method h s) (s) :
    run f (os.flatMap blocks) s = run method os s := by
  induction os generalizing s with
  | nil => rfl
  | cons o os ih =>
    simp only [List.flatMap_cons,run_append,contract o (by simp),run]
    cases h : method o s with
    | none => rfl
    | some x => exact ih (fun i hi => contract i (List.mem_cons_of_mem o hi)) x

def Observed (recordOwner : K → Option H) (completed : List H) (k : K) :=
  ∃ h ∈ completed, recordOwner k = some h

theorem observed_perm {recordOwner : K → Option H} {xs ys : List H} (p : xs.Perm ys) (s t : Store K V) :
    Agree (Observed recordOwner xs) s t ↔ Agree (Observed recordOwner ys) s t := by
  have eq : Observed recordOwner xs = Observed recordOwner ys := by
    funext k; apply propext; unfold Observed; simp only [p.mem_iff]
  rw [eq]

theorem pending_frame {f : Step E K V} {R W : E → K → Prop} (locality : ∀ e, Local (R e) (W e) (f e))
    (es : List E) (obs : K → Prop) (noWrite : ∀ e ∈ es, ∀ k, obs k → ¬ W e k) (s t)
    (ok : run f es s = some t) : Agree obs t s := by
  induction es generalizing s with
  | nil => simp only [run,Option.some.injEq] at ok; subst t; exact fun _ _ => rfl
  | cons e es ih =>
    obtain ⟨u,first,rest⟩ := Option.bind_eq_some_iff.mp ok
    have tail := ih (fun x hx => noWrite x (List.mem_cons_of_mem _ hx)) u rest
    intro k hk
    exact (tail k hk).trans ((locality e).frame first k (noWrite e (by simp) k hk))

/-- `closed` and `keep` are the two comparisons against the same physical cut.
    This cut form also applies to ordered cuts represented without a numeric counter. -/
theorem admitted_atomicity [DecidableEq E] {R W : E → K → Prop} {f : Step E K V}
    (locality : ∀ e, Local (R e) (W e) (f e)) (os : List H) (blocks : H → List E) (owner : E → H)
    (phys : List E) (closed : H → Bool) (keep : E → Bool)
    (dr : (os.flatMap blocks).Nodup) (dp : phys.Nodup) (inv : ∀ e, e ∈ os.flatMap blocks ↔ e ∈ phys)
    (ordered : ∀ a b, Before a b (os.flatMap blocks) → Before b a phys → ¬ Interferes R W a b)
    (deadlines : ∀ e ∈ os.flatMap blocks, closed (owner e) = true → keep e = true)
    (pub : ∀ a b, Before a b (os.flatMap blocks) → Interferes R W a b →
      closed (owner b) = true → closed (owner a) = true)
    (owned : ∀ h ∈ os, ∀ e ∈ blocks h, owner e = h)
    (recordOwner : K → Option H)
    (records : ∀ e ∈ os.flatMap blocks, ∀ k, W e k → recordOwner k = none ∨ recordOwner k = some (owner e))
    (method : H → Store K V → Option (Store K V))
    (cert : ∀ h ∈ os, ∀ s, run f (blocks h) s = method h s) (s t : Store K V)
    (ran : run f (phys.filter keep) s = some t) :
    ∃ atomic, run method (os.filter closed) s = some atomic ∧
      Agree (Observed recordOwner (os.filter closed)) t atomic := by
  have arranged := prefix_target_run locality _ _ (closed ∘ owner) keep dr dp inv ordered deadlines pub s t ran
  rw [PrefixTarget,filtered_blocks os blocks owner owned,run_append] at arranged
  obtain ⟨u,ru,tail⟩ := Option.bind_eq_some_iff.mp arranged
  refine ⟨u,(collapse _ blocks (fun h hh => cert h (List.mem_filter.mp hh).1) s) ▸ ru,
    pending_frame locality _ _ ?_ u t tail⟩
  intro e he k observed wrote
  obtain ⟨h,hh,rk⟩ := observed
  obtain ⟨physical,pending⟩ := List.mem_filter.mp he
  have accepted := (inv e).mpr (List.mem_filter.mp physical).1
  have done := (List.mem_filter.mp hh).2
  rcases records e accepted k wrote with missing | own
  · simp_all
  · have eq : h = owner e := Option.some.inj (rk.symm.trans own)
    simp [← eq,done] at pending


theorem pairwise_at (rel : E → E → Prop) (p : xs.Pairwise rel) (xy : Before a b xs) : rel a b := by
  induction xs with
  | nil => exact False.elim (before_nil a b xy)
  | cons x xs ih =>
    obtain ⟨head,rest⟩ := List.pairwise_cons.mp p
    rcases (before_cons ..).mp xy with ⟨rfl,h⟩ | h
    · exact head b h
    · exact ih rest h

theorem constraints_establish_atomicity [DecidableEq E] {T : Type} [LE T] [DecidableLE T]
    {R W : E → K → Prop} {f : Step E K V}
    (trans : ∀ {a b c : T}, a ≤ b → b ≤ c → a ≤ c)
    (locality : ∀ e, Local (R e) (W e) (f e)) (os : List H) (blocks : H → List E)
    (owner : E → H) (phys : List E) (stamp : E → T) (publication : H → T) (cut : T)
    (dr : (os.flatMap blocks).Nodup) (dp : phys.Nodup) (inv : ∀ e, e ∈ os.flatMap blocks ↔ e ∈ phys)
    (chronological : phys.Pairwise (fun a b => stamp a ≤ stamp b))
    (timing : (os.flatMap blocks).Pairwise (fun a b => Interferes R W a b →
      ¬ stamp b ≤ stamp a ∧ publication (owner a) ≤ publication (owner b)))
    (deadline : ∀ e ∈ os.flatMap blocks, stamp e ≤ publication (owner e))
    (owned : ∀ h ∈ os, ∀ e ∈ blocks h, owner e = h)
    (recordOwner : K → Option H)
    (records : ∀ e ∈ os.flatMap blocks, ∀ k, W e k → recordOwner k = none ∨ recordOwner k = some (owner e))
    (method : H → Store K V → Option (Store K V))
    (cert : ∀ h ∈ os, ∀ s, run f (blocks h) s = method h s) (s t : Store K V)
    (ran : run f (phys.filter (fun e => decide (stamp e ≤ cut))) s = some t) :
    ∃ atomic, run method (os.filter (fun o => decide (publication o ≤ cut))) s = some atomic ∧
      Agree (Observed recordOwner (os.filter (fun o => decide (publication o ≤ cut)))) t atomic := by
  apply admitted_atomicity locality os blocks owner phys _ _ dr dp inv _ _ _ owned recordOwner records method cert s t ran
  · intro a b hab hba conflict
    exact ((pairwise_at _ timing hab conflict).1) (pairwise_at (fun a b => stamp a ≤ stamp b) chronological hba)
  · intro e he hp
    exact decide_eq_true (trans (deadline e he) (of_decide_eq_true hp))
  · intro a b hab conflict hb
    exact decide_eq_true (trans (pairwise_at _ timing hab conflict).2 (of_decide_eq_true hb))

/-- The admitted-schedule form takes independent native order edges directly.
    Chronological order identifies the filtered event list with the true physical prefix. -/
theorem chronological_prefix [LE T] [DecidableLE T] (stamp : E → T) (cut : T) (phys : List E)
    (trans : ∀ {a b c : T}, a ≤ b → b ≤ c → a ≤ c)
    (chronological : phys.Pairwise (fun a b => stamp a ≤ stamp b)) :
    ∃ suffix, phys = phys.filter (fun e => decide (stamp e ≤ cut)) ++ suffix := by
  induction phys with
  | nil => exact ⟨[],rfl⟩
  | cons e es ih =>
    obtain ⟨before,rest⟩ := List.pairwise_cons.mp chronological
    by_cases h : stamp e ≤ cut
    · obtain ⟨tail,ht⟩ := ih rest
      exact ⟨tail,by simpa [h] using congrArg (List.cons e) ht⟩
    · have empty : es.filter (fun e => decide (stamp e ≤ cut)) = [] := by
        apply List.filter_eq_nil_iff.mpr
        intro f hf got
        exact h (trans (before f hf) (of_decide_eq_true got))
      exact ⟨e::es,by simp [h,empty]⟩


def dueTime (a b : Lexicographic.Time) : Bool := decide (a.1 < b.1 ∨ a.1 = b.1 ∧ a.2 ≤ b.2)

theorem dueTime_exact (a b : Lexicographic.Time) : dueTime a b = true ↔ PrincipalSource.Weak a b := by
  simp [dueTime,PrincipalSource.Weak]

private theorem weak_trans {a b c : Lexicographic.Time} :
    PrincipalSource.Weak a b → PrincipalSource.Weak b c → PrincipalSource.Weak a c := by
  unfold PrincipalSource.Weak; omega

/-- Source-specialized form of `fas_constraints_establish_atomicity`. The
    independently defined original source semantics supplies each timing premise. -/
theorem source_constraints_atomicity [DecidableEq E] {R W : E → K → Prop} {f : Step E K V}
    (locality : ∀ e, Local (R e) (W e) (f e)) (os : List H) (blocks : H → List E)
    (owner : E → H) (phys : List E) (indices : E → Nat) (launch publication : H → Nat)
    (binding : PrincipalSource.Valuation) (cut : Lexicographic.Time)
    (dr : (os.flatMap blocks).Nodup) (dp : phys.Nodup) (inv : ∀ e, e ∈ os.flatMap blocks ↔ e ∈ phys)
    (chronological : phys.Pairwise (fun a b => PrincipalSource.Weak (binding (indices a)) (binding (indices b))))
    (feasible : PrincipalSource.Feasible (PrincipalSource.extensionalFootprints indices launch publication owner R W)
      (os.flatMap blocks) binding)
    (owned : ∀ h ∈ os, ∀ e ∈ blocks h, owner e = h) (recordOwner : K → Option H)
    (records : ∀ e ∈ os.flatMap blocks, ∀ k, W e k → recordOwner k = none ∨ recordOwner k = some (owner e))
    (method : H → Store K V → Option (Store K V))
    (cert : ∀ h ∈ os, ∀ s, run f (blocks h) s = method h s) (s t : Store K V)
    (ran : run f (phys.filter (fun e => dueTime (binding (indices e)) cut)) s = some t) :
    ∃ atomic, run method (os.filter (fun o => dueTime (binding (publication o)) cut)) s = some atomic ∧
      Agree (Observed recordOwner (os.filter (fun o => dueTime (binding (publication o)) cut))) t atomic := by
  have order {a b} (ab : Before a b (os.flatMap blocks)) (dependent : Interferes R W a b) :
      PrincipalSource.Strict (binding (indices a)) (binding (indices b)) ∧
      PrincipalSource.Weak (binding (publication (owner a))) (binding (publication (owner b))) :=
    feasible.2 a b ((PrincipalSource.pairs_exact ..).mp ab)
      ((PrincipalSource.extensional_conflict ..).mpr dependent)
  apply admitted_atomicity locality os blocks owner phys _ _ dr dp inv _ _ _ owned recordOwner records method cert s t ran
  · intro a b ab ba dependent
    have chronological' := pairwise_at (fun i j => PrincipalSource.Weak (binding (indices i)) (binding (indices j)))
      chronological ba
    have strict := (order ab dependent).1
    unfold PrincipalSource.Weak at chronological'
    unfold PrincipalSource.Strict at strict
    omega
  · intro e he closed
    exact (dueTime_exact ..).mpr (weak_trans (feasible.1 e he).2 ((dueTime_exact ..).mp closed))
  · intro a b ab dependent closed
    exact (dueTime_exact ..).mpr (weak_trans (order ab dependent).2 ((dueTime_exact ..).mp closed))

end Multicycle.ProtectedCut

#audit_multicycle
