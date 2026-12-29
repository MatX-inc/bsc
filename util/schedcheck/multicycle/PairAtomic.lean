import PairFootprints

/-! Run the inferred MkPair model through the physical-block bridge.
Both executions below use the emitted module's method relation at
every site. Only the extra record of a site's own result is updated. -/

open Modular Emit Multicycle.ProtectedCut Multicycle.Annotations Multicycle.SparseSchedule
namespace Schedcheck.Multicycle.PairFootprints
open InferPair

variable (τ : Timing) {H V P : Type} (s : Sample H Bool Empty) (arg : H → V)
  (ops : MkPair.Ops V) (E : EqC V) (u : MkPair.St → Nat → V)
  (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)
  (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U)

def Invoke (e : Event H) (st out : Store (Key H) V) : Prop :=
  (MkPair.modU ops E lv sub).meth (u,sk) (methodAt s e) (arg e.1)
    (pack ops lv sub (focus e st)) (out (.inr e)) (pack ops lv sub (focus e out)) ∧
  ∀ f, f ≠ e → out (.inr f) = st (.inr f)

def Executes : List (Event H) → Store (Key H) V → Store (Key H) V → Prop
  | [], st, out => st = out
  | e :: es, st, out =>
    ∃ mid, Invoke s arg ops E u lv sub sk e st mid ∧ Executes es mid out

variable [DecidableEq H]

theorem step_iff (e : Event H) (st out : Store (Key H) V) :
    step s arg ops E u e st = some out ↔ Invoke s arg ops E u lv sub sk e st out := by
  rw [Invoke, method_iff, step, Option.map_eq_some_iff]
  constructor
  · rintro ⟨t,exec,rfl⟩
    refine ⟨⟨t,exec,by simp [save],?_⟩,fun f ne => by simp [save,ne]⟩
    funext j
    rcases j with ⟨κ,i⟩
    cases κ
    rfl
  · rintro ⟨⟨t,exec,ret,state⟩,frame⟩
    refine ⟨t,exec,?_⟩
    funext k
    cases k with
    | inl i => exact congrFun state ⟨.reg,i⟩
    | inr f =>
      by_cases eq : f = e
      · subst f; simpa [save] using ret
      · simp [save,eq,frame f eq]

theorem executes_iff (es : List (Event H)) (st out : Store (Key H) V) :
    Executes s arg ops E u lv sub sk es st out ↔
    run (step s arg ops E u) es st = some out := by
  induction es generalizing st with
  | nil => simp [Executes,run]
  | cons e es ih =>
    simp only [Executes, run, Option.bind_eq_some_iff, step_iff s arg ops E u lv sub sk, ih]

omit [DecidableEq H] in
/-- Emitted methods in this example always succeed, so no successful
execution premise is needed to obtain a physical result. -/
theorem progress (es : List (Event H)) (st : Store (Key H) V) :
    ∃ out, Executes s arg ops E u lv sub sk es st out := by
  classical
  simp only [executes_iff]
  induction es generalizing st with
  | nil => exact ⟨_,rfl⟩
  | cons e es ih =>
    obtain ⟨t,ran⟩ := succeeds ops E u (methodAt s e) (arg e.1) (focus e st)
    rw [run,step,program,ran]
    exact ih _

variable {s} (i : Inventory s)

def physical (cut : CutTime) :=
  (i.trace events (stamp τ s)).filter fun e => decide (stamp τ s e ≤ cut)

def recordOwner (owner : H → P) : Key H → Option P
  | .inl _ => none
  | .inr e => some (owner e.1)

theorem records (owner : H → P) (e : Event H) (_ : e ∈ (model τ arg ops E u i).phys)
    (k : Key H) (wr : (model τ arg ops E u i).W e k) :
    recordOwner owner k = none ∨ recordOwner owner k = some (owner e.1) := by
  cases k with
  | inl => exact .inl rfl
  | inr f =>
    change f = e at wr
    subst f
    exact .inr rfl

variable [DecidableEq P] (owner : H → P) (q : List P) (pub : P → CutTime)

def serial :=
  q.flatMap fun p => (i.trace events (stamp τ s)).filter fun e => decide (owner e.1 = p)

def completed (cut : CutTime) := q.filter fun p => decide (pub p ≤ cut)

/-- Per-cut observations are the results of published owners. At
drain the two executions also have identical final registers. -/
structure Publishes : Prop where
  scheduled : ∀ h t, actual t (τ.schedule V).body (launch s arg h) = atTick τ s arg h t
  progress : ∀ cut st, ∃ out, Executes s arg ops E u lv sub sk (physical τ i cut) st out
  atomic : ∀ cut st out, Executes s arg ops E u lv sub sk (physical τ i cut) st out →
    ∃ ref, Executes s arg ops E u lv sub sk (serial τ i owner (completed q pub cut)) st ref ∧
      ∀ e : Event H, owner e.1 ∈ completed q pub cut → out (.inr e) = ref (.inr e)
  drained : ∀ st out, Executes s arg ops E u lv sub sk (i.trace events (stamp τ s)) st out →
    Executes s arg ops E u lv sub sk (serial τ i owner q) st out

/-- The only placement premises are the executable row check and
agreement on the publication time of calls grouped into one owner. -/
theorem publishes (ok : check s (rows τ) i.ids owner q = true)
    (native : ∀ h, s.live h = true → pub (owner h) = publish τ s h) :
    Publishes τ arg ops E u lv sub sk i owner q pub := by
  let m := model τ arg ops E u i
  have cov := cover τ arg ops E u i
  obtain ⟨nd,sat⟩ := (check_iff s (rows τ) i.ids (fun h => (i.full h).mp) owner q).mp ok
  have execute := executes_iff s arg ops E u lv sub sk
  refine ⟨scheduled τ s arg,fun cut => progress s arg ops E u lv sub sk (physical τ i cut),?_,?_⟩
  · intro cut st out ran
    obtain ⟨ref,serialRun,agree⟩ :=
      rows_publish_atomically_physical m CutTime.le_refl CutTime.le_trans
        cov (fun _ _ => Iff.rfl) nd sat pub native (recordOwner owner)
        (records τ arg ops E u i owner) cut st out ((execute _ _ _).mp ran)
    refine ⟨ref,(execute _ _ _).mpr ?_,fun e done => agree (.inr e) ⟨_,done,rfl⟩⟩
    exact (collapse (f := m.step) (method := fun p st => run m.step (m.physBlock owner p) st)
      (completed q pub cut) (m.physBlock owner) (fun _ _ _ => rfl) st).trans serialRun
  · intro st out ran
    let real := m.physRealization cov (fun _ _ => Iff.rfl) nd sat pub
      (recordOwner owner) (records τ arg ops E u i owner)
    exact (execute _ _ _).mpr (rows_final_state m cov nd sat real st out ((execute _ _ _).mp ran))

end Schedcheck.Multicycle.PairFootprints
