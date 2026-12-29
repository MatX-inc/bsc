import AccRows
import Contract_Pipe
import Contract_Scale

/-! Pipe.step invokes Acc.mac immediately and Scale.apply three ticks
later. Pipe.clear invokes just Acc.clear. Occurrence identities, owners
and ranks survive this expansion. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.PrincipalSource
namespace Schedcheck.Multicycle.PipeRows
open Contract_Pipe (Method)
open RowFootprintExamples

def accName : Method → Contract_Acc.Method
  | .m_step => .m_mac
  | .m_clear => .m_clear

def parentName : Contract_Acc.Method → Method
  | .m_mac => .m_step
  | .m_clear => .m_clear

def exportAcc (r : Interaction Contract_Acc.Method String) : Interaction Method String :=
  r.retime (r.lhs.map parentName) (r.rhs.map parentName) (0-0) id

def exportScale (r : Interaction Contract_Scale.Method String) : Interaction Method String :=
  r.retime (r.lhs.map fun _ => .m_step) (r.rhs.map fun _ => .m_step) (3-3) id

/-- The two +3 offsets cancel. The scaler contributes precisely the
first row, already present in the renamed accumulator contract. -/
theorem exported :
    Contract_Acc.contract.rows.map exportAcc = Contract_Pipe.contract.rows ∧
    Contract_Scale.contract.rows.map exportScale = Contract_Pipe.contract.rows.take 1 :=
  ⟨rfl,rfl⟩

variable {H P : Type} [DecidableEq H] (s : Sample H Method String)

def acc : Sample H Contract_Acc.Method String :=
  ⟨s.live, accName ∘ s.method, s.accept, s.observe⟩

def scale : Sample H Contract_Scale.Method String where
  live h := s.live h && decide (s.method h = .m_step)
  method _ := .m_apply
  accept h := ⟨(s.accept h).cycle + 3, (s.accept h).rank⟩
  observe := s.observe

private theorem renamed (m : Method) (xs : List Contract_Acc.Method) :
    m ∈ xs.map parentName ↔ accName m ∈ xs := by
  rw [List.mem_map]
  constructor
  · rintro ⟨x,h,rfl⟩
    cases x <;> exact h
  · intro h
    exact ⟨_,h,by cases m <;> rfl⟩

theorem acc_selected (a b : H) :
    selected (acc s) Contract_Acc.contract.rows a b =
      selected s Contract_Pipe.contract.rows a b := by
  rw [← exported.1, selected, selected, List.flatMap_map]
  congr 1
  funext r
  have hit : (exportAcc r).matches s a b = r.matches (acc s) a b :=
    retime_matches_iff s (acc s) r _ _ id 0 0 Iff.rfl rfl rfl
      (renamed _ _) (renamed _ _) (by simp [acc]) (by simp [acc]) rfl rfl (fun _ => rfl)
  simp only [hit]
  rfl

theorem scale_selected (a b : H) (k : Restriction)
    (use : k ∈ selected (scale s) Contract_Scale.contract.rows a b) :
    k ∈ selected s Contract_Pipe.contract.rows a b := by
  obtain ⟨r, mem, hit, take⟩ := (selected_iff ..).mp use
  have steps : s.method a = .m_step ∧ s.method b = .m_step := by
    simp only [Interaction.matches, scale, Bool.and_eq_true, decide_eq_true_eq] at hit
    grind
  have translated : (exportScale r).matches s a b = r.matches (scale s) a b := by
    have methods (l : List Contract_Scale.Method) (h : H) (step : s.method h = .m_step) :
        s.method h ∈ l.map (fun _ => Method.m_step) ↔ (scale s).method h ∈ l := by
      rw [List.mem_map]
      constructor
      · rintro ⟨m, h, _⟩
        cases m; exact h
      · exact fun hm => ⟨_, hm, step.symm⟩
    exact retime_matches_iff s (scale s) r _ _ id 3 3 Iff.rfl
      (by simp [scale, steps.1]) (by simp [scale, steps.2])
      (methods _ _ steps.1) (methods _ _ steps.2) (by simp [scale]) (by simp [scale])
      rfl rfl (fun _ => rfl)
  have found : exportScale r ∈ Contract_Pipe.contract.rows.take 1 :=
    exported.2 ▸ List.mem_map.mpr ⟨r,mem,rfl⟩
  exact (selected_iff ..).mpr ⟨_, List.mem_of_mem_take found, translated.trans hit, take⟩

private theorem satisfies_selected {M : Type} [DecidableEq M] (t : Sample H M String)
    (rs : List (Interaction M String)) (owner : H → P) (q : List P) :
    Satisfies t rs owner q ↔
      (∀ h, t.live h = true → owner h ∈ q) ∧
      ∀ a b k, k ∈ selected t rs a b → Holds (owner a) (owner b) q k := by
  constructor
  · rintro ⟨live,ok⟩
    refine ⟨live, fun a b k use => ?_⟩
    obtain ⟨r,mem,hit,take⟩ := (selected_iff ..).mp use
    exact ok a b r mem hit k take
  · rintro ⟨live,ok⟩
    exact ⟨live, fun a b r mem hit k take => ok a b k ((selected_iff ..).mpr ⟨r,mem,hit,take⟩)⟩

/-- Exact contract expansion for all groupings, including simultaneous
and out-of-order proposals. No footprint evidence is needed here. -/
theorem children_iff (owner : H → P) (q : List P) :
    Satisfies s Contract_Pipe.contract.rows owner q ↔
      Satisfies (acc s) Contract_Acc.contract.rows owner q ∧
      Satisfies (scale s) Contract_Scale.contract.rows owner q := by
  simp only [satisfies_selected, acc_selected]
  constructor
  · rintro ⟨live,ok⟩
    exact ⟨⟨live,ok⟩,fun h active => live h (Bool.and_eq_true_iff.mp active).1,
      fun a b k use => ok a b k (scale_selected s a b k use)⟩
  · exact And.left

private theorem transport {M : Type} [DecidableEq M] (t : Sample H M String)
    (rs : List (Interaction M String))
    (incl : ∀ a b k, k ∈ selected t rs a b → k ∈ selected s Contract_Pipe.contract.rows a b)
    {a b : H} (ne : a ≠ b) (p : Position) :
    ImpliesForbid t rs a b p → ImpliesForbid s Contract_Pipe.contract.rows a b p :=
  impliesForbid_transport s _ t rs id
    (fun x y edge _ => .one (edge.imp (incl x y _) (incl y x _)))
    (fun x y => incl x y _) ne

theorem acc_transport {a b : H} (ne : a ≠ b) (p : Position) :
    ImpliesForbid (acc s) Contract_Acc.contract.rows a b p →
      ImpliesForbid s Contract_Pipe.contract.rows a b p :=
  transport s (acc s) _ (fun x y _ => by rw [acc_selected]; exact id) ne p

theorem scale_transport {a b : H} (ne : a ≠ b) (p : Position) :
    ImpliesForbid (scale s) Contract_Scale.contract.rows a b p →
      ImpliesForbid s Contract_Pipe.contract.rows a b p :=
  transport s (scale s) _ (scale_selected s) ne p

def publish := callPublishTime Contract_Pipe.contract s (fun _ => 1)

/-- A permissible forward pair cannot publish out of order. The
boundary case is step at 0 followed by clear at 5, with equal cuts. -/
theorem visible {a b : H} (la : s.live a = true) (lb : s.live b = true) (ne : a ≠ b) :
    ImpliesForbid s Contract_Pipe.contract.rows a b .forward ∨ publish s a ≤ publish s b := by
  by_cases bad : Forbids s Contract_Pipe.contract.rows a b .forward
  · exact .inl (forbids_implies _ _ bad)
  right
  have ok : AccRows.permits true (MethodRows.key (acc s) a b) .forward := by
    apply Classical.byContradiction
    intro fail
    have ban := (AccRows.bans true (s := acc s) la lb ne .forward).mpr fail
    change Forbids _ Contract_Acc.contract.rows _ _ _ at ban
    simp only [Forbids, pairMask, acc_selected] at ban
    exact bad ban
  have back := AccRows.back_order (x := (acc s).method a) (y := (acc s).method b)
    (a := (s.accept a).cycle) (b := (s.accept b).cycle) (p := .forward) true ok
  have le (x y : Int) : (⟨x,1⟩ : CutTime) ≤ ⟨y,1⟩ ↔ x ≤ y := by
    change (x < y ∨ (x = y ∧ (1 : Int) ≤ 1)) ↔ _
    omega
  cases ma : s.method a <;> cases mb : s.method b <;>
    simp [acc, accName, ma, mb, Contract_Acc.clock,
      publish, callPublishTime, Contract_Pipe.contract, Contract_Pipe.clock, le] at back ⊢ <;> omega

end Schedcheck.Multicycle.PipeRows
