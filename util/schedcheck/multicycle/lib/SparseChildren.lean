import SparseSchedule

namespace Multicycle.SparseSchedule

open PublicInteractions

/-- Each child has already translated its restrictions into this parent's
    public method and argument types. Required rows from every child survive. -/
def combine (children : List (Profile M A)) : Profile M A where
  one m := every children fun c => c.one m
  follow m n := every children fun c => c.follow m n
  group m n := every children fun c => c.group m n
  required := children.flatMap Profile.required

theorem combine_meaning (children : List (Profile M A)) :
    (combine children).table.meaning = jointly (children.map (fun p => p.table.meaning)) := by
  unfold Table.meaning Profile.table combine jointly
  congr 1
  · funext x
    exact propext (by simp [every_run])
  · funext x y
    exact propext (by simp [every_run])
  · funext x y
    exact propext (by simp [every_run])
  · funext hit
    apply propext
    simp only [List.mem_map,List.mem_flatMap]
    constructor
    · rintro ⟨q,⟨r,⟨p,hp,hr⟩,rfl⟩,rfl⟩
      exact ⟨_,⟨p,hp,rfl⟩,_,⟨r,hr,rfl⟩,rfl⟩
    · rintro ⟨_,⟨p,hp,rfl⟩,_,⟨r,hr,rfl⟩,rfl⟩
      exact ⟨_,⟨r,⟨p,hp,hr⟩,rfl⟩,rfl⟩

/-- One exported table decides the conjunction of any finite collection of
    opaque child tables translated to the parent boundary. -/
theorem siblings_exact [DecidableEq M] (children : List (Rows M A))
    (ms : List M) (full : ∀ m, m ∈ ms) (owners : List (List (M × A))) :
    ((combine (children.map Rows.profile)).export ms).check owners = true ↔
      ∀ child ∈ children, child.check owners = true := by
  rw [Rows.check,export_table _ _ full,Table.check_exact,combine_meaning,jointly_exact]
  simp [Rows.check,Table.check_exact]

namespace Example

/-- Both methods reach one shared child input bus. The first supplies x+1;
    the second supplies its argument unchanged. -/
private def bus : Modular.Ann Unit where
  prec _ _ := false
  sbr _ _ := false
  conf _ _ := false
  share _ := true
  hasEn _ := false
  alwaysEn _ := false
  alwaysRdy _ := true

private def busCalls : Bool → List (Site Unit Nat Nat)
  | false => [((),Nat.succ)]
  | true => [((),id)]

private def busRows := ((fromNative (V := Nat) bus [()]).lift busCalls).export [false,true]

theorem shared_bus_arguments (x y : Nat) :
    busRows.check [[(false,x)],[(true,y)]] = true ↔ x + 1 = y := by
  unfold busRows
  rw [export_lift_exact _ _ _ (by intro m; cases m <;> simp)]
  simp [expand,calls,busCalls,callAt,Table.check,checkPairs,Profile.table,fromNative,
    nativeFollow,bus,Guard.run,Nat.succ_eq_add_one]

/-- A child with no shared bus or ordering constraints contributes no sparse
    method rows even after its existing artifact is read back and re-exported. -/
private def unconstrained : Profile Bool Nat where
  one _ := .free
  follow _ _ := .free
  group _ _ := .free
  required := []

theorem independent_rows_disappear :
    let first := unconstrained.export [false,true]
    let second := (combine [first.profile,first.profile]).export [false,true]
    second.singles = [] ∧ second.ordered = [] ∧ second.grouped = [] ∧ second.required = [] := by
  exact ⟨rfl,rfl,rfl,rfl⟩

end Example

end Multicycle.SparseSchedule

#audit_multicycle
