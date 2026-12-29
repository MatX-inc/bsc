import SparsePhases

namespace Multicycle.SparseSchedule

/-- On this clock a compiled hierarchy honoring its Schedcheck contract has a
    grouped serial execution. The client supplies a verdict on the shipped rows.
    Wire driving, admission, initialization and the hardware step retain their
    own premises. The same grouping serves all compiler-skipped value choices. -/
theorem built_phase_serial {M A V : Type} [DecidableEq M] [DecidableEq V]
    {X : Modular.Iface} (child : Modular.ModuleU V X) (built : Modular.Built X child)
    (methods : List X.M) (complete : ∀ m, X.ann.alwaysEn m = true → m ∈ methods)
    (span : Nat) (body : M → List (TimedSite X.M A V span))
    (keys : List (M × Fin span)) (full : ∀ k, k ∈ keys)
    (rows : Rows (M × Fin span) A)
    (issued : rows = (((fromNative (V := V) X.ann methods).lift (phaseBody body)).export keys))
    (owners : List (List (Launch M A))) (clock : Nat)
    (checked : rows.check (owners.map (fun owner => owner.filterMap (presented span clock))) = true)
    (calls : List (List (X.M × V)))
    (placed : calls = owners.map (fun owner => owner.flatMap (actual clock body)))
    (state next : child.S) (wires : Modular.Wires X.M V) (outputs : Modular.Outs X.M V)
    (signals : child.Sig)
    (clean : child.clean state = state) (drive : Modular.Drives X.ann wires calls)
    (step : child.hw state wires outputs next signals) (ok : child.ok signals)
    (ready : ∀ c ∈ calls.flatten, X.ann.alwaysRdy c.1 = false → outputs.rdy c.1 = true) :
    ∃ run : List (List (X.M × V) ⊕ child.R), Modular.groups run = calls ∧
      ∀ omitted : child.U, ∃ final : child.S,
        Modular.Exec (child.at omitted) outputs state run final ∧ next = child.clean final ∧
          ∀ log, child.trc signals log = child.log final log := by
  rw [issued] at checked
  have legal : Modular.Legal X.ann calls := placed ▸
    (phased_native_exact X.ann methods complete span body keys full owners clock).mp checked
  exact built.realizes state calls wires outputs next signals clean legal drive step ok ready

end Multicycle.SparseSchedule

#audit_multicycle
