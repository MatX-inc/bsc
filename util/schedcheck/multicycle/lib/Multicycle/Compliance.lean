import Std

namespace Multicycle.Compliance

abbrev Step (I O S : Type) := I → S → O → S → Prop

inductive Run (step : Step I O S) : List I → S → List O → S → Prop where
  | nil : Run step [] s [] s
  | cons : step i s o u → Run step is u os v → Run step (i::is) s (o::os) v

def Simulates (R : S → A → Prop) (impl : Step I O S) (spec : Step I O A) : Prop :=
  ∀ i s o t a, R s a → impl i s o t → ∃ b, spec i a o b ∧ R t b

theorem simulation_run {R : S → A → Prop} {impl : Step I O S} {spec : Step I O A}
    (law : Simulates R impl spec) (h : Run impl ins s outs t) (rel : R s a) :
    ∃ b, Run spec ins a outs b ∧ R t b := by
  induction h generalizing a with
  | nil => exact ⟨_,.nil,rel⟩
  | cons st _ ih =>
    obtain ⟨b,hb,hrel⟩ := law _ _ _ _ _ rel st
    obtain ⟨v,hv,hr⟩ := ih hrel
    exact ⟨v,.cons hb hv,hr⟩

theorem trans {p : Step I O S} {q : Step I O A} {r : Step I O B}
    (pq : Simulates R p q) (qr : Simulates T q r) :
    Simulates (fun s b => ∃ a, R s a ∧ T a b) p r := by
  rintro i s o t b ⟨a,hs,ha⟩ h
  obtain ⟨nextA,hA,relatedA⟩ := pq _ _ _ _ _ hs h
  obtain ⟨nextB,hB,relatedB⟩ := qr _ _ _ _ _ ha hA
  exact ⟨nextB,hB,nextA,relatedA,relatedB⟩

def Wired (wire : I → IL → IR → OL → OR → O → Prop)
    (left : Step IL OL S) (right : Step IR OR T) : Step I O (S × T) :=
  fun i s o t => ∃ il ir ol or_, wire i il ir ol or_ o ∧
    left il s.1 ol t.1 ∧ right ir s.2 or_ t.2

theorem wired_composition {implL : Step IL OL SL} {specL : Step IL OL AL}
    {implR : Step IR OR SR} {specR : Step IR OR AR}
    (left : Simulates R implL specL) (right : Simulates T implR specR)
    (wire : I → IL → IR → OL → OR → O → Prop) :
    Simulates (fun s a => R s.1 a.1 ∧ T s.2 a.2)
      (Wired wire implL implR) (Wired wire specL specR) := by
  rintro i s o u a ⟨h₁,h₂⟩ ⟨il,ir,ol,or_,hw,hl,hr⟩
  obtain ⟨b,hb,rb⟩ := left _ _ _ _ _ h₁ hl
  obtain ⟨c,hc,rc⟩ := right _ _ _ _ _ h₂ hr
  exact ⟨(b,c),⟨il,ir,ol,or_,hw,hb,hc⟩,rb,rc⟩

/-- An independently established property of the external schedule transfers along compliance.
    In particular the property can existentially quantify a serial atomic history. -/
theorem trace_property_transfer {impl : Step I O S} {spec : Step I O A}
    (law : Simulates R impl spec) (init : R s a)
    (P : List I → List O → Prop)
    (external : ∀ ins outs b, Run spec ins a outs b → P ins outs)
    (history : Run impl ins s outs t) : P ins outs := by
  obtain ⟨b,run,_⟩ := simulation_run law history init
  exact external _ _ b run

end Multicycle.Compliance
