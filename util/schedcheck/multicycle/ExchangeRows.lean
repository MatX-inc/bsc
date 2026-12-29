import Contract_FIFO
import ExchangeService

/-! Tie the family to the generated public rows and the opaque caller. -/
namespace Schedcheck.Multicycle.Exchange
open Multicycle.Annotations
open Contract_FIFO

def groups (deqFirst : Bool) : List (List (Method × Nat)) :=
  if deqFirst then [[(.m_deq, 0)], [(.m_enq, 0)]] else [[(.m_enq, 0)], [(.m_deq, 0)]]

def Permitted (d : Nat) (deqFirst : Bool) : Prop :=
  let g := groups deqFirst
  Satisfies (NamedCalls.sample g (fun _ => false)) (contract d).rows
    (NamedCalls.owner g) (List.range g.length)

theorem rows_iff (d : Nat) (deqFirst : Bool) :
    Permitted d deqFirst ↔ orderOK d deqFirst = true := by
  unfold Permitted
  dsimp only
  rw [← checkOrder_exact]
  cases d with
  | zero => cases deqFirst <;> decide
  | succ n =>
    rw [show (contract (n + 1)).rows = (contract 1).rows by simp [contract],
        show orderOK (n + 1) deqFirst = orderOK 1 deqFirst by simp [orderOK]]
    cases deqFirst <;> decide

/-- The same positive order rows permit arbitrarily different service.
    After n idle clocks the faster slot grants while the slower one refuses. -/
theorem rows_do_not_determine_grants {α β ι : Type} (forward : ι → α → β)
    (back : ι → β → α) (x : α) (i : ι) {n m : Nat} (slower : n < m) :
    let offers := List.replicate n none ++ [some i]
    let replies := fun d => (trace (reference forward back d) (x, d) offers).1.map granted
    (contract (n + 1)).rows = (contract (m + 1)).rows ∧
      replies n = offers.map Option.isSome ∧ replies m ≠ offers.map Option.isSome := by
  refine ⟨by simp [contract], (first_offer forward back n x i n).2.mpr (Nat.le_refl n), ?_⟩
  exact fun h => (Nat.not_le.mpr slower) ((first_offer forward back m x i n).2.mp h)

theorem selected_rows {seedA : Bool} {r : Request} {p : Binding}
    (h : p ∈ solutions seedA r) :
    Permitted p.a p.abFirst ∧ Permitted p.b (!p.abFirst) := by
  simp only [solutions, List.mem_filter, Bool.and_eq_true, Binding.legal] at h
  rw [rows_iff, rows_iff]
  exact h.2.1.1.1

/-- The caller is oriented by the priming value. The transformation and
    return functions exchange roles when B carries the initial token. -/
theorem build {α β ι σ τ : Type} {seedA : Bool} {r : Request} {b : Binding}
    (h : b ∈ solutions seedA r)
    (forward : ι → α → β) (back : ι → β → α)
    {p : Provider α σ} {q : Provider β τ}
    {decode : σ → Contents α} {read : τ → Contents β}
    (hp : Conforms (b.age seedA) p decode) (hq : Conforms (b.age (!seedA)) q read)
    (x : α) :
    (Permitted b.a b.abFirst ∧ Permitted b.b (!b.abFirst)) ∧
    (∀ gap, r.ii = some gap → Supports (b.age seedA) gap) ∧
    ∀ offers : List (Option ι),
      let start := ((p.tick p.reset (some x) false).2, q.reset)
      let l := trace (linked p q forward back) start offers
      let a := trace (reference forward back (b.age seedA - 1)) (x, b.age seedA - 1) offers
      l.1 = a.1 ∧ Related decode read l.2 a.2 ∧
      Serial forward back (b.age seedA - 1) (x, b.age seedA - 1) offers l.1 a.2 ∧
      ∀ gap, r.ii = some gap → Spaced gap 0 offers →
        l.1.map granted = offers.map Option.isSome := by
  have meet := (solutions_iff seedA r b).mp h
  have pos := meet.2.1.1.2.1
  have zero := meet.2.1.1.2.2
  have hp' : Conforms (b.age seedA - 1 + 1) p decode := by
    rw [Nat.sub_add_cancel pos]
    exact hp
  rw [zero] at hq
  refine ⟨selected_rows h, meet.2.2, ?_⟩
  intro offers
  obtain ⟨eq, rel⟩ := specialize forward back hp' hq x offers
  refine ⟨eq, rel, ?_⟩
  rw [eq]
  refine ⟨serial forward back _ _ _, ?_⟩
  intro gap requested spaced
  have enough : Supports (b.age seedA - 1 + 1) gap := by
    rw [Nat.sub_add_cancel pos]
    exact meet.2.2 _ requested
  exact serves forward back enough x 0 offers spaced

end Schedcheck.Multicycle.Exchange
