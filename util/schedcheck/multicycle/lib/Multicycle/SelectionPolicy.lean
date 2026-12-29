import Multicycle.ProtectedCut
import Multicycle.ProofAudit

/-! The policy sees its local selection. A fixed specialization is captured
in the legality relation before the existential choice of a policy. -/
namespace Multicycle.Selection
open ProtectedCut (Before before_cons before_nil)
variable {E C F D : Type}

theorem transitive {a b c : E} {xs : List E} (nd : xs.Nodup)
    (ab : Before a b xs) (bc : Before b c xs) : Before a c xs := by
  induction xs with
  | nil => exact (before_nil _ _ ab).elim
  | cons x xs ih =>
    obtain ⟨unused,unique⟩ := List.nodup_cons.mp nd
    rw [before_cons] at ab bc ⊢
    rcases bc with ⟨rfl,_⟩ | tail
    · exact (unused (ab.elim And.right fun h => (PrincipalSource.pair_members h).2)).elim
    · exact ab.elim (fun h => .inl ⟨h.1,(PrincipalSource.pair_members tail).2⟩)
        (fun h => .inr (ih unique h tail))

theorem visible_distinct (test : E → Bool) (xs : List E) (nd : xs.Nodup) :
    (xs.filter test).Nodup := nd.filter test

theorem twice (p q : E → Bool) (xs : List E) :
    (xs.filter q).filter p = xs.filter (fun x => p x && q x) := by
  simp [List.filter_filter]

def run (policy : C → F) (contexts : List C) := contexts.map policy

theorem prefix_causal (policy : C → F) (past future : List C) :
    (run policy (past ++ future)).take past.length = run policy past := by
  simp [run]

def Tracks (legal : C → F → Prop) : List C → List F → Prop
  | [], [] => True
  | c :: cs, f :: fs => legal c f ∧ Tracks legal cs fs
  | _, _ => False

theorem tracks_iff (legal : C → F → Prop) (policy : C → F) (cs : List C) :
    Tracks legal cs (run policy cs) ↔ ∀ c ∈ cs, legal c (policy c) := by
  induction cs with
  | nil => simp [Tracks,run]
  | cons c cs ih => simpa only [run,List.map_cons,Tracks,List.forall_mem_cons] using
      and_congr_right (a := legal c (policy c)) (fun _ => ih)

theorem choose_once [Inhabited F] (allowed : C → Prop) (legal : C → F → Prop) :
    (∀ c, allowed c → ∃ f, legal c f) ↔
    ∃ p : C → F, (∀ c, allowed c → legal c (p c)) ∧
      ∀ cs : List C, (∀ c ∈ cs, allowed c) → Tracks legal cs (run p cs) := by
  classical
  constructor
  · intro can
    have each : ∀ c, ∃ f, allowed c → legal c f := by
      intro c
      by_cases ok : allowed c
      · obtain ⟨f,h⟩ := can c ok
        exact ⟨f,fun _ => h⟩
      · exact ⟨default,fun h => (ok h).elim⟩
    exact ⟨fun c => (each c).choose,fun c => (each c).choose_spec,fun cs req =>
      (tracks_iff ..).mpr fun c m => (each c).choose_spec (req c m)⟩
  · rintro ⟨p,law,_⟩ c ok
    exact ⟨p c,law c ok⟩

theorem independent (left : C → E) (right : D → F) (cs : List (C × D)) :
    let paired := run (fun cd : C × D => (left cd.1,right cd.2)) cs
    paired.map Prod.fst = run left (cs.map Prod.fst) ∧
    paired.map Prod.snd = run right (cs.map Prod.snd) := by
  simp [run,List.map_map,Function.comp_def]

end Multicycle.Selection
#audit_multicycle
