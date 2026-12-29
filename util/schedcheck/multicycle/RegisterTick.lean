import Modular

/-! A register used as a one-cycle delay. The data law follows from the
    grouped serial semantics. Hardware totality is a separate fact. -/
namespace Schedcheck.Multicycle.RegisterTick
open Modular

variable {V : Type} [Inhabited V]

def calls (x : V) : List (List (Reg.X.M × V)) :=
  [[(Reg.read, default), (Reg.write, x)]]

def wires (x : V) : Wires Reg.X.M V :=
  ⟨CRegM.isWr, fun m => if m.isWr then x else default⟩

theorem legal (x : V) : Legal Reg.X.ann (calls x) := by
  have pair : Reg.X.ann.Group (Reg.read, (default : V)) (Reg.write, x) :=
    ⟨⟨fun _ => rfl, rfl, rfl, fun h => nomatch h⟩, rfl, rfl⟩
  constructor
  · intro a b h
    have eq := h.eq_of_length rfl
    cases eq
    exact pair.1
  · intro g hg a b h
    obtain rfl := List.mem_singleton.mp hg
    have eq := h.eq_of_length rfl
    cases eq
    exact pair
  · intro m h
    contradiction

theorem drives (x : V) : Drives Reg.X.ann (wires x) (calls x) := by
  constructor
  · intro m en
    cases m with
    | rd => contradiction
    | wr i =>
      have : i = 0 := Subsingleton.elim _ _
      subst i
      exact ⟨fun _ => ⟨x, by simp [calls,Reg.write]⟩, fun _ => rfl⟩
  · intro m y hy
    cases m with
    | rd i =>
      have : i = 0 := Subsingleton.elim _ _
      subst i
      exact Option.some.inj hy
    | wr i =>
      have : i = 0 := Subsingleton.elim _ _
      subst i
      exact Option.some.inj hy

theorem ready (x : V) (o : Outs Reg.X.M V) :
    ∀ c ∈ (calls x).flatten, Reg.X.ann.alwaysRdy c.1 = false → o.rdy c.1 = true := by
  intro c _ h
  contradiction

omit [Inhabited V] in
theorem built : Built Reg.X (Reg (V := V)).toU :=
  .leaf _ reg_realizes (creg_causal 1)

theorem exists_step (s x : V) :
    ∃ o t g, (Reg (V := V)).hw s (wires x) o t g ∧ (Reg (V := V)).ok g := by
  obtain ⟨out, _, total⟩ := creg_causal (V := V) 1
  obtain ⟨t, g, h⟩ := total s (wires x) rfl
  exact ⟨_, t, g, h, trivial⟩

omit [Inhabited V] in
private theorem pair_exec {X : Iface} {m : Module V X} {o : Outs X.M V} {s t : m.S}
    {a b : X.M} {x y : V} (h : Exec m o s [.inl [(a,x), (b,y)]] t) :
    ∃ u, m.meth a x s (o.ret a) u ∧ m.meth b y u (o.ret b) t := by
  cases h with
  | grp one done =>
    cases done
    cases one with
    | cons first rest =>
      cases rest with
      | cons second done =>
        cases done
        exact ⟨_,first,second⟩

/-- A legal read and write use the old value and install the new one.
    Only the serial witness is used here, never the hardware equations. -/
theorem serial {x s t fin : V} {o : Outs Reg.X.M V} {τ : List (List (Reg.X.M × V) ⊕ Empty)}
    (hg : groups τ = calls x) (he : Exec Reg o s τ fin)
    (ht : t = (Reg (V := V)).clean fin) : o.ret Reg.read = s ∧ t = x := by
  cases τ with
  | nil => contradiction
  | cons a tail =>
    cases a with
    | inr r => exact r.elim
    | inl g =>
      obtain ⟨rfl, htail⟩ := List.cons.inj hg
      cases tail with
      | cons b rest => cases b with
        | inl => contradiction
        | inr r => exact r.elim
      | nil =>
        obtain ⟨_, rd, wr⟩ := pair_exec he
        exact ⟨rd.1, ht.trans wr⟩

end Schedcheck.Multicycle.RegisterTick
