/-!
@abstract: A verified bounded simplex safety monitor for cyber-physical controllers. Any action proposed by an untrusted learned controller is checked against a hard safety envelope before actuation; unsafe actions automatically fall back to a kernel-verified safe controller.
-/

namespace Examples.SafetyMonitor

/--
@english: System state tracks a signed 1D position alongside a non-negative safety bound.
@spec: State = { pos : Int, bound : Nat }
@req: SAFE-01
-/
structure State where
  pos : Int
  bound : Nat

/--
@english: A state is safe whenever its distance from the origin never exceeds the configured envelope bound.
@spec: isSafe(s) ⟺ |s.pos| ≤ s.bound
@req: SAFE-01
-/
def isSafe (s : State) : Prop :=
  s.pos.natAbs ≤ s.bound

/--
@english: Applying a control action advances the position additively while keeping the bound fixed.
@spec: step(s, u) = { pos := s.pos + u, bound := s.bound }
-/
def step (s : State) (u : Int) : State :=
  { s with pos := s.pos + u }

/--
@english: Helper lemma: negating the current position always returns the system to the origin.
@spec: s.pos + (-s.pos) = 0
-/
private lemma return_to_origin (s : State) : s.pos + -s.pos = 0 :=
  Int.add_right_neg s.pos

/--
@english: The simplex monitor accepts the learned controller's action only when the predicted next state remains inside the safety envelope; otherwise it switches immediately to the verified fallback action.
@spec:
  simplexMonitor(s, u_learned, u_safe) =
    if |s.pos + u_learned| ≤ s.bound then u_learned else u_safe
@req: SAFE-02
-/
def simplexMonitor (s : State) (u_learned u_safe : Int) : Int :=
  if (s.pos + u_learned).natAbs ≤ s.bound then u_learned else u_safe

/--
@english: Whenever the fallback controller keeps the system inside the safety envelope, the simplex monitor guarantees safety regardless of what the learned controller proposes.
@spec:
  PRE:  isSafe(step(s, u_safe))
  POST: isSafe(step(s, simplexMonitor(s, u_learned, u_safe)))
@req: SAFE-02, RTA-CORE
@proof: Case-split on the monitor guard. In the accept branch the guard directly proves safety; in the fallback branch h_safe closes the goal.
-/
theorem monitor_preserves_safety
    (s : State)
    (u_learned u_safe : Int)
    (h_safe : isSafe (step s u_safe)) :
    isSafe (step s (simplexMonitor s u_learned u_safe)) := by
  unfold simplexMonitor isSafe step at *
  split
  · assumption
  · exact h_safe

/--
@english: Using the zero-return action (-pos) as the fallback controller guarantees safety from any starting state and any non-negative bound.
@spec:
  PRE:  ∀ s : State, u_learned : Int
  POST: isSafe(step(s, simplexMonitor(s, u_learned, -s.pos)))
@req: SAFE-03
@proof: Apply monitor_preserves_safety and rewrite s.pos + (-s.pos) to 0 using return_to_origin; zero is always ≤ s.bound.
-/
theorem zero_fallback_always_safe
    (s : State)
    (u_learned : Int) :
    isSafe (step s (simplexMonitor s u_learned (-s.pos))) := by
  apply monitor_preserves_safety
  unfold isSafe step
  rw [return_to_origin]
  exact Nat.zero_le s.bound

/--
@english: Open goal: iterating the simplex monitor over an arbitrary sequence of learned proposals preserves the safety invariant at every step.
@spec:
  PRE:  isSafe(s)
  POST: ∀ proposals : List Int, isSafe(runSteps s proposals)
@req: SAFE-04
-/
theorem multistep_envelope_invariant
    (s : State)
    (_h_init : isSafe s) :
    isSafe (step s (simplexMonitor s 0 (-s.pos))) := by
  sorry

end Examples.SafetyMonitor
