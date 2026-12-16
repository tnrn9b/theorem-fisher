/-!
Offline Proof Forensics showcase: compares a clean 0-sorry theorem against
three classic formal-verification failure modes:
1. A hidden transitive `sorry` in a helper lemma.
2. A custom unproved `axiom` in the trust cone.
3. A thin-alias definition (`def FastSpec := TrivialSpec`) that trivially closes a claim.
-/

namespace Examples.ProofForensics

/-- Clean helper definition used by the verified bound. -/
def addSlack (x slack : Nat) : Nat :=
  x + slack

/-- Clean helper lemma with zero sorries and zero custom axioms. -/
lemma addSlack_mono {a b s : Nat} (h : a ≤ b) :
    addSlack a s ≤ addSlack b s :=
  Nat.add_le_add_right h s

/-- Clean theorem: trust cone contains only kernel-checked declarations. -/
theorem clean_envelope_bound {a b s cap : Nat}
    (h1 : a ≤ b)
    (h2 : addSlack b s ≤ cap) :
    addSlack a s ≤ cap :=
  Nat.le_trans (addSlack_mono h1) h2

/-- Hidden sorry in an internal helper lemma. -/
private lemma unproved_bridge (n : Nat) : n + 1 ≤ n := by
  sorry

/-- Main theorem looks complete locally, but transitively depends on `unproved_bridge`. -/
theorem hidden_sorry_claim (n : Nat) : n + 1 ≤ n :=
  unproved_bridge n

/-- Custom unproven axiom injected into the module. -/
axiom oracle_shortcut (P : Prop) : P

/-- Claim backed by the custom axiom above (flagged in its trust cone). -/
theorem axiom_backed_claim : 2 + 2 = 5 :=
  oracle_shortcut (2 + 2 = 5)

/-- Trivial specification predicate. -/
def TrivialSpec (_n : Nat) : Prop := True

/-- Thin-alias sleight of hand: aliases `TrivialSpec` under an impressive name. -/
def VerifiedCryptoSpec := TrivialSpec

/-- Proves the aliased spec trivially; forensics flags `alias_def` in its statement cone. -/
theorem suspicious_alias_claim (n : Nat) : VerifiedCryptoSpec n :=
  trivial

end Examples.ProofForensics
