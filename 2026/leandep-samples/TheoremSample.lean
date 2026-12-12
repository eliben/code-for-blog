theorem and_left (P Q : Prop) : (P ∧ Q) → P :=
  fun h => h.left

theorem and_left_explicit (P Q : Prop) : (P ∧ Q) → P :=
  fun (h : P ∧ Q) => h.left

theorem allLengths :
    ∀ n : Nat, Nonempty (Vector Nat n) :=
  fun n : Nat => Nonempty.intro (Vector.replicate n 0)
