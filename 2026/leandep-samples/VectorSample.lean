-- Lean's built-in Vector tracks its length in the type.
-- #v[...] constructs a vector literal.
def xs : Vector Nat 3 := #v[1, 2, 3]
def ys : Vector Nat 3 := #v[10, 20, 30]

-- zipWith requires equal input lengths and preserves that length.
def pairs : Vector (Nat × Nat) 3 := Vector.zipWith Prod.mk xs ys

#eval pairs
-- #v[(1, 10), (2, 20), (3, 30)]
#eval Vector.zipWith Prod.mk xs ys
-- #v[10, 40, 90]
#eval Vector.zipWith Prod.mk xs #v["a", "b", "c"]
-- #v[(1, "a"), (2, "b"), (3, "c")]

-- Uncomment to see a type error: the second vector has length 2, not 3.
-- #check Vector.zipWith Nat.add xs #v[10, 20]

def main : IO Unit :=
  IO.println (repr pairs)
