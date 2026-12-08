-- The length is part of the type: nil has length 0, and cons adds 1.
inductive Vect (α : Type) : Nat → Type where
  | nil : Vect α 0
  | cons : α → Vect α n → Vect α (n + 1)
  deriving Repr

-- Definitions up to `end Vect` get the Vect prefix (e.g. Vect.zipWith), while
-- we can use their short names inside the namespace. Placing functions here
-- also lets Lean resolve dot notation like sums.toList as Vect.toList sums.
namespace Vect

-- Create n copies of x; the result's length depends on the argument n.
def replicate {α : Type} (n : Nat) (x : α) : Vect α n :=
  match n with
  | 0 => .nil
  | n + 1 => .cons x (replicate n x)

-- Both inputs must have the same length n; the result also has length n.
def zipWith (f : α → β → γ) : Vect α n → Vect β n → Vect γ n
  | .nil, .nil => .nil
  | .cons x xs, .cons y ys => .cons (f x y) (zipWith f xs ys)

-- Lists make the evaluation output easier to read.
def toList : Vect α n → List α
  | .nil => []
  | .cons x xs => x :: toList xs

end Vect

def xs : Vect Nat 3 := .cons 1 (.cons 2 (.cons 3 .nil))
def ys : Vect Nat 3 := .cons 10 (.cons 20 (.cons 30 .nil))
def labels : Vect String 3 := .cons "a" (.cons "b" (.cons "c" .nil))

-- The annotation checks that zipWith preserves the length.
def sums : Vect Nat 3 := Vect.zipWith (· + ·) xs ys

#eval sums.toList                                  -- [11, 22, 33]
#eval (Vect.zipWith (· * ·) xs (Vect.replicate 3 10)).toList
-- [10, 20, 30]
#eval (Vect.zipWith Prod.mk xs labels).toList       -- [(1, "a"), (2, "b"), (3, "c")]
#eval (Vect.zipWith (fun n s => s ++ toString n) xs labels).toList
-- ["a1", "b2", "c3"]

#eval (Vect.zipWith Nat.add .nil .nil).toList       -- []
#eval (Vect.zipWith Nat.add (.cons 7 .nil) (.cons 8 .nil)).toList
-- [15]

-- Uncomment to see a type error: the second vector has length 1, not 3.
-- #check Vect.zipWith Nat.add xs (.cons 10 .nil)

def nums : Vect Nat 3 := .cons 0 (.cons 1 (.cons 3 .nil))
def fs3 : Vect String 3 := .cons "fee" (.cons "fi" (.cons "fo" .nil))

#eval (Vect.zipWith Prod.mk nums fs3).toList

def fs4 : Vect String 4 := .cons "fee" (.cons "fi" (.cons "fo" (.cons "fa" .nil)))

-- Uncomment to see a type error
--#eval (Vect.zipWith Prod.mk nums fs4).toList

def makePairs (n : Nat) : Vect (Nat × Nat) n :=
  let a := Vect.replicate n 10
  let b := Vect.replicate n 20
  Vect.zipWith Prod.mk a b

#eval (makePairs 4).toList
-- [(10, 20), (10, 20), (10, 20), (10, 20)]

def main (args : List String) : IO Unit := do
  let n := args.head!.toNat!
  IO.println (repr ((makePairs n).toList))
