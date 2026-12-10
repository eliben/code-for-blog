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

-- Duplicate each element: each input cons produces two output cons cells.
def duplicate {α : Type} {n : Nat} (xs : Vect α n) : Vect α (2 * n) :=
  match xs with
  | .nil => .nil
  | .cons x rest => .cons x (.cons x (duplicate rest))

-- Concatenating vectors adds their lengths.
def append {α : Type} {m n : Nat} (xs : Vect α m) (ys : Vect α n) :
    Vect α (n + m) :=
  match xs with
  | .nil => ys
  | .cons x rest => .cons x (append rest ys)

-- Zero-based indexing requires a proof that i is less than the vector's length.
def getAt {α : Type} {n : Nat} (xs : Vect α n) (i : Nat) (h : i < n) : α :=
  match xs, i with
  | .nil, _ => nomatch h -- No natural number is less than 0.
  | .cons x _, 0 => x
  | .cons _ rest, i + 1 =>
      -- A proof of i + 1 < k + 1 gives i < k for the recursive call.
      getAt rest i (Nat.lt_of_succ_lt_succ h)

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

#eval (Vect.zipWith Prod.mk (Vect.replicate 4 10) (Vect.replicate 4 20)).toList
-- [(10, 20), (10, 20), (10, 20), (10, 20)]

#eval ys.duplicate.toList                          -- [10, 10, 20, 20, 30, 30]
#eval (Vect.replicate 0 10).duplicate.toList        -- []

-- Both inputs have length 6: duplicate doubles the length of ys.
#eval (Vect.zipWith Nat.add ys.duplicate (Vect.replicate 6 1)).toList
-- [11, 11, 21, 21, 31, 31]

-- decide proves these concrete bounds while Lean checks the calls.
#eval xs.getAt 0 (by decide)                       -- 1
#eval xs.getAt 2 (by decide)                       -- 3
#eval labels.getAt 1 (by decide)                   -- "b"

-- Uncomment to see a rejected call: decide cannot prove the false bound 3 < 3.
-- #eval xs.getAt 3 (by decide)

def main (args : List String) : IO Unit := do
  let n := args.head!.toNat!
  let a := Vect.replicate n 10
  let b := Vect.replicate n 20
  IO.println (repr ((Vect.zipWith Prod.mk a b).toList))
