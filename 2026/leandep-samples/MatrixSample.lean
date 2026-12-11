import HexMatrix.Notation

open Hex

/-
Core definitions from hex-matrix (docstrings omitted):
https://github.com/leanprover/hex-matrix/blob/9ddb48e6f3749621903c6f47217293fd32770b94/HexMatrix/Basic.lean

In namespace Hex, Matrix stores all entries in a flat row-major Vector:

structure Matrix (R : Type u) (n m : Nat) where
  mk ::
  data : Vector R (n * m)
deriving DecidableEq, BEq

In namespace Hex.Matrix, multiplication shares the inner dimension m:

variable {R : Type u} {n m k : Nat}

@[expose]
noncomputable def mul [Mul R] [Add R] [OfNat R 0]
    (M : Matrix R n m) (N : Matrix R m k) : Matrix R n k :=
  ofFn fun i j => (row M i).dotProduct (col N j)

The library uses a proved-equivalent executable implementation for compiled
code, so this reference definition also supports #eval and executables.

The * operator uses this instance:

instance [Mul R] [Add R] [OfNat R 0] :
    HMul (Matrix R n m) (Matrix R m k) (Matrix R n k) where
  hMul := mul
-/

-- #m[...] separates entries with commas and rows with semicolons.
def a : Matrix Int 2 3 := #m[1, 2, 3; 4, 5, 6]
def b : Matrix Int 3 2 := #m[7, 8; 9, 10; 11, 12]

-- (2 × 3) * (3 × 2) produces a 2 × 2 matrix.
def product : Matrix Int 2 2 := a * b

#eval product
-- #m[ 58,  64;
--    139, 154]

-- Uncomment to see a type error: the inner dimensions 3 and 2 do not match.
-- #check a * a

def main : IO Unit :=
  IO.println (repr product)
