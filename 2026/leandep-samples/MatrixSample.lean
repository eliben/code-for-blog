import HexMatrix.Notation
import HexRowReduce.Api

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
def a : Matrix Int 3 4 := #m[1, 2, 3, 4;
                           5, 6, 7, 8;
                           9, 10, 11, 12]
def b : Matrix Int 4 3 := #m[1, 0, 2;
                           0, 1, 3;
                           1, 1, 0;
                           2, 0, 1]

-- (3 × 4) * (4 × 3) produces a 3 × 3 matrix.
def product : Matrix Int 3 3 := a * b

#eval product
-- #m[12,  5, 12;
--    28, 13, 36;
--    44, 21, 60]

-- Transpose swaps the dimensions: 3 × 4 becomes 4 × 3.
#eval (a.transpose : Matrix Int 4 3)
-- #m[1, 5,  9;
--    2, 6, 10;
--    3, 7, 11;
--    4, 8, 12]

-- Addition and subtraction operate entry by entry on matrices of the same size.
#eval a + a
-- #m[ 2,  4,  6,  8;
--    10, 12, 14, 16;
--    18, 20, 22, 24]
#eval a - a
-- #m[0, 0, 0, 0;
--    0, 0, 0, 0;
--    0, 0, 0, 0]

-- A 3 × 4 matrix takes a length-4 column vector to a length-3 vector.
#eval (a * (#v[1, 0, 0, 1] : Vector Int 4) : Vector Int 3)
-- #v[5, 13, 21]

-- Right multiplication by the 4 × 4 identity leaves a unchanged.
#eval a * Matrix.identity (R := Int) 4 == a        -- true

-- Uncomment to see a type error: the inner dimensions 4 and 3 do not match.
-- #check a * a
-- Addition requires identical dimensions, not 3 × 4 and 4 × 3.
-- #check a + b

-- Nullspace computations need a field, so use rational entries.
-- The third row is the sum of the first two: rank 2, with 4 - 2 = 2 free columns.
def M : Matrix Rat 3 4 := #m[1, 0, 2, 0;
                           0, 1, 0, 3;
                           1, 1, 2, 3]

-- The result has type Vector (Vector Rat 4) (4 - Matrix.rowReduce_rank M).
def basis := Matrix.nullspace M

#check basis
#eval basis
-- #v[#v[-2, 0, 1, 0], #v[0, -3, 0, 1]]

-- Every basis vector is mapped to zero by M.
#eval basis.map (fun v => M * v)
-- #v[#v[0, 0, 0], #v[0, 0, 0]]

def main : IO Unit :=
  IO.println (repr product)
