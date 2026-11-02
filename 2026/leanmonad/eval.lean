inductive Expr where
  | num : Int → Expr
  | add : Expr → Expr → Expr
  | div : Expr → Expr → Expr

def safeDiv (x y : Int) : Option Int :=
  if y == 0 then none else some (x / y)

#eval safeDiv 19 5
#eval safeDiv 19 0

def eval : Expr → Option Int
  | .num n => some n
  | .add a b =>
    match eval a with
    | none => none
    | some x =>
      match eval b with
      | none => none
      | some y => some (x + y)
  | .div a b =>
    match eval a with
    | none => none
    | some x =>
      match eval b with
      | none => none
      | some y => safeDiv x y

#eval eval (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval eval (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))
