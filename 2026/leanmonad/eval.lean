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

def withSome (result : Option α) (onSuccess : α → Option β) : Option β :=
  match result with
  | none => none
  | some x => onSuccess x

-- Rewriting eval using withSome
def evalWithSome : Expr → Option Int
  | .num n => some n
  | .add a b =>
      withSome (evalWithSome a) (fun x =>
        withSome (evalWithSome b) (fun y =>
          some (x + y)))
  | .div a b =>
      withSome (evalWithSome a) (fun x =>
        withSome (evalWithSome b) (fun y =>
          safeDiv x y))

#eval evalWithSome (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalWithSome (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))

infixl:55 " >>? " => withSome

def evalOp : Expr → Option Int
  | .num n => some n
  | .add a b =>
    evalOp a >>? fun x =>
    evalOp b >>? fun y =>
    some (x + y)
  | .div a b =>
    evalOp a >>? fun x =>
    evalOp b >>? fun y =>
    safeDiv x y

#eval evalOp (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalOp (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))

def evalBind : Expr → Option Int
  | .num n => some n
  | .add a b =>
    evalBind a >>= fun x =>
    evalBind b >>= fun y =>
    some (x + y)
  | .div a b =>
    evalBind a >>= fun x =>
    evalBind b >>= fun y =>
    safeDiv x y

#eval evalBind (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalBind (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))

def evalDo : Expr → Option Int
  | .num n => some n
  | .add a b => do
    let x ← evalDo a
    let y ← evalDo b
    some (x + y)
  | .div a b => do
    let x ← evalDo a
    let y ← evalDo b
    safeDiv x y

#eval evalDo (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalDo (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))

-- eval generic on the monad, can work.
def evalM {m : Type → Type} [Monad m]
    (div : Int → Int → m Int) : Expr → m Int
  | .num n => pure n
  | .add a b =>
    do
      let x ← evalM div a
      let y ← evalM div b
      pure (x + y)
  | .div a b =>
    do
      let x ← evalM div a
      let y ← evalM div b
      div x y

#eval evalM safeDiv (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalM safeDiv (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))

def safeDivExc (x y : Int) : Except String Int :=
  if y == 0 then .error "division by zero" else .ok (x / y)

#eval evalM safeDivExc (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalM safeDivExc (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))

structure LoggedOption (α : Type) where
  value : Option α
  log : List String

instance : Monad LoggedOption where
  pure x := ⟨some x, []⟩
  bind v next :=
    match v.value with
    | none => ⟨none, v.log⟩
    | some x =>
      let nextResult := next x
      ⟨nextResult.value, v.log ++ nextResult.log⟩

def logResult (msg : String) (v : Option α) : LoggedOption α :=
  ⟨v, [msg]⟩

def evalLogged : Expr → LoggedOption Int
  | .num n => pure n
  | .add a b => do
    let x ← evalLogged a
    let y ← evalLogged b
    logResult s!"adding {x} and {y}" (some (x + y))
  | .div a b => do
    let x ← evalLogged a
    let y ← evalLogged b
    match y with
    | 0 => logResult s!"dividing {x} by zero" none
    | _ => logResult s!"dividing {x} by {y}" (some (x / y))

#eval evalLogged (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalLogged (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))
