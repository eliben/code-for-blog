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

def evalLogged : Expr → LoggedOption Int
  | .num n => pure n
  | .add a b => do
    let x ← evalLogged a
    let y ← evalLogged b
    ⟨some (x + y), [s!"adding {x} and {y}"]⟩
  | .div a b => do
    let x ← evalLogged a
    let y ← evalLogged b
    match y with
    | 0 => ⟨none, [s!"dividing {x} by zero"]⟩
    | _ => ⟨some (x / y), [s!"dividing {x} by {y}"]⟩

#eval evalLogged (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))
#eval evalLogged (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))

-- Adding variables: a monad with state and failure.
inductive ExprV where
  | num : Int → ExprV
  | add : ExprV → ExprV → ExprV
  | div : ExprV → ExprV → ExprV
  | store : String → ExprV → ExprV
  | load : String → ExprV

abbrev Vars := List (String × Int)

-- The classical State monad represents a computation as σ → (α × σ): it takes
-- an initial state and returns a value and a final state. Here σ is Vars, and
-- Option adds failure: a failed computation (e.g. division by zero or looking
-- up a variable that doesn't exist) returns neither a value nor a state.
structure EvalM (α : Type) where
  run : Vars → Option (α × Vars)

instance : Monad EvalM where
  pure x := ⟨fun vars => some (x, vars)⟩
  bind action next := ⟨fun vars =>
    match action.run vars with
    | none => none
    | some (x, vars') => (next x).run vars'⟩

def evalState : ExprV → EvalM Int
  | .num n => pure n
  | .add a b => do
    let x ← evalState a
    let y ← evalState b
    pure (x + y)
  | .div a b => do
    let x ← evalState a
    let y ← evalState b
    ⟨fun vars => (safeDiv x y).map (fun value => (value, vars))⟩
  | .load name =>
    ⟨fun vars => do
      let value ← vars.lookup name
      pure (value, vars)⟩
  | .store name rhs => do
    let value ← evalState rhs
    ⟨fun vars =>
      let vars' := (name, value) :: vars.filter (fun p => p.1 != name)
      some (value, vars')⟩

#eval (evalState (.add (.num 4) (.div (.num 6) (.num 2)))).run []
#eval (evalState (.store "x" (.add (.load "x") (.num 3)))).run [("x", 4)]

-- (x := 12) + (x / 3): the right operand sees the left operand's assignment.
#eval (evalState
  (.add (.store "x" (.num 12))
        (.div (.load "x") (.num 3)))).run []

#eval (evalState (.load "missing")).run []
#eval (evalState (.div (.num 6) (.num 0))).run []

-- Tracing evaluation with IO: print each operation as it executes.
def evalIO : Expr → IO (Option Int)
  | .num n => pure (some n)
  | .add a b => do
    let some x ← evalIO a | return none
    let some y ← evalIO b | return none
    IO.println s!"adding {x} and {y}"
    pure (some (x + y))
  | .div a b => do
    let some x ← evalIO a | return none
    let some y ← evalIO b | return none
    IO.println s!"dividing {x} by {y}"
    pure (if y == 0 then none else some (x / y))

#eval evalIO (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 2)))

-- The failed division returns none and skips the outer addition.
#eval evalIO (Expr.add (Expr.num 4) (Expr.div (Expr.num 6) (Expr.num 0)))
