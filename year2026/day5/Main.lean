import Std.Data.HashSet

abbrev Button := Nat → Nat
abbrev State := List Nat × Std.HashSet Nat

structure Microwave n where
  time : Nat
  buttons : Vector Button n

instance : Repr (Microwave n) where
  reprPrec m prec := reprPrec m.time prec

def oct (n : Nat) : Nat :=
  if n < 8 then n
  else 10 * oct (n / 8) + (n % 8)

def swap (n : Nat) (x : Nat) (y : Nat) : Nat :=
  if n < 10 then
    if n == x then y else n
  else
    let rem := n % 10
    10 * (swap (n / 10) x y) + (if rem == x then y else rem)

def microwave (t : Nat := 0) : Microwave 9 :=
  let buttons := #v[
    (· / 3),
    (· * 9),
    (swap · 1 9),
    (· * 6),
    (· / 10),
    oct,
    (· * 10 + 3),
    (swap · 0 9),
    (· * 10 + 6)
  ]
  ⟨t, buttons⟩

def push (m : Microwave n) : List (Microwave n) :=
  (m.buttons.map (λ f => { m with time := (f m.time) })).toList

def step (state : State) : State :=
  let (todo, seen) := state
  let cands := Std.HashSet.ofList ((todo.flatMap λ t => push (microwave t)).map (·.time))
  let small := cands.fold (λ acc x => if x < 10000 then acc.insert x else acc) ({} : Std.HashSet Nat)
  ((small.diff seen).toList, seen.union small)

def states := Std.Iter.repeat step ([0], {})

def score (state : Option State) : Nat :=
  match state with
  | none => 0
  | some (_, seen) => seen.toList.sum

def part1 := score (states.drop 3).first?
def part2 := score (states.dropWhile (λ st => !st.1.isEmpty)).first?

#guard part1 == 20946
#guard part2 == 38466243
