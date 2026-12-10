import Std.Data.HashMap

def input : String := include_str "input.txt"
def input_test : String := include_str "input_test.txt"

def parse? (s : String) : Option (String × Nat × Nat) := do
  let [one, two, three] := s.lines.toStringList | none
  let ["Seed", seed] := one.splitOn ": " | none
  let ["Password start", st] := two.splitOn ": " | none
  let ["Password length", n] := three.splitOn ": " | none
  let start ← st.toNat?
  let n ← n.toNat?
  some (seed, start - 1, n)

def parse (s : String) : String × Nat × Nat := (parse? s).get!

def step (st : Array Char × Nat) : Array Char × Nat :=
  let (pwd, n) := st
  (pwd ++ (pwd.extract n (n + (n + 1))).reverse, n + 1)

def part1 (s : String) : String :=
  let (seed, i, len) := parse s
  let ans := Std.Iter.repeat step ⟨seed.toList.toArray, 0⟩
    |>.dropWhile (λ (pwd, _) => pwd.size < (i + len))
    |>.first?
  match ans with
  | none => ""
  | some (pwd, _) => String.ofList (pwd.extract i (i + len)).toList

#guard part1 input_test == "dceacbed"
#guard part1 input == "jbcdhvdfvbcdfnjb"
