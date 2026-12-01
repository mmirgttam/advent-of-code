import Std.Data.HashMap

def input : String := include_str "input.txt"
def input_test : String := include_str "input_test.txt"

abbrev HistMap := Std.HashMap Nat Nat
abbrev HistList := List (Nat × Nat)

def histogram (xs : List Nat) : HistMap :=
  xs.foldl (fun m x => m.alter x (fun o => some (o.getD 0 + 1))) {}

def parse (s : String) : HistList :=
  let xs := s.lines.toList.map (fun x => x.trimAscii.toNat!)
  (histogram xs).toList.mergeSort (·.2 < ·.2)

def solve (f : HistList → HistList) (xs : HistList) : Nat :=
  List.foldl (fun prod kv => prod * kv.1) 1 (f xs)

def part1 (xs : HistList) : Nat :=
  solve (fun xs' => xs'.drop (xs'.length - 3)) xs

def part2 (xs : HistList) : Nat :=
  solve (fun xs' => xs'.take 3) xs

def main : IO Unit := do
  let xs := parse input
  IO.println (part1 xs)
  IO.println (part2 xs)

#guard (part1 (parse input_test)) == 186276
#guard (part2 (parse input_test)) == 193050
#guard (part1 (parse input)) == 147517440
#guard (part2 (parse input)) == 333520242
