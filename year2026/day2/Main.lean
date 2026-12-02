import Std.Data.HashMap

def input : String := include_str "input.txt"

inductive Color where
  | r | o | y | g | b | v
  deriving Repr, DecidableEq

private def cardinality : Nat := Color.v.ctorIdx + 1

structure State where
  last : Color
  dist : Nat
  deriving Repr, DecidableEq

def parseColor (c : Char) : Option Color :=
  match c with
  | 'r' => some .r
  | 'o' => some .o
  | 'y' => some .y
  | 'g' => some .g
  | 'b' => some .b
  | 'v' => some .v
  | _ => none

def parse (s : String) : List Color :=
  s.toList.filterMap parseColor

example : parse "x" = [] := by native_decide
example : parse "roygbv" = [.r, .o, .y, .g, .b, .v] := by native_decide

def step (s : State) (curr : Color) : State :=
  let i1 := s.last.ctorIdx
  let i2 := curr.ctorIdx
  let gap := if i2 > i1 then i2 - i1 else (i2 + cardinality) - i1
  ⟨curr, s.dist + gap⟩

def part1 (colors : List Color) : Nat :=
  (List.foldl step ⟨.r, 0⟩ colors).dist

def main : IO Unit := do
  let colors := parse input
  IO.println (part1 colors)

#guard (part1 (parse "obbvb")) == 16
#guard (part1 (parse "roygbv")) = 11
#guard (part1 (parse "vbgyor")) = 30
#guard (part1 (parse "vvvvvv")) = 35
#guard (part1 (parse input)) = 3411
