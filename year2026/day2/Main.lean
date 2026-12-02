import Std.Data.HashMap

def input : String := include_str "input.txt"

inductive Color where
  | r | o | y | g | b | v
  deriving Repr, DecidableEq, Hashable

private def cardinality : Nat := Color.v.ctorIdx + 1

abbrev Histogram := Std.HashMap Color Nat

def histogram (colors : List Color) : Histogram :=
  colors.foldl (λ m c => m.alter c (λ o => some (o.getD 0 + 1))) {}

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

def gap (prev next : Color) : Nat :=
  let i1 := prev.ctorIdx
  let i2 := next.ctorIdx
  if i2 > i1 then i2 - i1 else (i2 + cardinality) - i1

def part1 (colors : List Color) : Nat :=
  let step := λ x (prev, next) => x + (gap prev next)
  List.foldl step 0 ((.r :: colors).zip colors)

def select (state : Histogram × Color) : Histogram × Color :=
  let (h, prev) := state
  let candidates := h.toList.filter (·.2 > 0)
  match candidates.maxOn? (λ (k, _) => gap prev k) with
  | some (k, v) => (h.insert k (v - 1), k)
  | none => (h, prev)

def part2 (colors : List Color) : Nat :=
  Std.Iter.repeat select (histogram colors, .r)
    |>.drop 1
    |>.take colors.length
    |>.map (·.2)
    |>.toList
    |> part1

example : parse "x" = [] := by native_decide
example : parse "roygbv" = [.r, .o, .y, .g, .b, .v] := by native_decide

#guard (part1 (parse "obbvb")) == 16
#guard (part1 (parse "roygbv")) = 11
#guard (part1 (parse "vbgyor")) = 30
#guard (part1 (parse "vvvvvv")) = 35
#guard (part1 (parse input)) = 3411

#guard (part2 (parse "rybryb")) == 32
#guard (part2 (parse "vrvbvg")) == 33
#guard (part2 (parse "groovyyoyo")) == 55
#guard (part2 (parse "roygbvroygbvroygbv")) == 103
#guard (part2 (parse input)) = 5623
