import Std.Data.HashSet

def input : String := include_str "input.txt"
def input_test : String := include_str "input_test.txt"

abbrev Operation := Int → Int
abbrev Predicate := Int → Bool

def add (f : Predicate) (x : Int) (acc : Int) : Int :=
  if f acc then acc + x else acc

def sub (f : Predicate) (x : Int) (acc : Int) : Int :=
  if f acc then x - acc else acc

def lt (y : Int) : Predicate := λ n => n < y
def gt (y : Int) : Predicate := λ n => n > y
def t : Predicate := λ _ => true

def parseOne (s : String) : Option Operation :=
  match s.splitOn " " with
  | [_, _, "acc", "+", x, "if", "acc", "<", y] => add (lt y.toInt!) x.toInt!
  | [_, _, "acc", "+", x, "if", "acc", ">", y] => add (gt y.toInt!) x.toInt!
  | [_, _, x, "-", "acc", "if", "acc", "<", y] => sub (lt y.toInt!) x.toInt!
  | [_, _, x, "-", "acc", "if", "acc", ">", y] => sub (gt y.toInt!) x.toInt!
  | [_, _, "acc", "+", x] => add t x.toInt!
  | [_, _, x, "-", "acc"] => sub t x.toInt!
  | _ => none

def parse (s : String) : List Operation :=
  s.lines.toStringList.filterMap parseOne

def part1 (ops : List Operation) (n : Int) : Int :=
  ops.foldl (λ acc f => f acc) n

#guard part1 (parse input_test) 2026 == 3545
#guard part1 (parse input) 2026 == 72868401
