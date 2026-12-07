import Std.Data.HashMap

def input : String := include_str "input.txt"
def input_test : String := include_str "input_test.txt"

inductive Instruction where
  | literal : String × Int × Int → Instruction
  | relative : String × String × Int × Int → Instruction
  | between : String × String × String → Instruction
  deriving Repr

def parseCoord (s : String) : Int × Int :=
  match (s.replace "+" "").splitOn "," with
  | [x, y] => (x.toInt?.getD 0, y.toInt?.getD 0)
  | _ => (0, 0)

def parseInstruction (s : String) : Option Instruction :=
  match s.splitOn " " with
  | [sym, "is", "at", loc] => some (.literal (sym, parseCoord loc))
  | [sym, "is", loc, "from", rel] => some (.relative (sym, rel, parseCoord loc))
  | [sym, "is", "between", a, "and", b] => some (.between (sym, a, b))
  | _ => none

def parse (s : String) : List Instruction :=
  (s.lines.filterMap λ ss => parseInstruction ss.toString).toList

structure State where
  q : Std.Queue Instruction
  m : Std.HashMap String (Int × Int)

def handleLiteral (st : State) (sym : String) (x y : Int) : State :=
  { st with m := st.m.insert sym (x, y) }

def handleRelative (st : State) (sym : String) (rel : String) (x y : Int) : State :=
  match st.m[rel]? with
  | some (rx, ry) =>
    { st with m := st.m.insert sym (rx + x, ry + y) }
  | _ =>
    { st with q := st.q.enqueue (.relative (sym, rel, x, y)) }

def mid (a b : Int) : Int :=
  let mn := min a b
  let mx := max a b
  mn + ((mx - mn) / 2)

def handleBetween (st : State) (sym : String) (a b : String) : State :=
  match st.m[a]?, st.m[b]? with
  | some (ax, ay), some (bx, _by) =>
    { st with m := st.m.insert sym (mid ax bx, mid ay _by) }
  | _, _ =>
    { st with q := st.q.enqueue (.between (sym, a, b)) }

def step (st : State) : State :=
  match st.q.dequeue? with
  | none => st
  | some (inst, rest) =>
      let st' := { st with q := rest }
      match inst with
      | .literal (sym, x, y) => handleLiteral st' sym x y
      | .relative (sym, rel, x, y) => handleRelative st' sym rel x y
      | .between (sym, a, b) => handleBetween st' sym a b

def part1 (instructions : List Instruction) : Int × Int :=
  let q := (∅ : Std.Queue Instruction).enqueueAll instructions
  let steps := Std.Iter.repeat step ⟨q, {}⟩
  |>.dropWhile (λ st => !st.m.contains "SHOVEL")
  |>.first?
  (steps.bind (λ st => st.m["SHOVEL"]?)).getD (0, 0)

#guard part1 (parse input_test) == (10185, 13797)
#guard part1 (parse input) == (13048, 18671)
