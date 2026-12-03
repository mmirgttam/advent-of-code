import Std.Data.HashSet

def input : String := include_str "input.txt"

abbrev Point := Nat × Nat

def parse (s : String) : List (List Char) :=
  s.lines.toStringList.map String.toList

def tree? (g : List (List Char)) (pos : Point) : Bool :=
  let (row, col) := pos
  match g[row]?.bind (·[col]?) with
  | some '#' => true
  | _        => false

def cartesian (xs : List α) (ys : List β) : List (α × β) :=
  xs.flatMap (λ x => ys.map (x, ·))

def square? (set : Std.HashSet Point) (p : Point) (dr dc : Nat) : Bool :=
  let (row, col) := p
  dr <= col &&
    set.contains (row + dr, col + dc) &&
    set.contains (row + dr + dc, col + dc - dr) &&
    set.contains (row + dc, col - dr)

def solve (offs : Nat → List Nat) (g : List (List Char)) : Nat :=
  let n := g.length
  let trees := (cartesian (List.range n) (List.range n)).filter (tree? g ·)
  let set := Std.HashSet.ofList trees
  (trees.map fun p =>
    let offsets := cartesian (offs p.2) (List.range' 1 (n - 1 - p.2))
    (offsets.filter fun (dr, dc) => square? set p dr dc).length).sum

def part1 : List (List Char) → Nat := solve (fun _ => [0])
def part2 : List (List Char) → Nat := solve (fun col => List.range (col + 1))

#guard (part1 (parse input)) == 343
#guard (part2 (parse input)) == 1413

#guard (part1 (parse "#...#\n.....\n.....\n.....\n#...#")) == 1
#guard (part1 (parse ".#..#\n.....\n.....\n.#..#\n.....")) == 1
#guard (part1 (parse ".....\n.....\n.##..\n.##..\n.....")) == 1
#guard (part1 (parse "#.###\n.##.#\n##.##\n.#.#.\n.##.#")) == 1
#guard (part1 (parse "#..#\n.##.\n.##.\n#..#")) == 2
#guard (part1 (parse "#...#\n.....\n..#.#\n.....\n#.#.#")) == 2
#guard (part1 (parse "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#")) == 2
#guard (part1 (parse ".##..\n.##.#\n.....\n#.##.\n..##.")) == 2
#guard (part1 (parse "#.#.#\n.....\n#.#.#\n.....\n#.#.#")) == 5
#guard (part1 (parse "#####\n#####\n#####\n#####\n#####")) == 30

#guard (part2 (parse "#...#\n.....\n.....\n.....\n#...#")) == 1
#guard (part2 (parse ".#...\n....#\n.....\n#....\n...#.")) == 1
#guard (part2 (parse "..#..\n.....\n#...#\n.....\n..#..")) == 1
#guard (part2 (parse "....#..\n.......\n#......\n.......\n......#\n.......\n..#....")) == 1
#guard (part2 (parse "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#")) == 6
#guard (part2 (parse "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..")) == 6
#guard (part2 (parse "#.###\n.##.#\n##.##\n.#.#.\n.##.#")) == 5

