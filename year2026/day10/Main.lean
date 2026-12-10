import Std.Data.HashMap
import Std.Data.HashSet

def input : String := include_str "input.txt"
def input_test : String := include_str "input_test.txt"

abbrev Point := Nat × Nat
abbrev Grid := Std.HashMap Point Char

def parseRegion (s : String) : Grid :=
  s.lines.toStringList.mapIdx (λ row line =>
    line.toList.mapIdx (λ col ch => ((row, col), ch)))
  |>.flatten
  |> Std.HashMap.ofList

def parse (s : String) : List Grid :=
  (s.splitOn "\n\n").map parseRegion

structure State where
  g : Grid
  dist : Nat
  todo : Std.HashSet Point
  seen : Std.HashSet Point

def nesw := [(-1, 0), (0, 1), (1, 0), (0, -1)]

def nbrs (g : Grid) (p : Point) : List Point :=
  nesw.filterMap λ (dy, dx) =>
    let q := (((p.1 : Int) + dy).toNat, ((p.2 : Int) + dx).toNat)
    if g.contains q && g[q]?.any (· != '#') then
      some q
    else none

def step (st : State) : State :=
  let todo := st.todo.toList.flatMap
    (λ p => (nbrs st.g p).eraseDups.filter (λ p => !st.seen.contains p))
  let seen := todo.foldl (λ seen p => seen.insert p) st.seen
  { st with dist := st.dist + 1, todo := Std.HashSet.ofList todo, seen := seen }

def goal (st : State) : Option Nat :=
  st.todo.toList.findSome? λ p =>
    match st.g[p]? with
    | some 'S' => st.dist
    | _ => none

def solveFrom (g : Grid) (p : Point) : Option Nat :=
  Std.Iter.repeat step ⟨g, 0, {p}, {p}⟩
    |>.dropWhile (λ st => !st.todo.isEmpty && (goal st).isNone)
    |>.first?
    |>.bind goal

def robots (g : Grid) : List Point :=
  (g.filter λ _ ch => ch == '@').keys

def part1 (grids : List Grid) : Nat :=
  grids.map (λ grid => (robots grid).map (λ p => (solveFrom grid p).get!))
  |>.map (·.sum)
  |>.foldl (· * ·) 1

#guard part1 (parse input_test) == 48384
#guard part1 (parse input) == 39267072000
