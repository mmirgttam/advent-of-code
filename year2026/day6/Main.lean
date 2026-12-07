import Std.Data.HashMap
import Std.Data.HashSet

def input : String := include_str "input.txt"
def input_test : String := include_str "input_test.txt"

abbrev Point := Nat × Nat
abbrev Graph := Std.HashMap Nat (List Nat)

def parseLine (s : String) : Option (Nat × List Nat) := do
  let [src, dst] := s.splitOn "-" | none
  let p ← src.toNat?
  let qs ← (dst.splitOn ",").mapM String.toNat?
  some (p, qs)

def addEdges (g : Graph) (p : Nat) (qs : List Nat) : Graph :=
  let g' := g.alter p (λ old => some (old.getD [] ++ qs))
  qs.foldl (λ g'' q => g''.alter q (λ old => some (p :: old.getD []))) g'

def parse (s : String) : Graph :=
  s.lines
    |>.filterMap (λ line => parseLine line.toString)
    |>.fold (λ g (p, qs) => addEdges g p qs) {}

structure State where
  g : Graph
  todo : List (Nat × Nat)
  dists : Std.HashMap Nat Nat
  seen : Std.HashSet Nat
  deriving Repr

partial def _bfs (st : State) : State :=
  if st.todo.isEmpty then
    st
  else
    let todo' := List.foldl (λ acc (p, d) =>
      match st.g[p]? with
      | none => acc
      | some qs => qs.foldl (λ acc' q => if !st.seen.contains q then (q, d + 1) :: acc' else acc') acc
    ) [] st.todo
    let todo' := todo'.eraseDups
    _bfs { st with
          todo := todo'
          dists := st.dists.insertMany st.todo
          seen := st.seen.insertMany (st.todo.map Prod.fst) }

def bfs (g : Graph) (p : Nat) : State :=
  _bfs ⟨g, [(p, 0)], {}, {p}⟩

def gridify (g : Graph) : Std.HashMap Nat Point :=
  let corners := (g.filter λ _ qs => qs.length == 2).keys
  match corners.head? with
  | none => {}
  | some c1 =>
    let c1d := (bfs g c1).dists
    let corners2 := corners.filterMap (λ c => if c != c1 then (c1d[c]?).map (λ d => (c, d)) else none)
    match corners2.minOn? Prod.snd with
    | none => {}
    | some (c2, span) =>
      let c2d := (bfs g c2).dists
      let ranked := g.keys.filterMap λ p => do
        let d1 ← c1d[p]?
        let d2 ← c2d[p]?
        let row := (d1 + d2 - span) / 2
        (p, row, d1 - row)
      Std.HashMap.ofList ranked

def part1 (g : Graph) : Nat :=
  let mid := g.keys.length.sqrt / 2
  gridify g
  |>.filter (λ _ v => v == (mid, mid))
  |>.keys.head?.getD 0

def flipRows (m : Std.HashMap Nat Point) : Std.HashMap Nat Point :=
  let maxRow := m.fold (λ acc _ (row, _) => max acc row) 0
  m.map λ _ (row, col) => (maxRow - row, col)

def delta (p : Point) (q : Point) : Int × Int :=
  (Int.ofNat p.1 - Int.ofNat q.1, Int.ofNat p.2 - Int.ofNat q.2)

def part2 (g : Graph) : Int × Int :=
  let m := flipRows (gridify g)
  let (drow, dcol) := delta (47, 30) (m[1]?.getD (0, 0))
  let (row, col) := m[2026]?.getD (0, 0)
  (Int.ofNat row + drow, Int.ofNat col + dcol)

#guard part1 (parse input) == 1365
#guard part2 (parse input) == (35, 51)
