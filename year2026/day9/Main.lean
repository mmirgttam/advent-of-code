import Std.Data.HashMap

def input : String := include_str "input.txt"
def input_test : String := include_str "input_test.txt"

abbrev Point := Int × Int
abbrev Mainboard := Std.HashMap Point Char

def parse (s : String) : Mainboard :=
  s.lines.toStringList.mapIdx (λ row line =>
    line.toList.mapIdx λ col ch => ((row, col), ch))
  |>.flatten
  |> Std.HashMap.ofList

def cmp (a b : (Nat × Point)) : Ordering :=
  (compare a.1 b.1).then ((compare a.2.1 b.2.1).then (compare a.2.2 b.2.2))

structure State where
  mb : Mainboard
  tree : Std.TreeSet (Nat × Point) cmp
  prio : Std.HashMap Point Nat
  deriving Repr

def nesw := #v[(-1, 0), (0, 1), (1, 0), (0, -1)]
def wires := #v['|', '-', 'F', '7', 'L', 'J']
def nOpts := #v['.', '|', 'F', '7']
def eOpts := #v['.', '-', '7', 'J']
def sOpts := #v['.', '|', 'L', 'J']
def wOpts := #v['.', '-', 'F', 'L']

def closeable? (ch : Char) (opts : Vector Char 4) : Bool :=
  ch == '.' || ch ∉ opts

def findCands (mb : Mainboard) (p : Point) : List Char :=
  let nbrs := nesw.map λ dydx => mb[(p.1 + dydx.1, p.2 + dydx.2)]?.getD '#'
  let (n, e, s, w) := (nbrs[0], nbrs[1], nbrs[2], nbrs[3])
  ['|', '-', 'F', '7', 'L', 'J'].filter (λ cand =>
    match cand with
    | '|' => n ∈ nOpts && s ∈ sOpts && closeable? e eOpts && closeable? w wOpts
    | '-' => e ∈ eOpts && w ∈ wOpts && closeable? n nOpts && closeable? s sOpts
    | 'F' => e ∈ eOpts && s ∈ sOpts && closeable? n nOpts && closeable? w wOpts
    | '7' => s ∈ sOpts && w ∈ wOpts && closeable? n nOpts && closeable? e eOpts
    | 'L' => n ∈ nOpts && e ∈ eOpts && closeable? s sOpts && closeable? w wOpts
    | 'J' => n ∈ nOpts && w ∈ wOpts && closeable? e eOpts && closeable? s sOpts
    | _   => false
  )

def assign (st : State) (p : Point) : Option Char :=
  match findCands st.mb p with
  | cand :: [] => some cand
  | _ => none

def update (st : State) (x : Nat) (p : Point) (ch : Char) : State :=
  let mb := st.mb.insert p ch
  let prio := st.prio.erase p
  let tree := st.tree.erase (x, p)
  let nbrs := nesw.map λ dydx => (p.1 + dydx.1, p.2 + dydx.2)
  let (prio, tree) := nbrs.foldl (λ (m, t) q =>
    match m[q]? with
    | none => (m, t)
    | some y =>
      let numCands := (findCands mb q).length
      (m.insert q numCands, (t.erase (y, q)).insert ((numCands, q)))
  ) (prio, tree)
  { mb, tree, prio }

partial def solveNext (st : State) : Option State :=
  scan st.tree
where
  scan (todo : Std.TreeSet (Nat × Point) cmp) : Option State :=
    match todo.min? with
    | none => none
    | some (x, p) =>
      match assign st p with
      | none => scan (todo.erase (x, p))
      | some ch => some (update st x p ch)

partial def solve (st : State) : State :=
  match solveNext st with
  | none => st
  | some next => solve next

def score (mb : Mainboard) : Nat :=
  let factor := λ t y x => t * (1 + y + (1000 * x))
  mb.fold (λ acc (y, x) ch =>
    let y' := y.toNat
    let x' := x.toNat
    match ch with
    | '|' => acc + factor 2 y' x'
    | '-' => acc + factor 3 y' x'
    | 'F' => acc + factor 5 y' x'
    | '7' => acc + factor 7 y' x'
    | 'L' => acc + factor 11 y' x'
    | 'J' => acc + factor 13 y' x'
    | _ => acc)
    0

def part1 (mb : Mainboard) : Nat :=
  let prio := mb.filterMap λ p ch => if ch == '.' then some (findCands mb p).length else none
  let tree := Std.TreeSet.ofList (prio.toList.map λ (p, x) => (x, p)) cmp
  let ans := solve ⟨mb, tree, prio⟩
  score ans.mb

#guard part1 (parse input_test) == 290521
#guard part1 (parse input) == 8023509727
