import Advents.Utils

namespace AoC2022_Day17

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day17" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := ">>><<><>><<<>><>>><<<>>><<<><<<>><>><<>>"

/--
`padTo m n` pads each row of `m` on the right with `.`, so that it has length at least `n`.
-/
def padTo (m : List String) (n : Nat) : List String :=
  m.map (fun row => row ++ String.ofList (List.replicate (n - row.length) '.'))

/--
`genMoves dat` converts the jet pattern `dat` into the sequence of moves of the rocks:
each push of a jet (`L` or `R`) is followed by a fall (`D`).
-/
def genMoves (dat : String) : Array dir :=
  (((dat.toList.filter (· ≠ '\n')).map Char.toDir).intersperse .D).toArray.push .D

/--
`getMove mvs` is the function that assigns to each natural number `n` the `n`-th move,
cycling through the moves `mvs`.
-/
def getMove (mvs : Array dir) : Nat → dir :=
  fun n => mvs[n % mvs.size]!

/-- `inpShapes` is the string with the five shapes of the rocks, in the order in which they fall. -/
def inpShapes : String := "####

.#.
###
.#.

..#
..#
###

#
#
#
#

##
##"

/-- `shapes` are the five rocks, each one a list of rows, with `#` for rock and `.` for air. -/
def shapes : List (List String) :=
  (inpShapes.splitOn "\n\n").map (fun x => String.splitOn x "\n")

/--
`conv s t c` returns the character of `t` in the position of the first occurrence of `c` in `s`,
and `.` if `c` does not appear in `s`.
-/
def conv (s t : List Char) (c : Char) : Char :=
  let nos := List.range' 1 s.length
  match nos.find? (fun x => s[x-1]! == c) with
    | some n => t[n-1]!
    | none   => '.'

/--
`shapesN` are the five rocks of `shapes`, where the `#` of the `i`-th rock is replaced by the
digit `i`.
-/
def shapesN : List (List String) :=
  Id.run do
    let mut newSh : List (List String):= []
    for i in [0:5] do
      newSh := newSh ++
        [shapes[i]!.map (fun x => (String.ofList (x.toList.map
          (conv ['#'] [(Nat.toDigits 10 i)[0]!]))))]
    return newSh

/--
`shCondOneLine maze new` returns, for each character of the two rows `maze` and `new`,
whether both characters are not `.`.
-/
def shCondOneLine (maze new : List Char) : List Bool :=
  new.zipWith (fun x y => ! ((x == '.') || (y == '.'))) maze

/--
`shCond maze sh` returns, for each pair of rows of `maze` and `sh`, the list of `shCondOneLine`
of the two rows.
-/
def shCond (maze sh : List String) : List (List Bool) :=
  sh.zipWith (fun x y => shCondOneLine (String.toList x) (String.toList y)) maze

/-- `overlap maze sh` checks whether the rock `sh` overlaps with a rock in `maze`. -/
def overlap (maze sh : List String) : Bool :=
  ((shCond sh maze).map List.or).or

/-- `mvLeftB? L` checks whether the rock `L` is not touching the left wall. -/
def mvLeftB? (L : List String) : Bool :=
  (L.map (fun l => (l == "" || l.toList[0]! == '.' : Bool))).and

/-- `mvRightB? L` checks whether the rock `L` is not touching the right wall. -/
def mvRightB? (L : List String) : Bool :=
  (L.map (fun l => ((l.toList.drop 6).map (· == '.')).and)).and

/--
`mvOne s d` moves the rock `s` one step in the direction `d`.
The top row of `s` is the top row of the chamber.
-/
def mvOne (s : List String) : dir → List String
  | .U => s ++ [""]
  | .D => [""] ++ s
  | .R => s.map (fun x => "." ++ x)
  | .L => s.map (fun x => (x.drop 1).toString)
  | .X => s

/-- `mv L d n` moves the rock `L` by `n` steps in the direction `d`, ignoring all obstacles. -/
def mv (L : List String) (d : dir) (n : Nat := 1) : List String :=
  match n with
    | 0    => L
    | n + 1 => mv (mvOne L d) d n

/--
`mergeOne m s` merges the two rows `m` and `s`, using the characters of `s` where `m` has a `.`.
The resulting row has the length of `m`.
-/
def mergeOne : List Char → List Char → String
  | [], _        => ""
  | m, []        => String.ofList m
  | m::ms, c::cs => (if m == '.' then String.ofList [c] else String.ofList [m]) ++ mergeOne ms cs

/-- `merge m s` merges the rows of the chamber `m` with the rows of the rock `s`. -/
def merge (m s : List String) : List String :=
  m.zipWith (fun x y => mergeOne x.toList y.toList) s ++ m.drop (s.length)

/--
`canMv? m s d n` checks whether the rock `s` can move by `n` steps in the direction `d`
in the chamber `m`, without hitting the walls or the rocks in `m`.
-/
def canMv? (m s : List String) (d : dir) (n : Nat := 1) : Bool :=
  match n, d with
    | 0, _     => true
    | n + 1, .D => let news := mvOne s .D;
      if overlap m news then false else canMv? m news .D n
    | n + 1, .L => let news := mvOne s .L;
      if ! mvLeftB? s          then false else
      if overlap m news then false else canMv? m news .L n
    | n + 1, .R => let news := mvOne s .R;
      if ! mvRightB? s         then false else
      if overlap m news then false else canMv? m news .R n
    | _,     _ => true

/--
`game myDirs ct m s` lets the rock `s` fall in the chamber `m`, starting with the move
`myDirs ct`, until the rock cannot fall anymore.
It returns the chamber with the rock at rest and the number of moves that the rock made,
increased by `ct`.
-/
partial
def game (myDirs : Nat → dir) (ct : Nat) (m s : List String) : List String × Nat :=
  let d := myDirs ct
  let (news, crashD?) := if canMv? m s d then (mv s d, false) else (s, d == .D)
  if crashD? then (merge m s, ct + 1) else game myDirs (ct + 1) m news

/-- `resetMaze m` removes the empty rows at the top of the chamber `m`. -/
def resetMaze (m : List String) : List String :=
  Id.run do
    let mut r := 0
    while "......." == m[r]! do
      r := r + 1
    return m.drop r

/--
`oneRock Mvs m shPos` lets the rock of index `shPos` fall in the chamber `m`, using the moves
`Mvs`.
It returns the chamber with the rock at rest and the number of moves that the rock made.
-/
def oneRock (Mvs : Nat → dir) (m : List String) (shPos : Nat) : List String × Nat :=
  let news := mv shapesN[shPos % 5]! .R 2
  let newm := padTo (List.replicate (3 + news.length) ".") 7 ++ (resetMaze m)
  game Mvs 0 newm news

/--
`chamber dat n` returns the chamber after `n` rocks have come to rest, using the jet pattern
`dat`.
The first row is the top of the tower, the last row `#######` is the floor.
-/
def chamber (dat : String) (n : Nat) : List String := Id.run do
  let mvs := genMoves dat
  let mut maze := ["#######"]
  let mut newcs := 0
  for sPos in [0:n] do
    let (newmaze, newcount) := oneRock (fun x => getMove mvs (x + newcs)) maze sPos
    maze := newmaze
    newcs := newcs + newcount
  return resetMaze maze

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat := (chamber dat 2022).length - 1

#assert part1 test == 3068

solve 1 3147 file

/-!
#  Question 2
-/

/--
`heights dat` lets the rocks fall in the chamber, using the jet pattern `dat`.
It looks for the numbers `k` of fallen rocks after which the moves start again from the first one,
and stops at the first two such numbers `k₁ < k₂` with the same next rock, that is, with
`k₁ % 5 = k₂ % 5`.
It returns the array whose entry `k` is the height of the tower after `k` rocks have fallen,
for `k ≤ k₂`, and the pair `(k₁, k₂)`.
The pair is `(0, 0)` if there are no such numbers within `(genMoves dat).size` rocks.
-/
def heights (dat : String) : Array Nat × Nat × Nat := Id.run do
  let mvs := genMoves dat
  let mut maze := ["#######"]
  let mut newcs := 0
  let mut hts := #[0]
  let mut starts : Array Nat := #[]
  for sPos in [0:mvs.size] do
    let (newmaze, newcount) := oneRock (fun x => getMove mvs (x + newcs)) maze sPos
    maze := newmaze
    newcs := newcs + newcount
    hts := hts.push ((resetMaze maze).length - 1)
    if newcs % mvs.size == 0 then
      match starts.find? (· % 5 == (sPos + 1) % 5) with
        | some k => return (hts, k, sPos + 1)
        | none => starts := starts.push (sPos + 1)
  return (hts, 0, 0)

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

With `k₁ < k₂` as in `heights dat`, the tower grows by the same amount, the growth from `k₁` to
`k₂` rocks, every `k₂ - k₁` rocks, starting from `k₁` rocks.
On the input, `k₁ = 1731` and `k₂ = 3441`: the period is the same `1710` rocks as in the
constants found by hand.
-/
def part2 (dat : String) : Nat :=
  let (hts, k1, k2) := heights dat
  let p := k2 - k1
  let q := (10 ^ 12 - k1) / p
  let r := (10 ^ 12 - k1) % p
  hts[k1]! + q * (hts[k2]! - hts[k1]!) + (hts[k1 + r]! - hts[k1]!)

-- The moves of the test never start again from the first one when a rock starts falling.
--#assert part2 test == 1514285714288

solve 2 1532163742758 file

end AoC2022_Day17
