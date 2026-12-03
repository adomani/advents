import Advents.Utils
open Std

namespace AoC2026_Day03

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day03" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "#...#
.....
.....
.....
#...#"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := (test.splitOn "\n").toArray

/-- `test1` is a `5 × 5` grid filled with `#`. -/
def test1 := "#####
#####
#####
#####
#####"

/-- `atest1` is the `test1` string, split into rows. -/
def atest1 := (test1.splitOn "\n").toArray

/-- `lineToHash s` is the set of the indices of the `#` characters in `s`. -/
def lineToHash (s : String) : HashSet Nat :=
  (Array.range s.length).foldl (init := ∅) fun tot n =>
    if String.Pos.Raw.get s ⟨n⟩ == '#' then tot.insert n else tot

/--
`part1 dat` takes as input the input of the problem and returns the solution to part 1.

Each square is counted once, since it is determined by its top row `l` and
by the columns `a < b` of its two top corners.
-/
def part1 (dat : Array String) : Nat := Id.run do
  let gr := sparseGrid dat (· == '#')
  let lines := dat.map lineToHash
  let mut squares : Nat := 0
  for l in [:lines.size] do
    let line := lines[l]!
    for a in line do
      for b in line do
        if b ≤ a then continue
        let dist := b - a
        let c : pos := (l + dist, a)
        let d : pos := (l + dist, b)
        if c ∈ gr && d ∈ gr then
          squares := squares + 1
  squares

#assert part1 atest == 1
#assert part1 atest1 == 30

solve 1 427

/-!
#  Question 2
-/

/-- `test2` contains a single square, which is tilted. -/
def test2 := ".#...
....#
.....
#....
...#."

/-- `atest2` is the `test2` string for the problem, split into rows. -/
def atest2 := (test2.splitOn "\n").toArray

/-- `test3` is a `7 × 7` grid filled with `#`. -/
def test3 := "#######
#######
#######
#######
#######
#######
#######"

/-- `atest3` is the `test3` string, split into rows. -/
def atest3 := (test3.splitOn "\n").toArray

/-- `test4` contains one axis-parallel square and four tilted ones. -/
def test4 := "#.###
.##.#
##.##
.#.#.
.##.#"

/-- `atest4` is the `test4` string, split into rows. -/
def atest4 := (test4.splitOn "\n").toArray

-- Part 1 only counts axis-parallel squares.
#assert part1 atest2 == 0
#assert part1 atest4 == 1

/--
`rot p` rotates `p` by a quarter-turn, clockwise as the grid is drawn (rows going down):
`(0, 1)` (`→`) becomes `(1, 0)` (`↓`).
-/
def rot (p : pos) : pos :=
  (p.2, -p.1)

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

Each square is counted once.
Going around a square, its sides point along `v`, `rot v`, `-v` and `-rot v`, and
exactly one of these directions has non-negative row change and positive column change.
Of the two sides pointing in that direction, only one has the square on its `rot` side.
-/
def part2 (dat : Array String) : Nat := Id.run do
  let gr := sparseGrid dat (· == '#')
  let mut squares : Nat := 0
  for a in gr do
    for b in gr do
      if b.1 < a.1 || b.2 ≤ a.2 then continue
      let r := rot (b - a)
      if a + r ∈ gr && b + r ∈ gr then
        squares := squares + 1
  squares

#assert part2 atest == 1
#assert part2 atest2 == 1
#assert part2 atest3 == 196
#assert part2 atest4 == 5

solve 2 2675

end AoC2026_Day03
