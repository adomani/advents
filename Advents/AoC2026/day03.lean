import Advents.Utils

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

/-- `hashCols s` is the array of the indices of the `#` characters in `s`, in increasing order. -/
def hashCols (s : String) : Array Nat :=
  (Array.range s.length).filter (String.Pos.Raw.get s ⟨·⟩ == '#')

/--
`countSquares dat maxDr` counts the squares in `dat` whose four corners are `#`.

A square is found from a corner `a = (y, x)` and the next corner `b = (y + dr, x + dc)`,
with `dr ≥ 0`, `dc > 0` and `dr < maxDr`.
A quarter-turn clockwise, as the grid is drawn, gives the other two corners
`c = (y + dc, x - dr)` and `d = (y + dr + dc, x + dc - dr)`.

Each square is counted once.
Going around a square, its sides point in four directions, each a quarter-turn from the previous,
and exactly one of them has `dr ≥ 0` and `dc > 0`.
Of the two sides pointing in that direction, only one has the square on its clockwise side.

For an axis-parallel square, that direction is horizontal, so `maxDr = 1` counts exactly those.
-/
def countSquares (dat : Array String) (maxDr : Nat) : Nat := Id.run do
  let n := dat.size
  let isHash (r c : Nat) : Bool := String.Pos.Raw.get dat[r]! ⟨c⟩ == '#'
  let rows := dat.map hashCols
  let mut squares : Nat := 0
  for y in [:n] do
    for x in rows[y]! do
      -- `c` stays in the grid when `dr ≤ x`, `b` when `y + dr < n`
      for dr in [:min maxDr (min (x + 1) (n - y))] do
        for x' in rows[y + dr]! do
          if x' ≤ x then continue
          let dc := x' - x
          -- the columns increase, so once `d` is below the grid, it stays there
          if n ≤ y + dr + dc then break
          if isHash (y + dc) (x - dr) && isHash (y + dr + dc) (x' - dr) then
            squares := squares + 1
  squares

/--
`part1 dat` takes as input the input of the problem and returns the solution to part 1.
-/
def part1 (dat : Array String) : Nat := countSquares dat 1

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

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := countSquares dat dat.size

#assert part2 atest == 1
#assert part2 atest2 == 1
#assert part2 atest3 == 196
#assert part2 atest4 == 5

solve 2 2675

end AoC2026_Day03
