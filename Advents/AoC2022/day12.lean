import Advents.Utils

namespace AoC2022_Day12

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day12" : FilePath).withExtension "input"

/-!
#  Question 1

The solution below does not check that the paths that it finds are the shortest.
It only verifies that there are paths with the given lengths.
The stopping points of the paths were found by hand, looking at the level sets of the input.
-/

/-- `test` is the test string for the problem. -/
def test := "Sabqponm
abcryxxl
accszExk
acctuvwj
abdefghi"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- `sign z` is the sign of the integer `z`: `-1`, `0` or `1`. -/
def sign (z : Int) : Int := if z < 0 then (-1) else min 1 z

/-- `sn z` applies the sign function to each one of the two coordinates of `z`. -/
def sn (z : pos) : pos := (sign z.1, sign z.2)

/--
The Type consisting of the 4 possible directions:
* `U` -- up;
* `D` -- down;
* `L` -- left;
* `R` -- right.
-/
inductive dirs | U | L | R | D deriving BEq, Inhabited

open dirs

/-- `mv x` is the unit vector corresponding to the direction `x`. -/
def mv : dirs → pos
  | U => ( 0,  1)
  | D => ( 0, -1)
  | L => (-1,  0)
  | R => ( 1,  0)

/-- `toDir v` converts the unit vector `v` to the corresponding direction. -/
def toDir : pos → dirs
  | ( 0,  1) => U
  | ( 0, -1) => D
  | (-1,  0) => L
  | ( 1,  0) => R
  | _        => unreachable!

/-- `toLet linp p` is the natural number encoding the character in position `p` of `linp`. -/
def toLet (linp : List (List Char)) (p : pos) : Nat :=
  linp[(p.1.natAbs)]![(p.2.natAbs)]!.toNat

/--
`mv? linp p x` is `true` if, from `p`, you can move in the direction `x` for the background
`linp`.
-/
def mv? (linp : List (List Char)) (p : pos) (x : dirs) : Bool :=
  toLet linp (p + mv x) ≤ toLet linp p + 1

/--
`MV? linp p x` is similar to `mv?` but stricter: it only allows you to move
"without backtracking", that is, the height of the target must be at least the height of `p`.
-/
def MV? (linp : List (List Char)) (p : pos) (x : dirs) : Bool :=
  mv? linp p x && toLet linp p ≤ toLet linp (p + mv x)

/--
`findPath linp s t` returns a path from `s` to `t` on the background `linp`, moving towards `t`
and never going down in height.
It first tries to move along the first coordinate and then along the second one.
If it gets stuck, then the path stops there.
-/
partial def findPath (linp : List (List Char)) : pos → pos → List pos
  | s, t => let dir := sn (t - s)
    match dir with
      | ( 0,  0) => [s]
      | ( 1,  0) => if MV? linp s R then [s] ++ findPath linp (s + mv R) t else []
      | (-1,  0) => if MV? linp s L then [s] ++ findPath linp (s + mv L) t else []
      | ( 0,  1) => if MV? linp s U then [s] ++ findPath linp (s + mv U) t else []
      | ( 0, -1) => if MV? linp s D then [s] ++ findPath linp (s + mv D) t else []
      | ( a,  b) =>
        if MV? linp s (toDir (a, 0)) then [s] ++ findPath linp (s + (a, 0)) t else
        if MV? linp s (toDir (0, b)) then [s] ++ findPath linp (s + (0, b)) t else []

/-- `totPath linp l` concatenates the paths found by `findPath` between consecutive entries
of `l`. -/
def totPath (linp : List (List Char)) : List pos → List pos
  | []       => []
  | [a]      => [a]
  | m::n::ms => findPath linp m n ++ totPath linp (n::ms)

/--
`obviousLength linp stops` returns the length of the path through all the positions in `stops`
found by `totPath`, plus `1`, for the step from the starting position to the first stop.
If the path contains a step that is not allowed, then it returns `0`.
-/
def obviousLength (linp : List (List Char)) (stops : List pos) : Nat := Id.run do
  let pt := (totPath linp stops).eraseDups
  let mut bls : List Bool := []
  for i in [0:pt.length-1] do
    bls := bls ++ [mv? linp pt[i]! (toDir (pt[i+1]!-pt[i]!))]
  if false ∈ bls then return 0 else
  return pt.length + 1

/-- `commonStoppingPts` are the stopping points of the paths of both parts. -/
def commonStoppingPts : List pos :=
  [ (26, 17), (24, 20), (15, 30), ( 1, 43), (20, 60), -- up to here from above
    (33, 36), (16, 32), ( 7, 47), (20, 57), (31, 48), (31, 47), -- decrease!
    (31, 42), (17, 35), (10, 47), (18, 55), (28, 39), (18, 38), -- `x`
    (13, 45), (19, 52), (25, 42), (21, 44), (20, 44) ]

/-- `part1Shortest` are the stopping points of the path for part 1. -/
def part1Shortest : List pos := [(20, 1)] ++ commonStoppingPts

/-- `part2Shortest` are the stopping points of the path for part 2. -/
def part2Shortest : List pos := [(26, 1)] ++ commonStoppingPts

/-- `commonStoppingPtsTest` are the stopping points of the paths of both parts for the test. -/
def commonStoppingPtsTest : List pos :=
  [(4, 2), (4, 7), (0, 7), (0, 3), (3, 3), (3, 6), (1, 6), (1, 4), (2, 4)]

/-- `part1ShortestTest` are the stopping points of the path for part 1 of the test. -/
def part1ShortestTest : List pos := [(1, 0), (1, 1), (2, 1), (2, 2)] ++ commonStoppingPtsTest

/-- `part2ShortestTest` are the stopping points of the path for part 2 of the test. -/
def part2ShortestTest : List pos := [(4, 1), (3, 1), (3, 2)] ++ commonStoppingPtsTest

#assert obviousLength (atest.toList.map String.toList) part1ShortestTest == 31

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := obviousLength (dat.toList.map String.toList) part1Shortest

solve 1 383

/-!
#  Question 2
-/

#assert obviousLength (atest.toList.map String.toList) part2ShortestTest == 29

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := obviousLength (dat.toList.map String.toList) part2Shortest

solve 2 377

end AoC2022_Day12
