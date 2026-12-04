import Advents.Utils

namespace AoC2022_Day09

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day09" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "R 4
U 4
L 3
D 1
R 4
D 1
L 5
R 2"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- `test2` is the larger test string for the second part of the problem. -/
def test2 := "R 5
U 8
L 8
D 3
R 17
D 10
L 25
U 20"

/-- `atest2` is the larger test string for the second part of the problem, split into rows. -/
def atest2 := test2.lines.toStringArray

/-- The sum of two lists is the entry-wise sum. -/
local instance {α} [Add α] : Add (List α) where
  add := List.zipWith (· + ·)

/-- The difference of two lists is the entry-wise difference. -/
local instance {α} [Sub α] : Sub (List α) where
  sub := List.zipWith (· - ·)

/-- `tr n` is the sign of the integer `n`: it is `-1`, `0` or `1`. -/
def tr (n : Int) : Int := if n < 0 then -1 else min n 1

/-- `step s` converts the direction `s` into the corresponding unit vector. -/
def step : String → List Int
  | "R" => [ 1,  0]
  | "L" => [-1,  0]
  | "U" => [ 0,  1]
  | "D" => [ 0, -1]
  | _   => []

/--
`tailApproach t h` returns the new position of a tail at `t` that follows a head at `h`:
the tail moves one step towards the head, unless they are already touching.
-/
def tailApproach (t h : List Int) : List Int :=
  let d   := h - t
  let trd := d.map tr
  if trd ≠ d then t + trd else t

/--
`firstTrace st ms` returns the positions that the head starting at `st` visits,
following the moves `ms`.
-/
def firstTrace : List Int → List String → List (List Int)
  | st, []    => [st]
  | st, m::ms => let st' := st + step m; st' :: firstTrace st' ms

/--
`follower st ms` returns the positions that a knot starting at `st` visits,
following the knot in front of it, whose positions are `ms`.
-/
def follower : List Int → List (List Int) → List (List Int)
  | st, []    => [st]
  | st, m::ms => let st' := tailApproach st m; [st'] ++ follower st' ms

/-- `bound` is the number of moves after which the computation of the paths is split in two. -/
def bound := 6000

/--
`traces dat` returns the paths of the first and of the last knot, after the head.
Each path is split into two lists: the moves up to `bound` and the remaining ones.
-/
def traces (dat : Array String) : (List (List Int) × List (List Int)) ×
    (List (List Int) × List (List Int)) :=
  let inp := dat.toList
  let moves :=(inp.map
  ( fun m => let pair := String.splitOn m " "; List.replicate pair[1]!.toNat! pair[0]!)).flatten

  let moves1 := moves.take bound
  let moves2 := moves.drop bound

  let pathH  := firstTrace [0,0] moves1; let fin0 := pathH.getLast!
  let pathF1 := follower [0,0] pathH;    let fin1 := pathF1.getLast!
  let pathF2 := follower [0,0] pathF1;   let fin2 := pathF2.getLast!
  let pathF3 := follower [0,0] pathF2;   let fin3 := pathF3.getLast!
  let pathF4 := follower [0,0] pathF3;   let fin4 := pathF4.getLast!
  let pathF5 := follower [0,0] pathF4;   let fin5 := pathF5.getLast!
  let pathF6 := follower [0,0] pathF5;   let fin6 := pathF6.getLast!
  let pathF7 := follower [0,0] pathF6;   let fin7 := pathF7.getLast!
  let pathF8 := follower [0,0] pathF7;   let fin8 := pathF8.getLast!
  let pathF9 := follower [0,0] pathF8;   let fin9 := pathF9.getLast!

  let spathH  := firstTrace fin0 moves2
  let spathF1 := follower fin1 spathH
  let spathF2 := follower fin2 spathF1
  let spathF3 := follower fin3 spathF2
  let spathF4 := follower fin4 spathF3
  let spathF5 := follower fin5 spathF4
  let spathF6 := follower fin6 spathF5
  let spathF7 := follower fin7 spathF6
  let spathF8 := follower fin8 spathF7
  let spathF9 := follower fin9 spathF8

  ((pathF1, spathF1), (pathF9, spathF9))

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  let ((pathF1, spathF1), _) := traces dat
  (pathF1.eraseDups ++ spathF1.eraseDups).eraseDups.length

#assert part1 atest == 13

solve 1 6026

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  let (_, (pathF9, spathF9)) := traces dat
  (pathF9.eraseDups ++ spathF9.eraseDups).eraseDups.length

#assert part2 atest == 1
#assert part2 atest2 == 36

solve 2 2273

end AoC2022_Day09
