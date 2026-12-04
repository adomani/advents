import Advents.Utils

namespace AoC2022_Day02

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day02" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "A Y
B X
C Z"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`toNat s` converts the letter `s` to a natural number.

Both `A, B, C` and `X, Y, Z` become `1, 2, 3`, respectively.
Every other string becomes `10`.
-/
def toNat : String → Nat
  | "A" => 1
  | "B" => 2
  | "C" => 3
  | "X" => 1
  | "Y" => 2
  | "Z" => 3
  | _   => 10

/--
`rpssum1 [a, b]` returns the score of a round of rock-paper-scissors in which the opponent
plays `a` and we play `b`, where `1, 2, 3` stand for rock, paper and scissors.

The score is `b`, plus `0, 3, 6` for a loss, a draw, a win, respectively.
-/
def rpssum1 : List Nat → Nat
  | [a, b] => b + 3 * ((b + 4 - a) % 3)
  | _      => panic! "there should be two entries"

#assert [[1, 2], [2, 1], [3, 3]].map rpssum1 == [8, 1, 6]

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  (dat.toList.map fun li => rpssum1 (li.splitOn.map toNat)).sum

#assert part1 atest == 15

solve 1 13924

/-!
#  Question 2
-/

/--
`rpssum2 [a, r]` returns the score of a round of rock-paper-scissors in which the opponent
plays `a` and the outcome of the round is `r`, where `1, 2, 3` stand for lose, draw, win.

It finds the move that we should play and then uses `rpssum1` to compute the score.
-/
def rpssum2 : List Nat → Nat
  | [a, 1] => rpssum1 [a, ((a + 1) % 3) + 1]
  | [a, 2] => rpssum1 [a, a]
  | [a, 3] => rpssum1 [a, a % 3 + 1]
  | _      => panic! "there should be two entries"

#assert [[1, 2], [2, 1], [3, 3]].map rpssum2 == [4, 1, 7]

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  (dat.toList.map fun li => rpssum2 (li.splitOn.map toNat)).sum

#assert part2 atest == 12

solve 2 13448

end AoC2022_Day02
