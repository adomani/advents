import Advents.Utils

namespace AoC2026_Day02

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day02" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- {lean}`test` is the test string for the problem. -/
def test := "obbvb"

/-- The reference string, providing the order of the colours -/
def seq : String := "roygbv"

/--
Returns the number of steps that it takes to go from `a` to `b`,
looping cyclically *also in the case in which `a = b`*.
-/
def stepsTo (a b : Nat) : Nat :=
  if a < b then
    b - a
  else
    seq.length + b - a

/--
Replaces a string with the list of positions that its characters take in {lean}`seq`,
dropping characters that do not appear in {lean}`seq`.
-/
def convert (s : String) : List Nat :=
  s.chars.toList.filterMap seq.toList.idxOf?

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat :=
  let c := convert dat
  let (dist, _) := c.foldl (init := (0, 0)) fun (dist, prev) curr =>
    (dist + stepsTo prev curr, curr)
  dist

#assert part1 test == 16
#assert part1 "roygbv" == 11
#assert part1 "vbgyor" == 30
#assert part1 "vvvvvv" == 35

solve 1 3600 file

/-!
#  Question 2
-/

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

Every step costs `seq.length`, except that the losses at colour changes telescope to
`seq.length - m`, where `m` is the smallest colour other than `r`
(or `seq.length` if there is none).
-/
def part2 (dat : String) : Nat :=
  let c := convert dat
  seq.length * c.length + (c.filter (· != 0)).foldl min seq.length - seq.length

#assert part2 "rybryb" == 32
#assert part2 "vrvbvg" == 33
#assert part2 "groovyyoyo" == 55
#assert part2 "roygbvroygbvroygbv" == 103

solve 2 5911 file

end AoC2026_Day02
