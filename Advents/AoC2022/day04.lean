import Advents.Utils

namespace AoC2022_Day04

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day04" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "2-4,6-8
2-3,4-5
5-7,7-9
2-8,3-7
6-6,4-6
2-6,4-8"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`parse dat` converts each line `a-b,c-d` of `dat` into the list `[a, b, c, d]` of natural numbers.
-/
def parse (dat : Array String) : List (List Nat) :=
  ((dat.toList.map fun li => (li.splitOn "-").map
    fun se => se.splitOn ",").map List.flatten).map fun x => x.map String.toNat!

#assert parse #["2-4,6-8"] == [[2, 4, 6, 8]]

/--
`contained I` takes as input a list `I = [a, b, c, d]` of natural numbers.
It returns whether one of the two intervals `[a, b]` and `[c, d]` contains the other.
-/
def contained (I : List Nat) : Bool :=
  (I[0]! ≤ I[2]! && I[3]! ≤ I[1]!) || (I[2]! ≤ I[0]! && I[1]! ≤ I[3]!)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := (((parse dat).map contained).filter id).length

#assert part1 atest == 2

solve 1 509

/-!
#  Question 2
-/

/--
`overlap I` takes as input a list `I = [a, b, c, d]` of natural numbers.
It returns whether the two intervals `[a, b]` and `[c, d]` overlap,
assuming that `a ≤ b` and `c ≤ d`.
-/
def overlap (I : List Nat) : Bool :=
  I[2]! ≤ I[1]! && I[0]! ≤ I[3]!

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := (((parse dat).map overlap).filter id).length

#assert part2 atest == 4

solve 2 870

end AoC2022_Day04
