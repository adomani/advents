import Advents.Utils

namespace AoC2022_Day01

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day01" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "1000
2000
3000

4000

5000
6000

7000
8000
9000

10000"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`topElts n l` returns the `n` largest elements of the list `l`, largest first.
If `l` has fewer than `n` elements, then it returns all of them.

The definition is recursive: the `n + 1` largest elements of `l` are the maximum `m` of `l`,
followed by the `n` largest elements of the list obtained from `l` by erasing one copy of `m`.
-/
def topElts : Nat → List Nat → List Nat
  | 0, _ => []
  | n + 1, l => match l.max? with
    | none => []
    | some m => m :: topElts n (l.erase m)

#assert topElts 3 [3, 1, 4, 1, 5, 9, 2, 6] == [9, 6, 5]
#assert topElts 3 [1, 1] == [1, 1]

/--
`totals dat` returns the totals of the groups of natural numbers in `dat`.

The groups are separated by empty lines, and the total of a group is the sum of its entries.
-/
def totals (dat : Array String) : List Nat :=
  (dat.toList.splitOn "").map fun g => (g.map String.toNat!).sum

#assert totals atest == [6000, 4000, 11000, 24000, 10000]

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := (topElts 1 (totals dat)).sum

#assert part1 atest == 24000

solve 1 66719

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := (topElts 3 (totals dat)).sum

#assert part2 atest == 45000

solve 2 198551

end AoC2022_Day01
