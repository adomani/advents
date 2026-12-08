import Advents.Utils
open Std

namespace AoC2026_Day01

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day01" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
Tallies the number of times each value of `f` occurs in `dat`, discarding the `none` values.
* {lean}`tallyMap #["a", "2", "2", "7"] String.toNat? = {(2, 2), (7, 1)}`
* {lean}`tallyMap #[2, 2, 7] pure = {(2, 2), (7, 1)}`
-/
def tallyMap {α β} [BEq β] [Hashable β] (dat : Array α) (f : α → Option β) : HashMap β Nat :=
  dat.foldl (init := ∅) fun tot n =>
    if let some n := f n then
      tot.alter n (some <| ·.getD 0 + 1)
    else tot

#guard tallyMap #["a", "2", "2", "7"] String.toNat? == {(2, 2), (7, 1)}
#guard tallyMap #[2, 2, 7] pure == {(2, 2), (7, 1)}

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  let tallied := tallyMap dat String.toNat?
  let sorted := tallied.toArray.qsort (·.2 > ·.2)
  --dbg_trace "{sorted.size}\n{sorted.foldl (init := "") (· ++ s!"\n{·}")}"
  sorted[0]!.1 * sorted[1]!.1 * sorted[2]!.1

#assert part1 atest == 186276

solve 1 164978112

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  let tallied := tallyMap dat String.toNat?
  let sorted := tallied.toArray.qsort (·.2 < ·.2)
  sorted[0]!.1 * sorted[1]!.1 * sorted[2]!.1

#assert part2 atest == 193050

solve 2 115458408

end AoC2026_Day01
