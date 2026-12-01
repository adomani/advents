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
def atest := (test.splitOn "\n").toArray

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  let tallied : HashMap Nat Nat:= dat.foldl (init := ∅) fun tot n =>
    if let some n := n.toNat? then
      tot.alter n (some <| ·.getD 0 + 1)
    else tot
  let sorted := tallied.toArray.qsort (·.2 > ·.2)
  dbg_trace s!"{sorted[0]!} * {sorted[1]!} * {sorted[2]!}"
  sorted[0]!.1 * sorted[1]!.1 * sorted[2]!.1
--def part1 (dat : String) : Nat := sorry

run_cmd
  let dat := atest
  dbg_trace part1 dat

#assert part1 atest == 186276

set_option trace.profiler true in solve 1

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  let tallied : HashMap Nat Nat:= dat.foldl (init := ∅) fun tot n =>
    if let some n := n.toNat? then
      tot.alter n (some <| ·.getD 0 + 1)
    else tot
  let sorted := tallied.toArray.qsort (·.2 < ·.2)
  dbg_trace s!"{sorted[0]!} * {sorted[1]!} * {sorted[2]!}"
  sorted[0]!.1 * sorted[1]!.1 * sorted[2]!.1
--def part2 (dat : String) : Nat :=

#assert part2 atest == 193050

set_option trace.profiler true in solve 2

end AoC2026_Day01
