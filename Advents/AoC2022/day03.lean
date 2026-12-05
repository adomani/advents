import Advents.Utils

namespace AoC2022_Day03

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day03" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "vJrwpWtwJgWrhcsFMMfFFhFp
jqHRNqRjqzjGDLGLrsFMfFZSrLrFZsSL
PmmdzqPrVvPwwTWBwg
wMqvLMZHhHMvwLHjbvcjnnSBnvTQFn
ttgJtRGJQctTZtZT
CrZsJsPPZsGzwwsLwLmpwMDw"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`List.halves L` splits the list `L` into two halves: the first `L.length / 2` entries of `L`
and the remaining ones.
-/
def List.halves (L : List α) : List α × List α :=
  (L.take (L.length / 2), L.drop (L.length / 2))

/-- `reps L M` returns the list of the characters that appear in both `L` and `M`,
without repetitions. -/
def reps (L M : List Char) : List Char :=
  (L.map fun a => M.filter (a == ·)).flatten.eraseDups

#assert reps "abcab".toList "bcd".toList == ['b', 'c']

/--
`findRep L` returns the list of the characters that appear in both halves of each string in `L`.
-/
def findRep (L : Array String) : List Char :=
  (L.map fun M => let (l, r) := List.halves M.toList; reps l r).toList.flatten

#assert findRep atest == ['p', 'L', 'P', 'v', 't', 's']

/-- `CharWeights c` returns the priority of the character `c`:
`a, ..., z` have priorities `1, ..., 26` and `A, ..., Z` have priorities `27, ..., 52`. -/
def CharWeights (c : Char) : Nat :=
  let cNat := c.toNat
  if cNat ≤ 90 then cNat - 38 else cNat - 96

#assert "azAZ".toList.map CharWeights == [1, 26, 27, 52]

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := ((findRep dat).map CharWeights).sum

#assert part1 atest == 157

solve 1 7967

/-!
#  Question 2
-/

/--
`getCommon L` splits the list `L` into consecutive groups of three strings and returns the
list of the characters that appear in all three strings of each group.
-/
def getCommon : List String → List Char
  | a::b::c::cs => reps (reps a.toList b.toList) c.toList ++ getCommon cs
  | _ => []

#assert getCommon atest.toList == ['r', 'Z']

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := ((getCommon dat.toList).map CharWeights).sum

#assert part2 atest == 70

solve 2 2716

end AoC2022_Day03
