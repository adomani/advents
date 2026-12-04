import Advents.Utils

namespace AoC2026_Day04

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day04" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- `test1` is the test string for the second part of the problem. -/
def test1 := "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r"

/-- `atest1` is the test string for the second part of the problem, split into rows. -/
def atest1 := test1.lines.toStringArray

def overlay {α} [BEq α] (j : α) : List α → List α → Option (List α)
  | [], t => some t
  | s, [] => some s
  | a::s, b::t =>
    let first := if a == j then some b else if b == j then some a else if a == b then some a else none
    match first with
    | none => none
    | some c => match overlay j s t with
      | none => none
      | some l => c::l

def hasPeriod (s : List Char) (n : Nat) : Option String := Id.run do
  if s.length ≤ n then return some (.ofList s) else
  let schars := s
  let mut curr := schars.drop n
  let mut window := schars.take n
  for _ in [:s.length / n] do
    let newWindow := curr.take n
    curr := curr.drop n
    if let some w := overlay '?' window newWindow then
      window := w
    else
      return none
  pure <| some (.ofList window)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let mut tot := 0
  for s in dat do
    let s := s.toList
    for i' in [:s.length] do
      let i := i' + 1
      if (hasPeriod s i).isSome then
        tot := tot + i
        break
  return tot

#assert part1 atest == 16

solve 1 8057

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := part1 #["".intercalate dat.toList]

#assert part2 atest1 == 16

set_option trace.profiler true in solve 2 1921

end AoC2026_Day04
