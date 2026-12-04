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

/--
`overlay? j s t` merges the lists `s` and `t` position by position, treating `j` as a wildcard.

At each position, an entry equal to `j` gives way to the other entry, and two equal entries are
kept.  If two non-wildcard entries differ, the result is `none`.
If one list is longer than the other, the extra tail of the longer list is kept unchanged.
In particular, `overlay? j s [] = some s`.
-/
def overlay? {α} [BEq α] (j : α) : List α → List α → Option (List α)
  | [], t => some t
  | s, [] => some s
  | a::s, b::t =>
    let first :=
      if a == j then
        some b
      else if b == j then
        some a
      else if a == b then
        some a
      else none
    match first with
    | none => none
    | some c => match overlay? j s t with
      | none => none
      | some l => some (c::l)

/--
`hasPeriod? s n` checks whether the characters in `s` can have period `n`, treating `?` as a
wildcard.

If they can, it returns `some w`, where `w` is the length-`n` window obtained by overlaying all
the consecutive length-`n` chunks of `s`: `w` is a witness for the period.
If `s` has at most `n` characters, it returns `some s`.
Otherwise, it returns `none`.
-/
def hasPeriod? (s : List Char) (n : Nat) : Option String := Id.run do
  let slength := s.length
  if slength ≤ n then
    return some (.ofList s)
  let mut (window, curr) := s.splitAt n
  -- After the first chunk, there are `⌈slength / n⌉ - 1 ≤ slength / n` chunks left.
  -- When `n` divides `slength`, the last iteration gets `newWindow = []`, which is harmless,
  -- since `overlay? '?' window [] = some window`.
  for _ in [:slength / n] do
    let (newWindow, newCurr) := curr.splitAt n
    curr := newCurr
    if let some w := overlay? '?' window newWindow then
      window := w
    else
      return none
  return some (.ofList window)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let mut tot := 0
  for s in dat do
    let s := s.toList
    for i in [1:s.length + 1] do
      if (hasPeriod? s i).isSome then
        tot := tot + i
        break
  return tot

#assert part1 atest == 16

solve 1 8057

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := part1 #[String.join dat.toList]

#assert part2 atest1 == 16

set_option trace.profiler true in solve 2 1921

end AoC2026_Day04
