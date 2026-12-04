import Advents.Utils
open Std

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

/-- `test1` is the test string for the second part of the problem, split into rows. -/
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

#eval do
  let s := atest[0]!.chars.toList
  let t := atest[0]!.chars.toList
  let s := ['r', '?']
  let t := ['?', 's', 's']
  dbg_trace overlay '?' s t



def hasPeriod (s : String) (n : Nat) : Option String := Id.run do
  if s.length ≤ n then pure s else
  let r := s.length % n
  let s := s ++ String.ofList (List.replicate ((n - r) % n) '?')
  --let q := s.length / n
  --dbg_trace "{q} parts, candidate: {s}"
  let schars := s.chars.toList
  let mut curr := schars.drop n
  let mut window := some (schars.take n)
  let mut con := 0
  --dbg_trace "early con"
  while con ≤ 10 && !curr.isEmpty do
    --dbg_trace con
    if window.isNone then dbg_trace "not of period {n}"; return none
    con := con + 1
    let newWindow := curr.take n
    curr := curr.drop n
    if let some w := overlay '?' window.get! newWindow then window := w else return none
  pure <| window.map (.ofList ·)

#eval do
  dbg_trace hasPeriod atest[0]! 1
  dbg_trace hasPeriod atest[0]! 2
  dbg_trace hasPeriod atest[0]! 3


#eval do
  let dat := atest
  let dat ← IO.FS.lines input
  let mut tot := 0
  for s in dat do
    let mut cand := 1
    for i' in [: String.length s] do
      let i := i' + 1
      if let some w := hasPeriod s i then
        --dbg_trace "{s} has period {i}: {w}"
        tot := tot + w.length
        break
  dbg_trace "Total: {tot}"



/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let mut tot := 0
  for s in dat do
    for i' in [: String.length s] do
      let i := i' + 1
      if let some w := hasPeriod s i then
        tot := tot + w.length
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
