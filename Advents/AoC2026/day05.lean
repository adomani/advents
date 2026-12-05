import Advents.Utils
open Std

namespace AoC2026_Day05

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day05" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "[9] [*9] [/2] [1->9] [oct] [bksp]"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

def parse (s : String) : Array (Nat → Nat) := Id.run do
  let buttons := s.trimAscii.split ' '
  let mut ops : Array (Nat → Nat):= #[]
  for b in buttons do
    match b.chars.toArray with
    | #['[', A, ']'] =>
      ops := ops.push fun n =>
        n * 10 + ("".push A).toNat!
    | #['[', '*', A, ']'] =>
      ops := ops.push fun n =>
        n * ("".push A).toNat!
    | #['[', '/', A, ']'] =>
      ops := ops.push fun n =>
        n / ("".push A).toNat!
    | #['[', A, '-', '>', B, ']'] =>
      ops := ops.push fun n =>
        Nat.ofDigitChars 10 ((Nat.toDigits 10 n).map (fun x =>
          if x == A then B else x
        )) 0
    | #['[', 'o', 'c', 't', ']'] =>
      ops := ops.push fun n =>
        Nat.ofDigitChars 10 (Nat.toDigits 8 n) 0
    | #['[', 'b', 'k', 's', 'p', ']'] =>
      ops := ops.push fun n =>
        n / 10
    | x =>
      dbg_trace "We are here `{x}`"
      panic! "Not a valid button!"
  return ops

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat := Id.run do
  let buts := parse dat
  let mut tot : HashSet Nat := {0}
  let mut con := 0
  while con ≤ 2 do
    let mut newLayer : HashSet Nat := ∅
    con := con + 1
    for (op : Nat → Nat) in buts do
      newLayer := tot.fold (init := newLayer) (·.insert <| op ·)
    tot := tot ∪ newLayer
  return tot.fold (· + ·) 0


#assert part1 test == 4268

solve 1 18997 file

/-!
#  Question 2
-/
#eval do
  let s := "[9] [*9] [/2] [1->9] [oct] [bksp]"
  let buts := parse s
  for h : idx in Array.range buts.size do
    have : idx < buts.size := by grind
    let op := buts[idx]
    dbg_trace "\nOperation {(s.split ' ').toArray[idx]!}"
    for i in [:11] do
      dbg_trace "{i} {(s.split ' ').toArray[idx]!} = {op i}"

#eval do
  let s := "[3->5]"
  let s := "[oct]"
  let s := "[bksp]"
  let but := (parse s)[0]!
  dbg_trace but (but (but (but 173)))

#eval do
  let s := test
  let s ← IO.FS.readFile input
  let buts := parse s
  let mut tot : HashSet Nat := {0}
  let mut con := 0
  while con ≤ 20 do
    let mut newLayer : HashSet Nat := ∅
    con := con + 1
    for (op : Nat → Nat) in buts do
      newLayer := tot.fold (init := newLayer) fun acc n =>
        let opn := op n
        if opn < 10^4 then
          acc.insert opn
        else
          acc
    let curr := tot.size
    tot := tot ∪ newLayer
    dbg_trace "from {curr} to {tot.size}"
  dbg_trace tot.toArray.qsort
  dbg_trace tot.fold (· + ·) 0










/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day05
