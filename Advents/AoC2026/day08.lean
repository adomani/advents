import Advents.Utils
open Std

namespace AoC2026_Day08

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day08" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "Seed: abcde
Password start: 60
Password length: 8"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

structure State where
  chars : HashMap Nat Char
  start : Nat
  lth : Nat
  step : Nat

instance : ToString State where
  toString := fun
    | {chars, start, lth, step} =>
      s!"{chars.toArray.qsort}\nStart: {start}\nlth: {lth}\nStep: {step + 1}\nTotal lth: {chars.size}"

def toState (dat : Array String) : State where
  chars := (dat[0]!.split ' ').toStringArray[1]!.foldl (init := ∅) fun tot => tot.insert tot.size
  start := dat[1]!.getNats[0]!
  lth := dat[2]!.getNats[0]!
  step := 0

def step (s : State) : Option State :=
  if s.start + s.lth ≤ s.chars.size then
    none
  else
    some {s with
      chars :=
        (Array.range' (s.step) (s.step + 1)).foldl (init := s.chars) fun tot n =>
          tot.insert tot.size (tot[2 * s.step + s.step - n]!)
      step := s.step + 1
      }

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : String := Id.run do
  let mut s := toState dat
  let mut finish? := false
  while ! finish? do
    if let some st := step s
      then s := st
    else
      finish? := true
  return (Array.range' (s.start - 1) s.lth).foldl (·.push <| s.chars[·]!) ""

#assert part1 atest == "dceacbed"

solve 1 "gngnvpfmrjnvgjpf"

/-!
#  Question 2
-/

#eval
    10 ^ 14 == 100000000000000
#eval do
  let dat ← IO.FS.lines input
  let dat := atest
  let mut s := toState dat
  dbg_trace s
  for i in [:2009] do
    --dbg_trace ""
    --dbg_trace i.succ
    if let some st := step s
      then s := st
    else
      dbg_trace "{i} We are stopping here!"
      break
  --dbg_trace s
  --let ans := "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc"
#exit
  let currS := s.chars.toArray.qsort.foldl (init := "") (String.push · <| Prod.snd ·)
  --dbg_trace currS == ans
  let password := (Array.range' (s.start - 1) s.lth).foldl (init := "") (String.push · <| s.chars[·]!)
  dbg_trace password
  if password != "dceacbed" then
    panic! "Wrong password!"
  else
    dbg_trace "Good password"


/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day08
