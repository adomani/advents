import Advents.Utils
open Std

namespace AoC2026_Day11

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day11" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray
def oneLine (acc : Int) (s : String) : Int := Id.run do
  let #[_, int] := (s.split " =").toStringArray | panic! "No spaced equal?"
  let parts := (int.split " if ").toStringArray
  let some incr := parts[0]? | panic! "No add/subtract part!"
  let (lr, plus?) := match (incr.split " + ").toStringArray with
    | (#[l, r]) => (#[l, r], true)
    | _ => match (incr.split " - ").toStringArray with
      | (#[l, r]) => (#[l, r], false)
      | _ => (#["s", "t"], false)
  let #[l, r] := lr | panic! "No plus or minus!"
  let cand :=
    if plus? then
      acc + l.getInts.sum + r.getInts.sum
    else
      if l == "acc" then
        acc - r.getInts.sum
      else
        l.getInts.sum - acc
  let some ineq := parts[1]? | return cand
  --dbg_trace cand
  --dbg_trace (ineq.split " < ").toStringArray
  --dbg_trace (ineq.split " > ").toStringArray
  let (lr, lt?) := match (ineq.split " < ").toStringArray with
    | (#[l, r]) => (#[l, r], true)
    | _ => match (ineq.split " > ").toStringArray with
      | (#[l, r]) => --dbg_trace "are we here?"
        (#[l, r], false)
      | _ =>
        dbg_trace "Oh no!";
        (#["s", "t"], false)
  let #[l, r] := lr | panic! "No lt or gt!"
  --dbg_trace "{lr} gives {l} and {r}"
  let l := if l == "acc" then acc else l.getInts.sum
  let r := if r == "acc" then acc else r.getInts.sum
  --if s == "acc = 4773 - acc if acc > 2385" then
  --  dbg_trace "\nHERE!"
  --dbg_trace "lt? {lt?}, l={l}, r={r} and l < r is {(l<r:Bool)}"
  if lt? then
    if l < r then cand else acc
  else
    if l > r then cand else acc

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Int :=
  dat.foldl oneLine 2026

#assert part1 atest == 3545

solve 1 146879098

/-!
#  Question 2
-/

def break? (s : String) : Option Int := Id.run do
  let #[_, ineq] := (s.split " if ").toStringArray | return none
  if ineq.contains " < " || ineq.contains " > " then
    some ineq.getInts.getLast!
  else none

def eval (dat : Array String) (s : Int) : Int :=
  dat.foldl oneLine s



#eval do
  let dat ← IO.FS.lines input
  let dat := atest
  let
  let mut breaks := #[]
  for d in dat do
    if let some f := break? d then breaks := breaks.push f
  let sorted := breaks.qsort
  for s in sorted do
    dbg_trace "{s} : {(eval dat (s - 1), eval dat (s + 1))}"


/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day11
