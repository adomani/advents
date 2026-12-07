import Advents.Utils
open Std

namespace AoC2026_Day07

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day07" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

def parse (s : String) (f : String → pos) : String → pos :=
  let x : String × (String → pos) := match (s.split ' ').toStringArray with
    | #[A, "is", "at", loc] => Id.run do
      let x::y::[] := loc.getInts | return default
      (A, fun _ => (x, y))
    | #[A, "is", diff, "from", B] => Id.run do
      let x::y::[] := diff.getInts | return default
      (A, fun _ => f B + (x, y))
    | #[A, "is", "between", B, "and", C] =>
      dbg_trace "{A} between {B} and {C}"
      let (B1, B2) := f B
      let (C1, C2) := f C
      (A, fun _ => (((B1 + C1) / 2, (B2 + C2) / 2)))
    | _ => dbg_trace "no match"; ("", default)
  fun v =>
    if v == x.1 then x.2 v else
    f v

def toStarts (dat : Array String) : HashMap String String :=
  dat.foldl (init := ∅) fun tot x =>
    let sa := (x.split " is ").toStringArray
    tot.insert sa[0]! sa[1]!

partial def parses (starts : HashMap String String) (t : String) : pos := Id.run do
  let some s := starts[t]? | return (0, 0)
  match (s.split ' ').toStringArray with
    | #["at", loc] => Id.run do
      let x::y::[] := loc.getInts | return default
      (x, y)
    | #[diff, "from", B] => Id.run do
      let x::y::[] := diff.getInts | return default
      (parses starts B + (x, y))
    | #["between", B, "and", C] =>
      --dbg_trace "{A} between {B} and {C}"
      let (B1, B2) := parses starts B
      let (C1, C2) := parses starts C
      ((B1 + C1) / 2, (B2 + C2) / 2)
    | _ => dbg_trace "no match"; default
  --fun v =>
  --  if v == x.1 then x.2 v else
  --  f v

#eval do
  let dat := atest
  let dat ← IO.FS.lines input
  let starts := toStarts dat
  --dbg_trace parses starts "A"
  dbg_trace parses starts "SHOVEL"
#exit
  let mut f (_ : String ) : pos := (0, 0)
  let dat := atest
  for s in dat do
--  let s := "A is at 10606,13707"
    f := parse s f
  dbg_trace f "SHOVEL"
  --dbg_trace f "B"
  --let s := "B is +17,-161 from A"
  --f := parse s f
  dbg_trace f "A"
  dbg_trace f "B"
  dbg_trace f "C"

partial def parse (dat : Array String) : String → pos := Id.run do
  let mut f : String → pos := fun _ => (0, 0)
  for d in dat do
    match d.split ' ' with
    | _ => default
  return f

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := sorry
--def part1 (dat : String) : Nat := sorry

--#assert part1 atest == ???

--set_option trace.profiler true in solve 1

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day07
