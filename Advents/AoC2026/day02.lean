import Advents.Utils
open Std

namespace AoC2026_Day02

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day02" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "obbvb"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := (test.splitOn "\n").toArray

def seq : String := "roygbv"

structure State where
  curr : Nat := 0
  prog : List Nat
  dist : Nat := 0

def dist (a b : Nat) : Nat :=
  --dbg_trace (a, b)
  if a < b then
    b - a
  else
    seq.length + b - a

instance : ToString State where
  toString s := s!"curr: {s.curr}\nprog: {s.prog}\ndist : {s.dist}"

def convert (s : String) : List Nat :=
  let chars := s.chars.toList
  chars.map (fun c => (seq.find c).offset.byteIdx)

def move (s : State) : State := Id.run do
  let n :: p := s.prog | return s
  let newStep := dist s.curr n
  --dbg_trace s!"newStep: {newStep}"
  return {s with curr := (s.curr + newStep) % seq.length, prog := p, dist := s.dist + newStep}

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat := Id.run do
  let dat := convert dat.trimAscii.toString
  let mut s : State := {prog := dat}
  while !s.prog.isEmpty do
    s := move s
  return s.dist

#assert part1 test == 16

set_option trace.profiler true in solve 1 3600 file

/-!
#  Question 2
-/

#eval do
  --dbg_trace convert test

  let init := test
  let init := "roygbv"
  let init := "vbgyor"
  let init := "vvvvvv"
  let init := (← IO.FS.readFile input).trimAsciiEnd.toString
  let dat := convert init --[1, 4, 4, 5, 4]
  let mut s : State := {prog := dat}
  while !s.prog.isEmpty do
    s := move s
  dbg_trace s!"{s}\n"

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day02
