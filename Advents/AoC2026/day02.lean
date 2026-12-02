import Advents.Utils

namespace AoC2026_Day02

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day02" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- {lean}`test` is the test string for the problem. -/
def test := "obbvb"

/-- {lean}`atest` is the test string for the problem, split into rows. -/
def atest := (test.splitOn "\n").toArray

/-- The reference string, providing the order of the colours -/
def seq : String := "roygbv"

/--
The state for the first part:
* {lean}`State.curr` is the colour that we currently occupy,
* {lean}`State.prog` is the program containing the remaining instructions,
* {lean}`State.dist` is the distance traveled so far.
-/
structure State where
  /-- {lean}`State.curr` is the colour that we currently occupy. -/
  curr : Nat := 0
  /-- {lean}`State.prog` is the program containing the remaining instructions. -/
  prog : List Nat
  /-- {lean}`State.dist` is the distance traveled so far. -/
  dist : Nat := 0

/-- The number of steps that it takes to go from `a` to `b`, looping cyclically. -/
def dist (a b : Nat) : Nat :=
  if a < b then
    b - a
  else
    seq.length + b - a

instance : ToString State where
  toString s := s!"curr: {s.curr}\nprog: {s.prog}\ndist : {s.dist}"

/-- Replaces a string with the list of positions that its characters take in {lean}`seq`. -/
def convert (s : String) : List Nat :=
  let chars := s.chars.toList
  chars.map (fun c => (seq.find c).offset.byteIdx)

/--
The main update of {lean}`State`: returns the state after executing the next step in the program.
If the program is empty, then it returns the unchanged state.
-/
def move (s : State) : State := Id.run do
  let n :: p := s.prog | return s
  let newStep := dist s.curr n
  return {s with curr := (s.curr + newStep) % seq.length, prog := p, dist := s.dist + newStep}

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat := Id.run do
  let dat := convert dat.trimAscii.toString
  let mut s : State := {prog := dat}
  while !s.prog.isEmpty do
    s := move s
  return s.dist

#assert part1 test == 16
#assert part1 "roygbv" == 11
#assert part1 "vbgyor" == 30
#assert part1 "vvvvvv" == 35

solve 1 3600 file

/-!
#  Question 2
-/

/--
The state for the second part:
* {lean}`NewState.curr` is the colour that we currently occupy,
* {lean}`NewState.prog` is the program containing the remaining instructions,
* {lean}`NewState.dist` is the distance traveled so far.

The encoding of the program is the array whose `i`-th entry is the count of how many letters
of the `i`-th colour we have left.
-/
structure NewState where
  /-- {lean}`NewState.curr` is the colour that we currently occupy. -/
  curr : Nat := 0
  /-- {lean}`NewState.prog` is the program containing the remaining instructions. -/
  prog : Array Nat
  /-- {lean}`NewState.dist` is the distance traveled so far. -/
  dist : Nat := 0

instance : ToString NewState where
  toString s := s!"curr: {s.curr}\nprog: {s.prog}\ndist : {s.dist}"

/--
Converts a list `s` of instructions to the array whose `i`-th entry is the count of how many
letters of the `i`-th colour there are in `s`.
-/
def tally (s : List Nat) : Array Nat :=
  (Array.range seq.length).map s.count

/--
Computes the index of the first non-zero entry of `s` that has position at most `p`,
looping cyclically at the back of the array `s`, if necessary.

Returns `none` is all entries of `s` are `0`.
-/
def nextIdx (s : Array Nat) (p : Nat) : Option Nat :=
  let start := s.take (p + 1)
  let nonzero := start.popWhile (· == 0)
  if nonzero.isEmpty then
    let tail := s.drop (p + 1)
    let nonzero := tail.popWhile (· == 0)
    if nonzero.isEmpty then none else
    some (start.size + nonzero.size - 1)
  else
    some (nonzero.size - 1)

/--
The main update of {lean}`NewState`: returns the state after executing the next step in the program.
Returns the unchanged {lean}`NewState` if the program contains only zero entries.
-/
def newMove (s : NewState) : NewState := Id.run do
  let some idx := nextIdx s.prog s.curr | return s
  let newStep := dist s.curr idx
  return {s with
    curr := (s.curr + newStep) % seq.length
    prog := s.prog.modify idx (· - 1)
    dist := s.dist + newStep
  }

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : String) : Nat := Id.run do
  let dat := convert dat.trimAscii.toString
  let mut s : NewState := {prog := tally dat}
  while s.prog.sum != 0 do
    s := newMove s
  s.dist

#assert part2 "rybryb" == 32
#assert part2 "vrvbvg" == 33
#assert part2 "groovyyoyo" == 55
#assert part2 "roygbvroygbvroygbv" == 103

solve 2 5911 file

end AoC2026_Day02
