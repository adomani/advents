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
  chars : Array Char
  start : Nat
  lth : Nat
  step : Nat

instance : ToString State where
  toString := fun
    | {chars, start, lth, step} =>
      s!"{chars}\nStart: {start}\nlth: {lth}\nStep: {step + 1}\nTotal lth: {chars.size}"

def toState (dat : Array String) : State where
  chars := (dat[0]!.split ' ').toStringArray[1]!.foldl .push ∅
  start := dat[1]!.getNats[0]!
  lth := dat[2]!.getNats[0]!
  step := 0

def step (s : State) : State :=
  {s with
    chars := s.chars ++ (s.chars.extract s.step (2 * s.step + 1)).reverse
    step := s.step + 1
  }

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : String := Id.run do
  let mut s := toState dat
  while s.chars.size < s.start + s.lth do
    s := step s
  return (Array.range' (s.start - 1) s.lth).foldl (·.push <| s.chars[·]!) ""

#assert part1 atest == "dceacbed"

solve 1 "gngnvpfmrjnvgjpf"

/-!
#  Question 2
-/

def hop (L N : Nat) : Nat := Id.run do
  unless L ≤ N do
    return N
  let q := N - L
  let mut n := (2 * q).sqrt
  while n ^ 2 + n ≤ 2 * q do
    n := n + 1
  let r := q - (n * (n - 1)) / 2
  return 2 * n - r - 2

def hopAll (s : State) (N : Nat) : Nat := Id.run do
  let L := s.chars.size
  let mut N := N
  while L ≤ N do
    N := hop s.chars.size N
  return N

def password (s : State) : String := Id.run do
  let mut password : String := ""
  for i in [s.start - 1:s.start - 1 + s.lth] do
    let hopped := hopAll s i
    password := password.push s.chars[hopped]!
  return password

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : String :=
  let s := toState dat
  password {s with start := s.start + 10 ^ 14}

#assert part2 atest == "edebcaac"

solve 2 "vmfpmrjnvpfgmrjn"

end AoC2026_Day08
