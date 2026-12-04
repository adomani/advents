--import Std.Data.List.Basic
import Advents.Utils

set_option profiler true

namespace Day21

def input : System.FilePath := ("Advents"/"AoC2022"/"day21" : System.FilePath).withExtension "input"

partial def monkey (udata : List (List String)) (S : String) : Int :=
let inp := (udata.filter (fun x => x[0]! == S))[0]![1]!
let XopY := String.splitOn inp " "
match XopY with
  | [X, "+", Y] => monkey udata X + monkey udata Y
  | [X, "-", Y] => monkey udata X - monkey udata Y
  | [X, "*", Y] => monkey udata X * monkey udata Y
  | [X, "/", Y] => monkey udata X / monkey udata Y
  | [X]         => X.toInt!
  | a           => dbg_trace a; unreachable!

def part1 : IO Int := do
  let inp := (← IO.FS.lines input).toList
  let splinp := inp.map (fun x => String.splitOn x ": ")
  return monkey splinp "root"

partial def monkeyRat (udata : List (List String)) (n : Rat) (S : String) : Rat :=
if S == "humn" then n else
let inp := (udata.filter (fun x => x[0]! == S))[0]![1]!
let XopY := String.splitOn inp " "
match XopY with
  | [X, "+", Y] => monkeyRat udata n X + monkeyRat udata n Y
  | [X, "-", Y] => monkeyRat udata n X - monkeyRat udata n Y
  | [X, "*", Y] => monkeyRat udata n X * monkeyRat udata n Y
  | [X, "/", Y] => monkeyRat udata n X / monkeyRat udata n Y
  | [X]         => Rat.ofInt X.toInt!
  | a           => dbg_trace a; unreachable!

def humn (n : Rat) : IO Rat := do
  let inp := (← IO.FS.lines input).toList
  let splinp := inp.map (fun x => String.splitOn x ": ")
  return monkeyRat splinp n "cmmh"

-- the first integer is the value for `humn`
-- the remaining two values are the two sides of the equality
#eval do -- (3665520865940, 7012559479583, 7012559479583)
  let inp := (← IO.FS.lines input).toList
  let splinp := inp.map (fun x => String.splitOn x ": ")
  let res := 1940 + 81 * ((31901898679583 - 7012559479583) / 550 : Rat)
  return (res, ← humn res, monkeyRat splinp 0 "lqcd")
#exit

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##

end Day21
