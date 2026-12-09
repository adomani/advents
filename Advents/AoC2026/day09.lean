import Advents.Utils
open Std

namespace AoC2026_Day09

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day09" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "...#..
......
F...F.
L..7..
......
...#.."

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- `test1` is the second test string for the problem. -/
def test1 := "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
.........."

/-- `atest1` is the second test string for the problem, split into rows. -/
def atest1 := test1.lines.toStringArray

def timeChar : Char → Nat
  | '|' => 2
  | '-' => 3
  | 'F' => 5
  | '7' => 7
  | 'L' => 11
  | 'J' => 13
  | '#' => 0
  | '.' => 0
  | c => panic! s!"No ms for {c}!"

def time (p : pos) (c : Char) : Nat :=
  (1 + p.1 + 1000 * p.2).toNat * timeChar c

-- #['#', 'F', '7', 'J', 'L', '|', '-']

structure State where
  filled : HashMap pos Char
  empties : HashSet pos
  ms : Nat
  done : Bool

def toGrids (dat : Array String) : HashSet pos × HashMap pos Char :=
  (sparseGrid dat (· == '.'), sparseMap dat (fun c => if c != '.' then some c else none))

def toState (dat : Array String) : State where
  filled := sparseMap dat pure --(fun c => if c != '.' then some c else none)
  empties := sparseGrid dat (· == '.')
  ms := 0
  done := false

def ds (s : State) (blanks : Bool := false) : IO Unit := do
  let siz := s.filled.size.sqrt
  IO.println ((if s.done then "Complete!" else "Still incomplete") ++ s!"\nTiming so far: {s.ms}")
  draw <| drawHash (s.filled.fold (init := ∅) fun tot p c =>
    tot.insert p (if !blanks then c else if c == '.' then ' ' else c)) siz siz
  draw <| drawSparse s.empties siz siz "?" "."

/--
`none` means that it is unknown whether that direction is blocked.
-/
def blocks (s : HashMap pos Char) (p : pos) (d : dir) : Option Bool :=
  match d, s[p + d.toPos]? with
  -- blocks no matter the direction
  | _, none | _, some '#' => some true
  -- blocked for going up
  | .U, some 'J' | .U, some 'L' | .U, some '-' => some true
  -- blocked for going down
  | .D, some 'F' | .D, some '7' | .D, some '-' => some true
  -- blocked for going left
  | .L, some '7' | .L, some 'J' | .L, some '|' => some true
  -- blocked for going down
  | .R, some 'F' | .R, some 'L' | .R, some '|' => some true
  | _, some '.' => none
  | _, some _c =>
    some false
    --dbg_trace s!"We should not be here!\np = {p}, d = {d}, c = {c}, s[p]? = {s[p]?}"
    --none

def dirs : Array dir := #[.U, .L, .D, .R]

def fillOne (s : HashMap pos Char) (p : pos) : Option Char :=
  match dirs.map (blocks s p) with
  | #[true, true, _, _] => some 'F'
  | #[true, _, true, _] => some '-'
  | #[true, _, _, true] => some '7'
  | #[_, _, true, true] => some 'J'
  | #[_, true, _, true] => some '|'
  | #[_, true, true, _] => some 'L'
  | #[_, _, false, false] => some 'F'
  | #[_, false, _, false] => some '-'
  | #[_, false, false, _] => some '7'
  | #[false, false, _, _] => some 'J'
  | #[false, _, false, _] => some '|'
  | #[false, _, _, false] => some 'L'
  | _ => none

def fillIn (s : State) : State := Id.run do
  let mut (newFilled, newEmpties) := (s.filled, ∅)
  let mut done := true
  let mut newMs := 0
  for p in s.empties do
    let some c := fillOne newFilled p | newEmpties := newEmpties.insert p
    --dbg_trace "inserting {c} at {p}"
    newFilled := newFilled.insert p c
    newMs := newMs + time p c
    done := false
  return {s with
    filled := newFilled
    empties := newEmpties
    ms := s.ms + newMs
    done := done
    }

def fillAll (s : State) : State := Id.run do
  let mut s := s
  while !s.done do
    s := fillIn s
  return s

def timeIt (s : HashMap pos Char) : Nat :=
  s.fold (init := 0) fun tot p c => tot + time p c

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  timeIt (fillAll (toState dat)).filled

#assert part1 atest == 290521
#assert part1 atest1 == 1853455

set_option trace.profiler true in solve 1 7962637561

/-!
#  Question 2
-/

#eval do
  let dat := atest1
  let dat := atest
  let dat ← IO.FS.lines input
  let s := toState dat
  --ds s
  let allFilled := fillAll s
  dbg_trace timeIt allFilled.filled
  ds allFilled true
#exit
  ds s
  let s := fillIn s
  ds s
  let s := fillIn s
  ds s
  let s := fillIn s
  ds s
#exit
  let p : pos := (0, 0)
  for p' in [:6] do
    let p : pos := (0, p')
    dbg_trace dirs.map fun d => (d, blocks s.filled p d)
    dbg_trace fillOne s.filled p
  --let (empties, filled) := toGrids dat
  --draw <| drawHash filled 6 6
  --draw <| drawSparse empties 6 6 "·" "#"

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day09
