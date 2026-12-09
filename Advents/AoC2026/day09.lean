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

structure State where
  filled : HashMap pos Char
  toCheck : HashSet pos

/--
We add `.` on purpose: this way, we can test for being inside the grid more easily.
-/
def toState (dat : Array String) : State where
  filled := sparseMap dat pure
  toCheck := sparseGrid dat (· == '.')

def ds (s : State) (blanks : Bool := false) : IO Unit := do
  let siz := s.filled.size.sqrt
  IO.println (if s.toCheck.isEmpty then "Fixpoint reached!" else "Still incomplete")
  draw <| drawHash (s.filled.fold (init := ∅) fun tot p c =>
    tot.insert p (if !blanks then c else if c == '.' then ' ' else c)) siz siz
  let empties := s.filled.fold (fun tot p c => if c == '.' then tot.insert p else tot) ∅
  draw <| drawSparse empties siz siz "?" "."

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
  -- blocked for going right
  | .R, some 'F' | .R, some 'L' | .R, some '|' => some true
  | _, some '.' => none
  | _, some _c =>
    some false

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
  let mut filled := s.filled
  let mut next : HashSet pos := ∅
  for p in s.toCheck do
    if filled[p]? != some '.' then continue
    let some c := fillOne filled p | continue
    filled := filled.insert p c
    for d in dirs do
      let q := p + d.toPos
      if filled[q]? == some '.' then next := next.insert q
  return { filled, toCheck := next }

def fillAll (s : State) : State := Id.run do
  let mut s := s
  while !s.toCheck.isEmpty do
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

def choices (s : HashMap pos Char) (p : pos) : Array Char := Id.run do
  let some c := s[p]? | return #[]
  if c != '.' then return #[c]
  let mut cands := #['F', '7', 'J', 'L', '-', '|']
  if s[p + dir.U.toPos]? ∈ #[some '#', some '-', some 'L', some 'J', none] then
    cands := ((cands.erase 'L').erase 'J').erase '|'
  else
    if s[p + dir.U.toPos]? == some '.' then cands := cands else
    cands := ((cands.erase 'F').erase '7').erase '-'
  if s[p + dir.D.toPos]? ∈ #[some '#', some '-', some 'F', some '7', none] then
    cands := ((cands.erase 'F').erase '7').erase '|'
  else
    if s[p + dir.D.toPos]? == some '.' then cands := cands else
    cands := ((cands.erase 'J').erase 'L').erase '-'
  if s[p + dir.R.toPos]? ∈ #[some '#', some '|', some 'F', some 'L', none] then
    cands := ((cands.erase 'F').erase 'L').erase '-'
  else
    if s[p + dir.R.toPos]? == some '.' then cands := cands else
    cands := ((cands.erase '7').erase 'J').erase '|'
  if s[p + dir.L.toPos]? ∈ #[some '#', some '|', some '7', some 'J', none] then
    cands := ((cands.erase '7').erase 'J').erase '-'
  else
    if s[p + dir.L.toPos]? == some '.' then cands := cands else
    cands := ((cands.erase 'F').erase 'L').erase '|'
  return cands

#eval do
  let dat ← IO.FS.lines input
  let dat := atest
  let dat := atest1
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
