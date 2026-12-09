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
  empties : Array pos := #[]
  deriving Inhabited

def timeIt (s : HashMap pos Char) : Nat :=
  s.fold (init := 0) fun tot p c => tot + time p c

/--
We add `.` on purpose: this way, we can test for being inside the grid more easily.
-/
def toState (dat : Array String) : State where
  filled := sparseMap dat pure
  toCheck := sparseGrid dat (· == '.')

def ds (s : State) (blanks : Bool := false) : IO Unit := do
  let siz := s.filled.size.sqrt
  IO.println (if s.toCheck.isEmpty then s!"Fixpoint reached!\n{timeIt s.filled}" else "Still incomplete")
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

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  timeIt (fillAll (toState dat)).filled

#assert part1 atest == 290521
#assert part1 atest1 == 1853455

set_option trace.profiler true in solve 1 7962637561

/-!
#  Question 2
-/

def dirsFrom (c : Char) : Array dir :=
  match c with
  | 'F' => #[.D, .R]
  | '7' => #[.D, .L]
  | 'J' => #[.U, .L]
  | 'L' => #[.U, .R]
  | '-' => #[.L, .R]
  | '|' => #[.U, .D]
  | '.' => #[]
  | _ => panic! s!"No directions for {c}!"

def loopLength (s : HashMap pos Char) (start : pos) : Option Nat := Id.run do
  let mut totVisited := 1
  -- exit if the starting position is empty
  if s[start]? == some '.' then return none
  let #[d1, _d2] :=
    dirsFrom s[start]! | panic! s!"This should have 2 entries {dirsFrom s[start]!}"
  let mut comingFrom : dir := d1.rev
  let mut current : pos := start + d1.toPos
  --let mut path := #[start, current]
  while current != start do
    let #[dnew] := (dirsFrom s[current]!).erase comingFrom |
      return none --panic! s!"This should have 2 entries {dirsFrom s[current]!}"
    comingFrom := dnew.rev
    current := current + dnew.toPos
    --path := path.push current
    totVisited := totVisited + 1
  --dbg_trace s!"path size {path.size}"
  return some totVisited
  --return path

def hasLoop (s : HashMap pos Char) : Option Nat := Id.run do
  let starts : Array pos :=
    s.fold (init := #[]) fun tot p c => if c ∈ #['.', '#'] then tot else tot.push p
  let mut visited : HashSet pos := ∅
  for start in starts do
    if visited.contains start then continue
    visited := visited.insert start
    let mut totVisited := 1

    let #[d1, _d2] :=
      dirsFrom s[start]! | panic! s!"This should have 2 entries {dirsFrom s[start]!}"
    let mut comingFrom : dir := d1.rev
    let mut current : pos := start + d1.toPos
    visited := visited.insert current
    --let mut path := #[start, current]
    while current != start do
      let #[dnew] := (dirsFrom s[current]!).erase comingFrom | break
        --return none --panic! s!"This should have 2 entries {dirsFrom s[current]!}"
      comingFrom := dnew.rev
      current := current + dnew.toPos
      totVisited := totVisited + 1
      visited := visited.insert current
    --dbg_trace s!"path size {path.size}"
    if current == start then return some totVisited
  return none



def choices (s : HashMap pos Char) (p : pos) : Array Char := Id.run do
  let some c := s[p]? | return #[]
  if c != '.' then return #[c]
  let mut cands := #['F', '7', 'J', 'L', '-', '|']
  for (d, opening) in [(dir.U, #['L', 'J', '|']), (.D, #['F', '7', '|']),
                       (.R, #['F', 'L', '-']), (.L, #['7', 'J', '-'])] do
    match blocks s p d with
    | some true  => cands := cands.filter (!opening.contains ·)
    | some false => cands := cands.filter (opening.contains ·)
    | none => pure ()
  return cands

def fillIns (s : State) (expLth : Nat) : Array State := Id.run do
  let mut filleds := #[]
  --let mut empties : Array pos :=
  --  s.filled.fold (init := #[]) fun tot p c => if c == '.' then tot.push p else tot |>.qsort
  let some p := s.empties.back? | return #[s]
  if s.filled[p]? != some '.' then
    panic! s!"We should not be here! p = {p}, filled[p] = {s.filled[p]?}"
  let cs := choices s.filled p
  --dbg_trace "Filling {p} with {cs}"
  filleds := cs.foldl (·.push <| s.filled.insert p ·) filleds
  return filleds.map ({ filled := ·, empties := s.empties.erase p, toCheck := s.toCheck })
    --|>.filterMap fun s' =>
    --let s : State := { filled := s', empties := s.empties.erase p, toCheck := s.toCheck }
    --let ll := loopLength s.filled (1, 2)
    --if ll == none || ll == some expLth then some s else none

def fillLoop (s : State) : Array State := Id.run do
  let Tots : HashSet pos := s.filled.fold (fun tot p c => if c != '#' then tot.insert p else tot) ∅
  let tots := Tots.size
  --let empties : Array pos :=
  --  (s.filled.fold (init := #[]) fun tot p c => if c == '.' then tot.push p else tot).qsort
  let mut states := #[s] --#[{s with empties := empties}]
  while !states.all (·.empties.isEmpty) do
    let mut nextStates := #[]
    for s in states do
      let filleds := fillIns s tots
      nextStates := nextStates ++ filleds
    states := nextStates
  return states

def components (h : HashMap pos Char) : Array (HashSet pos) := Id.run do
  let mut empties : Array pos :=
    h.fold (fun tot p c => if c == '.' then tot.push p else tot) ∅
  let mut comps := #[]
  while !empties.isEmpty do
    let p := empties.back!
    empties := empties.pop
    dbg_trace "Expanding {p}"
    let mut pComp : HashSet pos := {p}
    let mut oldSize := 0
    while oldSize < pComp.size do
      oldSize := pComp.size
      for d in #[dir.U, .D, .L, .R] do
        for q in pComp do
          let qd := q + d.toPos
          if qd ∈ empties then
            pComp := pComp.insert qd
            empties := empties.erase qd
    comps := comps.push pComp
  return comps

#eval do
  let dat := atest
  let dat ← IO.FS.lines input
  let dat := atest1
  let s := toState dat
  --ds s
  let nonHash := s.filled.fold (init := 0) fun tot _ c => if c == '#' then tot else tot + 1
  let mut allFilled := fillAll s
  dbg_trace timeIt allFilled.filled
  ds allFilled true
  let mut comps := components allFilled.filled
  while !comps.isEmpty do
    let mut flooped : Array (Array (HashMap pos Char)) := #[]
    for c in comps do
      let localMap : HashMap pos Char := c.fold (init := ∅) fun tot a =>
        let vals :=
          [a, a + dir.U.toPos, a + dir.D.toPos, a + dir.R.toPos, a + dir.L.toPos].filterMap
            fun q => (allFilled.filled[q]?).map (q, ·)
        vals.foldl (init := tot) fun m (q, ch) => m.insert q ch
      let floop := fillLoop {allFilled with filled := localMap, empties := c.toArray.qsort} --c.toArray
      let noObviousLoop := floop.filterMap fun a : State =>
        let st : State := {a with filled := allFilled.filled ∪ a.filled}
        let loop? := hasLoop st.filled
        if loop?.isNone || loop? == some nonHash then some a
        else none
      if let #[l] := noObviousLoop then
        allFilled := {allFilled with filled := allFilled.filled ∪ l.filled}
        comps := comps.erase c
      else
        flooped := flooped.push (noObviousLoop.map (fun d : State => d.filled))
      dbg_trace (floop.size, flooped.size)
    --for c in comps do
      --for f in floop do
      --  ds <| f
    dbg_trace comps.size
    dbg_trace comps.map (HashSet.toArray)
  ds allFilled

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := Id.run do
  let s := toState dat
  let nonHash := s.filled.fold (init := 0) fun tot _ c => if c == '#' then tot else tot + 1
  let mut allFilled := fillAll s
  let mut comps := components allFilled.filled
  while !comps.isEmpty do
    let mut flooped : Array (Array (HashMap pos Char)) := #[]
    for c in comps do
      let localMap : HashMap pos Char := c.fold (init := ∅) fun tot a =>
        let vals :=
          [a, a + dir.U.toPos, a + dir.D.toPos, a + dir.R.toPos, a + dir.L.toPos].filterMap
            fun q => (allFilled.filled[q]?).map (q, ·)
        vals.foldl (init := tot) fun m (q, ch) => m.insert q ch
      let floop := fillLoop {allFilled with filled := localMap, empties := c.toArray.qsort}
      let noObviousLoop := floop.filterMap fun a : State =>
        let st : State := {a with filled := allFilled.filled ∪ a.filled}
        let loop? := hasLoop st.filled
        if loop?.isNone || loop? == some nonHash then some a
        else none
      if let #[l] := noObviousLoop then
        allFilled := {allFilled with filled := allFilled.filled ∪ l.filled}
        comps := comps.erase c
      else
        flooped := flooped.push (noObviousLoop.map (fun d : State => d.filled))
      dbg_trace (floop.size, flooped.size)
  timeIt allFilled.filled

#assert part2 atest == 662985
#assert part2 atest1 == 2663193

set_option trace.profiler true in solve 2 8722479491

end AoC2026_Day09
