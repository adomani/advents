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

/--
`timeChar c` is the base time of the tile `c`: `2, 3, 5, 7, 11, 13` for the pipes
`|, -, F, 7, L, J`.
Obstructions `#` and tiles `.` of unknown shape take no time.
-/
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

/--
`time p c` is the time taken by the tile `c` at the position `p = (row, column)`: its base time
`timeChar c`, multiplied by the position factor `1 + row + 1000 * column`.
-/
def time (p : pos) (c : Char) : Nat :=
  (1 + p.1 + 1000 * p.2).toNat * timeChar c

/-- A `State` is a grid in which some tiles may still have an unknown shape. -/
structure State where
  /-- `filled` maps each position of the grid to its tile: `.` marks a tile of unknown shape. -/
  filled : HashMap pos Char
  /-- `toCheck` are the tiles of unknown shape that the next `fillIn` tries to deduce. -/
  toCheck : HashSet pos
  /-- `empties` are the tiles of unknown shape that `fillIns` still has to fill in, last first. -/
  empties : Array pos := #[]
  deriving Inhabited

/-- `timeIt s` is the total time of all the tiles in `s`. -/
def timeIt (s : HashMap pos Char) : Nat :=
  s.fold (init := 0) fun tot p c => tot + time p c

/--
`toState dat` is the `State` of the input `dat`, with every tile of unknown shape in `toCheck`.

We add `.` on purpose: this way, we can test for being inside the grid more easily.
-/
def toState (dat : Array String) : State where
  filled := sparseMap dat pure
  toCheck := sparseGrid dat (· == '.')

/--
`ds s blanks` is a debugging helper: it prints whether `s` is a fixpoint of `fillIn` (with its
total time), then the grid of `s`, drawing `.` as a space if `blanks` is `true`, and finally the
positions of the tiles of unknown shape.
It assumes that the grid is a square.
-/
def ds (s : State) (blanks : Bool := false) : IO Unit := do
  let siz := s.filled.size.sqrt
  IO.println (if s.toCheck.isEmpty then s!"Fixpoint reached!\n{timeIt s.filled}" else "Still incomplete")
  draw <| drawHash (s.filled.fold (init := ∅) fun tot p c =>
    tot.insert p (if !blanks then c else if c == '.' then ' ' else c)) siz siz
  let empties := s.filled.fold (fun tot p c => if c == '.' then tot.insert p else tot) ∅
  draw <| drawSparse empties siz siz "?" "."

/--
`blocks s p d` says whether the tile at `p` connects to its neighbour in the direction `d`:
* `some true` if it cannot: the neighbour is outside the grid, an obstruction, or a pipe that does
  not open towards `p`;
* `some false` if it must: the neighbour is a pipe that opens towards `p`;
* `none` if it is unknown whether that direction is blocked: the neighbour has unknown shape.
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

/-- `dirs` are the four directions, in the order that `fillOne` uses. -/
def dirs : Array dir := #[.U, .L, .D, .R]

/--
`fillOne s p` is the shape of the tile at `p`, if its neighbours force it, and `none` otherwise.
The shape is forced when two directions are blocked, so that the pipe uses the other two, or when
the pipe must connect in two directions.
-/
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

/--
`fillIn s` tries to deduce, using `fillOne`, the shape of each tile in `s.toCheck`.
The new `toCheck` consists of the neighbours of unknown shape of the tiles that it filled in.
The field `empties` of the result is `#[]`.
-/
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

/--
`fillAll s` repeats `fillIn` until there is nothing left to check: it fills in every tile whose
shape can be deduced, one tile at a time, from its neighbours.
-/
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

/--
`dirsFrom c` are the two directions in which the pipe `c` opens.
A tile `.` of unknown shape opens in no direction.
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

/--
`loopLength s start` follows the pipes from `start` and returns the length of the loop through
`start`, or `none` if the path stops before returning to `start`.
`part2` does not use it: it uses `hasLoop` instead.
-/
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

/--
`hasLoop s` is the length of a closed loop of pipes in `s`, if there is one, and `none` otherwise.
It follows the pipes from each tile that it has not visited yet: a walk that reaches a tile of
unknown shape, or a pipe that does not connect back, is not part of a loop.
If `s` contains several loops, then `hasLoop s` is the length of the first one that it finds.
-/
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



/--
`choices s p` are the shapes that the tile at `p` can take, given its neighbours.
A tile of known shape only has its own shape, and a position outside the grid has no choices.
-/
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

/--
`fillIns s` fills in the last tile of `s.empties` in each of the ways allowed by `choices`.
It returns one `State` for each choice, with that tile removed from `empties`, or `#[s]` if
`empties` is empty.
-/
def fillIns (s : State) : Array State := Id.run do
  let mut filleds := #[]
  let some p := s.empties.back? | return #[s]
  if s.filled[p]? != some '.' then
    panic! s!"We should not be here! p = {p}, filled[p] = {s.filled[p]?}"
  let cs := choices s.filled p
  filleds := cs.foldl (·.push <| s.filled.insert p ·) filleds
  return filleds.map ({ filled := ·, empties := s.empties.erase p, toCheck := s.toCheck })

/--
`fillLoop s` fills in all the tiles in `s.empties`, one at a time, using `fillIns`.
It returns all the resulting `State`s: these are all the ways of filling in those tiles so that each
of them agrees with its neighbours.
It keeps every partial filling in memory at once, so `part2` only calls it on a small local map.
-/
def fillLoop (s : State) : Array State := Id.run do
  let mut states := #[s]
  while !states.all (·.empties.isEmpty) do
    let mut nextStates := #[]
    for s in states do
      let filleds := fillIns s
      nextStates := nextStates ++ filleds
    states := nextStates
  return states

/--
`components h` are the connected components of the tiles of unknown shape in `h`, where two tiles
are connected if they are next to each other horizontally or vertically.
-/
def components (h : HashMap pos Char) : Array (HashSet pos) := Id.run do
  let mut empties : Array pos :=
    h.fold (fun tot p c => if c == '.' then tot.push p else tot) ∅
  let mut comps := #[]
  while !empties.isEmpty do
    let p := empties.back!
    empties := empties.pop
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

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

After `fillAll`, the tiles of unknown shape form many small connected components.
For each component, `fillLoop` lists all the ways of filling it in, on a local map that only
contains the component and its neighbours.
With the other components still unknown, a filling is discarded if it closes a loop that does not go
through every tile that is not an obstruction.
A component with a single filling left is fixed in the grid, and the rounds repeat until every
component is fixed.
If a round fixes no component, then the loop never stops: see `.src/todo.md`.
-/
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
  timeIt allFilled.filled

#assert part2 atest == 662985
#assert part2 atest1 == 2663193

--set_option trace.profiler true in solve 2 8722479491  -- takes almost 5 minutes

end AoC2026_Day09
