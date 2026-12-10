import Advents.Utils
open Std

namespace AoC2026_Day10

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day10" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "\
###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

def toAStrings (dat : Array String) : Array (Array String) := Id.run do
  let mut ans := #[]
  let mut curr := #[]
  for d in dat do
    if d.isEmpty then
      ans := ans.push curr
      curr := #[]
    else
      curr := curr.push d
  if !curr.isEmpty then
    ans := ans.push curr
  return ans

structure Maze where
  grid : HashMap pos (Array dir)
  moves : HashMap (pos × dir) (pos × Nat)
  S : HashSet pos
  robs : Array pos
  steps : Nat

def move (m : Maze) (rob : Nat) (d : dir) : Option Maze := Id.run do
  let some oldPos := m.robs[rob]? | return none
  let some (newPos, dist) := m.moves[(oldPos, d)]? | return none --panic! s!"There is not {(oldPos, d)} position in the maze!"
  -- check that `newPos` is empty
  for or in m.robs.erase oldPos do
    if or == newPos then
      return none
  --let dist :=
  --  let (x, y) := newPos - oldPos
  --  (x + y).natAbs
  let m := {m with steps := m.steps + dist}
  ---- check if we landed on an `S`
  --if m.S.contains newPos then
  --  return some {m with S := m.S.erase newPos, robs := m.robs.erase oldPos}
  return some {m with robs := m.robs.map fun x => if x == oldPos then newPos else x}

def toData (dat : Array String) : HashMap pos (Array dir) × HashSet pos × Array pos := Id.run do
  let mz := sparseMap dat (fun c => if c ∈ #['.', '@', 'S'] then some c else none)
  let mut non2s : HashMap pos (Array dir) := ∅
  let dirs : Array dir := #[.U, .D, .R, .L]
  let mut S := ∅
  let mut robs := #[]
  for (p, c) in mz do
    if c == '@' then
      robs := robs.push p
    if c == 'S' then
      S := S.insert p
    let availables := dirs.filter (mz.contains <| p + ·.toPos)
    -- If the location is a shelter `S`, we record it regardless of the number of available directions.
    --if availables == #[.U, .D] || availables == #[.R, .L] && c != 'S' then
    ----if availables.size != 2 then
    --  continue
    non2s := non2s.insert p availables
  return (non2s, S, robs)

def rowsAndCols (h : HashMap pos (Array dir)) : HashMap Int (Array Int) × HashMap Int (Array Int) :=
  let (xs, ys) : HashMap Int (Array Int) × HashMap Int (Array Int) :=
     h.fold (init := default) fun (xs, ys) (x, y) ds =>
      (xs.alter x (·.getD #[] |>.push y), ys.alter y (·.getD #[] |>.push x))
  (xs.fold (·.insert · ·.qsort) ∅, ys.fold (·.insert · ·.qsort) ∅)

partial
def step (h : HashMap pos (Array dir)) (S : HashSet pos) (p : pos) (d : dir)
    (path : Array pos := #[]) : Option (pos × Array pos) := do
  let next := p + d.toPos
  let ds ← h[next]?                                    -- `none` if we walk into a wall
  let path := path.push p
  if ds.size != 2 || S.contains next then              -- junction, dead end or shelter
    return (next, path.push next)
  step h S next (ds.erase d.rev)[0]! path              -- straight or corner: keep going

/-
partial
def step (h : HashMap pos (Array dir)) (S : HashSet pos) (p : pos) (d : dir)
    (path : Array pos := #[]) : Option (pos × Array pos) := do
  let next := p + d.toPos
  let ds ← h[next]?                                    -- `none` if we walk into a wall
  let path := path.push p
  if ds.size != 2 || S.contains next then              -- junction, dead end or shelter
    return (next, path.push next)
  step h S next (ds.erase d.rev)[0]! path              -- straight or corner: keep going

/-- The shortest path (in cells) from robot `rob` to the nearest shelter. -/
def findPath (m : Maze) (rob : Nat) : Option (Array pos) := Id.run do
  let some p0 := m.robs[rob]? | return none
  let mut visited : HashSet pos := ∅
  let mut frontier : Array (Array pos) := #[#[p0]]
  while !frontier.isEmpty do
    -- take out the shortest path still waiting to be explored
    let mut i := 0
    for j in [1:frontier.size] do
      if frontier[j]!.size < frontier[i]!.size then i := j
    let pth := frontier[i]!
    frontier := frontier.eraseIdx! i
    let p := pth.back!
    if m.S.contains p then return some pth
    if visited.contains p then continue
    visited := visited.insert p
    for d in #[dir.U, .D, .L, .R] do
      let some (q, newPth) := step m.grid m.S p d pth.pop | continue
      unless visited.contains q do frontier := frontier.push newPth
  return none
-/

def findPath (m : Maze) (rob : Nat) : Option (Array pos) := Id.run do
  let some p0 := m.robs[rob]? | return none
  let mut visited : HashSet pos := ∅
  let mut frontier : Array (Array pos) := #[#[p0]]
  while !frontier.isEmpty do
    -- take out the shortest path still waiting to be explored
    let mut i := 0
    for j in [1:frontier.size] do
      if frontier[j]!.size < frontier[i]!.size then i := j
    let pth := frontier[i]!
    frontier := frontier.eraseIdx! i
    let p := pth.back!
    if m.S.contains p then return some pth
    if visited.contains p then continue
    visited := visited.insert p
    for d in #[dir.U, .D, .L, .R] do
      let some (q, newPth) := step m.grid m.S p d pth.pop | continue
      unless visited.contains q do frontier := frontier.push newPth
  return none

#eval do
  let dat := atest
  let dat ← IO.FS.lines input
  let ds := toAStrings dat
  let mut tot := #[]
  for d in ds do
    --let dat1 := ds[0]!
  --let mz := sparseGrid dat1 (· ∈ #['S', '.', '@'])
    let (mz, S, robs) := toData d
    --dbg_trace step mz (1, 1) .D 0
    --dbg_trace ((step mz S (1, 1) .D #[]).map fun ((p, pth) : pos × Array pos) => (p, pth.size, pth))
    let m : Maze := { grid := mz
                      moves := ∅
                      S := S
                      robs := robs
                      steps := 0 }
    let mut rs := #[]
    for i in [:m.robs.size] do
      rs := rs.push ((findPath m i).get!.size - 1)
    tot := tot.push rs
  dbg_trace tot
  dbg_trace tot.map Array.sum
  dbg_trace (tot.map Array.sum).prod
  --dbg_trace mz.toArray.qsort (·.1 < ·.1)

def step (rows : HashMap Int (Array Int)) (cols : HashMap Int (Array Int)) (p : pos) (d : dir) :
    Option (pos × Nat) := Id.run do
  let some ys := rows[p.1]? | return none
  let some xs := cols[p.2]? | return none
  if ! ds.contains d then
    return none

  return none



def toMaze (dat : Array String) : Maze := Id.run do
  let (gr, S, robs) := toData dat
  let not2s := gr.filter fun _ ar => ar.size != 2
  let mut moves : HashMap (pos × dir) (pos × Nat) := ∅
  for (p, ds) in not2s do
    for d in ds do
      if moves.contains (p, d) then
        continue

  return {moves := moves, S := S, robs := robs, steps := 0}


#eval do
  let dat := atest
  let ds := toAStrings dat
  let dat1 := ds[2]!
  let (mz, _) := toData dat1
  draw <| drawSparse (mz.fold (fun tot p _ => tot.insert p) ∅) dat1.size dat1[0]!.length "." "#"
  dbg_trace String.intercalate "\n" ((mz.toArray.qsort (·.1 < ·.1)).map (s!"{·}")).toList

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

--#assert part2 atest == 48384 -- 28 * 36 * 48

--set_option trace.profiler true in solve 2

end AoC2026_Day10
