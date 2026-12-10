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

/--
A `Maze` has
* a `grid` mapping each position to the array of available directions;
* a `HashSet` `S` with the position of the shelters;
* an array `robs` with the positions of the robots.
-/
structure Maze where
  grid : HashMap pos (Array dir)
  S : HashSet pos
  robs : Array pos

def toMaze (dat : Array String) : Maze := Id.run do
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
    non2s := non2s.insert p availables
  return ⟨non2s, S, robs⟩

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

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let ds := toAStrings dat
  let mut tot := 1
  for d in ds do
    let m := toMaze d
    let mut rs := 0
    for i in [:m.robs.size] do
      rs := rs + (findPath m i).get!.size - 1
    tot := tot * rs
  return tot

#assert part1 atest == 48384

solve 1 57388498944

/-!
#  Question 2
-/

def moveOne (m : Maze) (p : pos) (d : dir) : pos :=
  let cand := p + d.toPos
  if m.grid[cand]?.isSome then cand else p

def move2 (m : Maze) (d : dir) : Maze :=
  {m with robs := m.robs.map (moveOne m · d)}

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day10
