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
def test := "###################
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

structure Maze where
  moves : HashMap (pos × dir) pos
  S : HashSet pos
  robs : Array pos
  steps : Nat

def move (m : Maze) (rob : Nat) (d : dir) : Option Maze := Id.run do
  let some oldPos := m.robs[rob]? | return none
  let some newPos := m.moves[(oldPos, d)]? | return none --panic! s!"There is not {(oldPos, d)} position in the maze!"
  -- check that `newPos` is empty
  for or in m.robs.erase oldPos do
    if or == newPos then
      return none
  let dist :=
    let (x, y) := newPos - oldPos
    (x + y).natAbs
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
    if availables == #[.U, .D] || availables == #[.R, .L] then
      continue
    --if availables.size != 2 then
    non2s := non2s.insert p availables
  return (non2s, S, robs)

def toMaze (dat : Array String) : Maze := Id.run do
  let (gr, S, robs) := toData dat
  return {moves := default, S := S, robs := robs, steps := 0}


#eval do
  let dat := atest
  let dat1 := dat.takeWhile (!String.isEmpty ·)
  let mz := toData dat1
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
