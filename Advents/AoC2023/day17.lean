import Advents.Utils
open Std

namespace AoC2023_Day17

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2023"/"day17" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "2413432311323
3215453535623
3255245654254
3446585845452
4546657867536
1438598798454
4457876987766
3637877979653
4654967986887
4564679986453
1224686865563
2546548887735
4322674655533"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := (test.splitOn "\n").toArray

structure Path where
  pos : pos := (0, 0)
  path : Array dir := #[]
  heat : Nat := 0

instance : ToString Path where
  toString p := s!"pos: {p.pos}\npath: {p.path}\nheat: {p.heat}"

def move (dat : HashMap pos Nat) (p : Path) (d : dir) : Option Path := Id.run do
  if p.path.back? == some d.rev then none else
  let newPos := p.pos + d.toPos
  let some newHeat := dat[newPos]? | none
  let last3 := p.path.drop (p.path.size - 3)
  if last3 == #[d, d, d] then none else
  some {
    p with
    pos := newPos
    path := p.path.push d
    heat := p.heat + newHeat
  }

#eval do
  let dat := atest
  let grid := loadGridNats dat
  draw <| drawHash grid dat.size dat.size
  let mut start : Path := {}
  IO.println start
  let newDirs : Array dir := #[.R, .R, .D, .R, .R, .R, .U, .R, .R, .R, .D, .D, .R, .R, .D, .D, .R, .D, .D, .D, .R, .D, .D, .D, .L, .D, .D, .R]
  for newDir in newDirs do
    if let some st := move grid start newDir then
      IO.println newDir
      start := st
      IO.println start
    else
      IO.println s!"{newDir} End of path"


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

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2023_Day17
