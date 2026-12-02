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
  path : dir
  heat : Nat := 0

abbrev Paths := HashMap (pos × dir) Nat

structure State where
  grid :  HashMap pos Nat
  all : Paths := {}
  cools : HashMap Nat (Array (pos × dir)) := {(0, #[((0, 0), .L), ((0, 0), .U)])}
  heat : Nat := 0
  found : Bool := false

def extend (p : Array dir) (d : dir) : Array dir :=
  if p.back? == some d then p.push d else #[d]

def extendPth (p : pos × dir) (d : dir) : Option (pos × dir) := Id.run do
  if p.2 == d.rev then pure none else
  let newPos := p.1 + d.toPos
  some (newPos, d)

def extendPthBy (p : pos × dir) (d : dir) (steps : Nat) : Array (pos × dir) := Id.run do
  let mut con := 0
  let mut answer := #[]
  let mut current := p
  while con < steps do
    con := con + 1
    let some new := extendPth current d | return answer
    current := new
    answer := answer.push new
  return answer

def uniformiseDir : dir → dir
  | .D => .U
  | .R => .L
  | s => s


def evolveActiveOne (gr : HashMap pos Nat) (all : Paths) (p : pos × dir) (h : Nat) (steps : Nat) :
    HashMap Nat (Array (pos × dir))  := Id.run do
  let mut newActive : HashMap Nat (Array (pos × dir)) := ∅
  let dirs : Array dir := (#[.U, .L, .D, .R].erase p.2).erase p.2.rev
  for d in dirs do
    let news := extendPthBy p d steps
    let mut totHeat := 0
    for new in news do
      let some heat := gr[new.1]? | continue
      totHeat := totHeat + heat
      let uniNew := (new.1, uniformiseDir new.2)
      if all.contains uniNew then continue
      newActive := newActive.alter (h + totHeat) (·.getD #[] |>.push uniNew)
  pure newActive

def moveState (tgt : pos) (s : State) : State := Id.run do
  let some paths := s.cools[s.heat]? | return {s with heat := s.heat + 1}
  let some lastPth := paths.back? | return {s with heat := s.heat + 1}
  -- if we already have this path, then by construction the `heat` in `all` is smaller
  -- so we just pop the path
  if s.all.contains lastPth then
    return {s with cools := s.cools.insert s.heat paths.pop}
  else
    let newActive := evolveActiveOne s.grid s.all lastPth s.heat 3
    let mut merged := s.cools.insert s.heat paths.pop
    for (newHeat, newPaths) in newActive do
      merged := merged.alter newHeat (·.getD #[] ++ newPaths)
    return {s with all := s.all.insert lastPth s.heat, cools := merged, found := lastPth.1 == tgt}

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let gr := loadGridNats dat
  let tgt : pos := (gr.size.sqrt - 1, gr.size.sqrt - 1)
  let mut s : State := ⟨gr, ∅, {(0, #[((0, 0), .U), ((0, 0), .L)])}, 0, false⟩
  let mut con := 0
  while  !s.found do
    con := con + 1
    s := moveState tgt s
  s.heat

#assert part1 atest == 102

set_option trace.profiler true in solve 1 1044

set_option trace.profiler true in
-- 21s
#eval do
  let gr := loadGridNats atest
  let gr := loadGridNats (← IO.FS.lines input)
  let tgt : pos := (gr.size.sqrt - 1, gr.size.sqrt - 1)
  --let all : Paths := {(((0, 0), #[]), 0)}
  let mut s : State := ⟨gr, ∅, {(0, #[((0, 0), dir.D), ((0, 0), dir.R)])}, 0, false⟩
  let mut con := 0
  while  !s.found do
    con := con + 1
    s := moveState tgt s
  dbg_trace s!"{con}: {s.found} {s.cools.size} s.heat: {s.heat}"
  --dbg_trace s.1.toArray
  --let noDirs : HashMap pos Nat := s.1.fold (init := ∅) fun tot p q =>
  --  if let some h := tot[Prod.fst p]? then
  --    if h ≤ q then tot else tot.insert (Prod.fst p) q
  --  else
  --    tot.insert (Prod.fst p) q
  --dbg_trace noDirs[((gr.size.sqrt - 1, gr.size.sqrt - 1) : pos)]? --toArray
  dbg_trace s.2.size --toArray

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2023_Day17
