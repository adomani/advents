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

abbrev Paths := HashMap (pos × Array dir) Nat

def addPath (ps : Paths) (p : pos × Array dir) (h : Nat) : Option Paths :=
  if let some v := ps[p]? then
    if v ≤ h then none else ps.insert p h
  else
    ps.insert p h
  --ps.alter p fun | some v => if v ≤ h then none else h | _ => h

/-
#eval do
  let ps : Paths := {(((0, 0), #[]), 2)}
  let ps := addPath ps ((0, 1), #[]) 10
  let ps := addPath ps ((0, 0), #[]) 10
  let ps := addPath ps ((0, 0), #[.R]) 1
  dbg_trace ps.toArray.qsort (·.1.1 < ·.1.1)
-/


structure State where
  grid :  HashMap pos Nat
  all : Paths := {}
  cools : HashMap Nat (Array (pos × Array dir)) := {(0, #[((0, 0), #[])])}
  heat : Nat := 0
  found : Bool := false

def extend (p : Array dir) (d : dir) : Array dir :=
  if p.back? == some d then p.push d else #[d]
  --let peq := p.reverse.takeWhile (· == d)
  --let p' := p.reverse.take (peq.size + 1)
  --let p := p'.reverse
  --(if p.size ≤ 2 then p else p.drop 1).push d

def extendPth (p : pos × Array dir) (d : dir) : Option (pos × Array dir) := Id.run do
  if p.2.back? == some d.rev then pure none else
  let newPos := p.1 + d.toPos
  if p.2 == #[d, d, d] then pure none else
  some (newPos, extend p.2 d)

def evolveActiveOne (gr : HashMap pos Nat) (all : Paths) (p : pos × Array dir) (h : Nat) :
    HashMap Nat (Array (pos × Array dir))  := Id.run do
  let mut newActive : HashMap Nat (Array (pos × Array dir)) := ∅
  let dirs : Array dir := #[.U, .L, .D, .R]
  for d in dirs do
    let some new := extendPth p d | continue
    let some heat := gr[new.1]? | continue
    if all.contains new then continue
    newActive := newActive.alter (h + heat) (·.getD #[] |>.push new)
  pure newActive

def moveState (tgt : pos) (s : State) : State := Id.run do
  let some paths := s.cools[s.heat]? | return {s with heat := s.heat + 1}
  let some lastPth := paths.back? | return {s with heat := s.heat + 1}
  -- if we already have this path, then by construction the `heat` in `all` is smaller
  -- so we just pop the path
  if s.all.contains lastPth then
    return {s with cools := s.cools.insert s.heat paths.pop}
  else
    let newActive := evolveActiveOne s.grid s.all lastPth s.heat
    let mut merged := s.cools.insert s.heat paths.pop
    for (newHeat, newPaths) in newActive do
      merged := merged.alter newHeat (·.getD #[] ++ newPaths)
    return {s with all := s.all.insert lastPth s.heat, cools := merged, found := lastPth.1 == tgt}

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let gr := loadGridNats dat
  let tgt : pos := (gr.size.sqrt - 1, gr.size.sqrt - 1)
  --let all : Paths := {(((0, 0), #[]), 0)}
  let mut s : State := ⟨gr, ∅, {(0, #[((0, 0), #[])])}, 0, false⟩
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
  let gr := loadGridNats (← IO.FS.lines input)
  let gr := loadGridNats atest
  let tgt : pos := (gr.size.sqrt - 1, gr.size.sqrt - 1)
  --let all : Paths := {(((0, 0), #[]), 0)}
  let mut s : State := ⟨gr, ∅, {(0, #[((0, 0), #[])])}, 0, false⟩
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

#exit

#eval do
  let gr := loadGridNats atest
  let all : Paths := {(((0, 0), #[]), 0)}
  let p : pos × Array dir := ((0, 0), #[])
  let ea := evolveActiveOne gr all p 0
  dbg_trace ea.1.toArray
  dbg_trace ea.2.toArray

def evolveActive (gr : HashMap pos Nat) (s : State) : State  := Id.run do
  let mut newAll := s.all
  let mut newActive := ∅
  for (p, h) in s.active do
    let ea := evolveActiveOne gr newAll p h
    newAll := ea.1
    for (pactive, hactive) in ea.2 do
      if let some present := newActive[pactive]? then
        if hactive < present then
          newActive := newActive.insert pactive hactive
        else continue
      else
        newActive := newActive.insert pactive hactive
  return ⟨newAll, newActive⟩

#eval do
  let gr := loadGridNats (← IO.FS.lines input)
  let gr := loadGridNats atest
  let all : Paths := {(((0, 0), #[]), 0)}
  let mut s : State := ⟨all, all⟩
  let mut con := 0
  while con ≤ 35 && !s.active.isEmpty do
    --con := con + 1
    s := evolveActive gr s
    dbg_trace s!"{con}: {s.active.size}"
  --dbg_trace s.1.toArray
  let noDirs : HashMap pos Nat := s.1.fold (init := ∅) fun tot p q =>
    if let some h := tot[Prod.fst p]? then
      if h ≤ q then tot else tot.insert (Prod.fst p) q
    else
      tot.insert (Prod.fst p) q
  dbg_trace noDirs[((gr.size.sqrt - 1, gr.size.sqrt - 1) : pos)]? --toArray
  dbg_trace s.2.size --toArray
  --dbg_trace gr.size.sqrt

def evolve (s : State) : State := Id.run do
  if s.active.isEmpty then pure s else
  let mut newActive : Paths := ∅

  pure sorry

instance : ToString Path where
  toString p := s!"pos: {p.pos}\npath: {p.path}\nheat: {p.heat}"

def move (dat : HashMap pos Nat) (p : Path) (d : dir) : Option Path := Id.run do
  if p.path.back? == some d.rev then none else
  let newPos := p.pos + d.toPos
  let some newHeat := dat[newPos]? | none
  if p.path == #[d, d, d] then none else
  some {
    p with
    pos := newPos
    path := extend p.path d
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

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2023_Day17
