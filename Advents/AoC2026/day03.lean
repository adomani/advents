import Advents.Utils
open Std

namespace AoC2026_Day03

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day03" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "#...#
.....
.....
.....
#...#"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := (test.splitOn "\n").toArray

def test1 := "#####
#####
#####
#####
#####"

def atest1 := (test1.splitOn "\n").toArray

def lineToHash (s : String) : HashSet Nat :=
  (Array.range s.length).foldl (init := ∅) fun tot n =>
    if String.Pos.Raw.get s ⟨n⟩ == '#' then tot.insert n else tot

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let gr := sparseGrid dat (· == '#')
  let mut lines : Array (HashSet Nat) := ∅
  for d in dat do
    lines := lines.push (lineToHash d)
  let mut cols : Array (HashSet Nat) := ∅
  for d in dat.transposeString do
    cols := cols.push (lineToHash d)
  let mut squares : HashSet (Array pos) := ∅
  for p0@(x0, y0) in gr do
    for x in lines[x0.toNat]! do
      for y in cols[y0.toNat]! do
        let p1 : pos := (x0, x)
        let p2 : pos := (y, y0)
        let p3 : pos := (y, x)
        if p3 ∈ gr then
          let cand := #[p0, p1, p2, p3].qsort
          if (HashSet.ofArray cand).size != 4 then continue
          if (y - x0).natAbs != (x - y0).natAbs then continue
          if cand ∉ squares then
            squares := squares.insert cand
  squares.size

#assert part1 atest == 1
#assert part1 atest1 == 30

set_option trace.profiler true in solve 1 427

/-!
#  Question 2
-/

def test2 := ".#...
....#
.....
#....
...#."

/-- `atest2` is the `test2` string for the problem, split into rows. -/
def atest2 := (test2.splitOn "\n").toArray

def test3 := "#######
#######
#######
#######
#######
#######
#######"

def atest3 := (test3.splitOn "\n").toArray

def test4 := "#.###
.##.#
##.##
.#.#.
.##.#"

def atest4 := (test4.splitOn "\n").toArray

def rot (p : pos) : pos :=
  (p.2, -p.1)

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := Id.run do
  let gr := sparseGrid dat (· == '#')
  let mut squares : HashSet (Array pos) := ∅
  for a in gr do
    for b in gr do
      if b.1 < a.1 then continue
      if a == b then continue
      let r := rot (b - a)
      let c := a + r
      let d := b + r
      if c ∉ gr then continue
      if d ∉ gr then continue
      let cand := #[a, b, c, d].qsort
      squares := squares.insert cand
  squares.size

#assert part2 atest == 1
#assert part2 atest2 == 1
#assert part2 atest3 == 196
#assert part2 atest4 == 5

set_option trace.profiler true in solve 2 2675

end AoC2026_Day03
