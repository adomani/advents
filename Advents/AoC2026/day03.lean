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
  let lines : Array (HashSet Nat) := dat.foldl (·.push <| lineToHash ·) ∅
  let mut squares : HashSet (Array pos) := ∅
  for l in [:lines.size] do
    let line := lines[l]!
    for a in line do
      for b in line do
        if b ≤ a then continue
        let dist := b - a
        let c : pos := (l + dist, a)
        let d : pos := (l + dist, b)
        if c ∈ gr && d ∈ gr then
          squares := squares.insert #[(l, a), (l, b), c, d]
  squares.size

#assert part1 atest == 1
#assert part1 atest1 == 30

solve 1 427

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

def atest4 := (test4.split "\n").toArray.map toString

def rot (p : pos) : pos :=
  (p.2, -p.1)

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := Id.run do
  let gr := sparseGrid dat (· == '#')
  let mut squares : HashSet (Array pos) := ∅
  for a in gr do
    for b in gr do
      if b.1 < a.1 || b.2 < a.2 then continue
      if a == b then continue
      let r := rot (b - a)
      if r.1 ≤ 0 then continue
      let c := a + r
      let d := b + r
      if c ∉ gr then continue
      if d ∉ gr then continue
      let cand := #[a, b, c, d].qsort
      if cand ∉ squares then
        squares := squares.insert cand
  squares.size

#assert part2 atest == 1
#assert part2 atest2 == 1
#assert part2 atest3 == 196
#assert part2 atest4 == 5

solve 2 2675

end AoC2026_Day03
