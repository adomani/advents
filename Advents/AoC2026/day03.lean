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

def test3 := "#######
#######
#######
#######
#######
#######
#######"

def atest3 := (test3.splitOn "\n").toArray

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
  let mut sqs : HashSet (Array pos) := ∅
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
          if cand ∉ sqs then
            sqs := sqs.insert cand
  sqs.size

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

/-- `atest` is the test string for the problem, split into rows. -/
def atest2 := (test2.splitOn "\n").toArray

def rot (p : pos) : pos :=
  (p.2, -p.1)

#eval do
  let dat := atest
  let dat := atest2
  let dat ← IO.FS.lines input
  let dat := atest3
  let gr := sparseGrid dat (· == '#')
  let mut sqs1 : HashSet (Array pos) := ∅
  for a@(x0, y0) in gr do
    for b@(x1, y1) in gr do
      if a == b then continue
      let c := a + rot (b - a)
      let d := b + rot (b - a)
      if c ∉ gr then continue
      if d ∉ gr then continue
      let cand := #[a, b, c, d].qsort
      sqs1 := sqs1.insert cand
      --dbg_trace "inserted {cand}"
  dbg_trace sqs1.size

#exit

  --draw <| drawSparse gr dat.size dat.size
  let mut lines : Array (HashSet Nat) := ∅
  for d in dat do
    lines := lines.push (lineToHash d)
    --dbg_trace (lineToHash d).toArray
  let mut cols : Array (HashSet Nat) := ∅
  for d in dat.transposeString do
    cols := cols.push (lineToHash d)
    --dbg_trace (lineToHash d).toArray
  let mut sqs : HashSet (Array pos) := ∅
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
          if cand ∉ sqs then
            sqs := sqs.insert cand
            --dbg_trace "inserting {cand}"
  dbg_trace sqs.size
--        let rx := lines[x]!
--
--        for y in [:cols.size] do
--          continue

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day03
