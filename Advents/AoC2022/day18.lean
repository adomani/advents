import Advents.Utils
open Std

namespace AoC2022_Day18

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day18" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "2,2,2
1,2,2
3,2,2
2,1,2
2,3,2
2,2,1
2,2,3
2,2,4
2,2,6
1,2,5
3,2,5
2,1,5
2,3,5"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- A `V` is a triple of integers: the coordinates of a unit cube in space. -/
def V : Type := Int × Int × Int deriving ToString, Inhabited, BEq, DecidableEq, Hashable

/-- `toV l` converts the first three entries of the list `l` into a `V`. -/
def toV : List Int → V
  | x::y::z::_ => (x,y,z)
  | _    => (-1000,0,0)

/-- `cubes dat` converts the input `dat` into the array of the cubes that it contains. -/
def cubes (dat : Array String) : Array V :=
  dat.map (fun x => toV ((String.splitOn x ",").map String.toInt!))

/-- `dist c d` is the `L¹`-distance between `c` and `d`. -/
def dist (c d : V) : Nat := (c.1 - d.1).natAbs + (c.2.1 - d.2.1).natAbs + (c.2.2 - d.2.2).natAbs

/-- `adj? c d` checks whether the cubes `c` and `d` share a face. -/
def adj? (c d : V) : Bool := dist c d == 1

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let inp := cubes dat
  let mut co := 0
  for i in [0:inp.size] do
    let vi := inp[i]!
    for j in [i+1:inp.size] do
      let vj := inp[j]!
      co := co + if adj? vi vj then 1 else 0
  return 6 * inp.size - 2 * co

#assert part1 atest == 64

solve 1 4400

/-!
#  Question 2
-/

/-- The component-wise sum of two `V`s. -/
instance : Add V where
  add := fun x y => (x.1 + y.1, x.2.1 + y.2.1, x.2.2 + y.2.2)

/-- The multiplication of a `V` by a natural number. -/
instance : HMul Nat V V where hMul | n, v => (n * v.1, n * v.2.1, n * v.2.2)

/--
`scanOne S s d` returns the cubes `s, s + d, s + 2 * d,...` (at most `22` of them),
stopping just before the first one that is in `S`.
-/
def scanOne (S : HashSet V) (s d : V) : Array V :=
  Id.run do
  let mut row := #[]
  for x in [0:22] do
    let sx := s + x * d
    if S.contains sx then break
    else row := row.push sx
  return row

/-- `scanLine S s d1 d2` concatenates the results of `scanOne S s' d1`, as `s'` ranges over the
`22` cubes `s, s + d2, s + 2 * d2,...`. -/
def scanLine (S : HashSet V) (s d1 d2 : V) : Array V :=
  Id.run do
  let mut row := #[]
  for x in [0:22] do
    row := row ++ scanOne S (s + x * d2) d1
  return row

/-- `scanPlane S s d1 d2 d3` concatenates the results of `scanLine S s' d1 d2`, as `s'` ranges
over the `22` cubes `s, s + d3, s + 2 * d3,...`. -/
def scanPlane (S : HashSet V) (s d1 d2 d3 : V) : Array V :=
  Id.run do
  let mut row := #[]
  for x in [0:22] do
    row := row ++ scanLine S (s + x * d3) d1 d2
  return row

/--
`expOne S excl` returns the cubes with coordinates in `[0, 22)` that are neither in `S`,
nor in `excl`, and that share a face with a cube in `S`.
-/
def expOne (S : HashSet V) (excl : HashSet V) : Array V :=
  Id.run do
  let mut new := #[]
  for x in [0:22] do
    for y in [0:22] do
      for z in [0:22] do
        let pt : V := (Int.ofNat x, Int.ofNat y, Int.ofNat z)
        if !excl.contains pt && !S.contains pt &&
         (([(0,0,1), (0,0,-1), (0,1,0), (0,-1,0), (1,0,0), (-1,0,0)] : List V).map
         (fun d => S.contains (pt + d))).or then new := new.push pt else continue
  return new

/--
`outCubes inp` returns the cubes with coordinates in `[0, 22)` that are outside the droplet
made of the cubes in `inp`.

First, it scans the cubes from two opposite corners of the box, stopping at the cubes of `inp`,
then it expands the region found so far with `expOne`, until no more cubes get added.
-/
def outCubes (inp : HashSet V) : HashSet V := Id.run do
  let one := scanPlane inp (0,0,0) (0,1,0) (0,0,1) (1,0,0)
  let two := scanPlane (inp.insertMany one) (0,21,21) (0,-1,0) (0,0,-1) (1,0,0)
  let mut out := ({} : HashSet V).insertMany (one ++ two)
  let mut new := expOne out inp
  while !new.isEmpty do
    out := out.insertMany new
    new := expOne out inp
  return out

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := Id.run do
  let out := outCubes (({} : HashSet V).insertMany (cubes dat))
  let inCubes :=
    Id.run do
      let mut new := #[]
      for x in [0:22] do
        for y in [0:22] do
          for z in [0:22] do
            let pt : V := (Int.ofNat x, Int.ofNat y, Int.ofNat z)
            if !out.contains pt then new := new.push pt else continue
      return new
  let inc := inCubes.size
  let mut co := 0
  for i in [0:inc] do
    let vi := inCubes[i]!
    for j in [i+1:inc] do
      let vj := inCubes[j]!
      co := co + if adj? vi vj then 1 else 0
  return 6 * inc - 2 * co

#assert part2 atest == 58

solve 2 2522

end AoC2022_Day18
