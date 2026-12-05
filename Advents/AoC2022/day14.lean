import Advents.Utils
open Std

namespace AoC2022_Day14

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day14" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "498,4 -> 498,6 -> 496,6
503,4 -> 502,4 -> 502,9 -> 494,9"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- `getCoords s` converts the string `s` of the form `x,y` into the position `(x, y)`. -/
def getCoords (s : String) : pos :=
  let pair := s.splitOn ","
  (pair[0]!.toInt!, pair[1]!.toInt!)

/--
`mv d` is the unit vector corresponding to the `dir`ection `d`.
The first coordinate grows to the right, the second coordinate grows downwards.
-/
def mv : dir → pos
  | .U => ( 0, -1)
  | .D => ( 0,  1)
  | .L => (-1,  0)
  | .R => ( 1,  0)
  | .X => ( 0,  0)

/-- `lth a` is the sum of the absolute values of the coordinates of `a`. -/
def lth (a : pos) : Nat := a.1.natAbs + a.2.natAbs

/--
`segment p q` returns the list of positions on the horizontal or vertical segment
from `p` to `q`, both included.
-/
def segment (p q : pos) : List pos :=
  let d := q - p
  (List.range (lth d + 1)).map fun i : Nat => p + ((i : Int) * d.1.sign, (i : Int) * d.2.sign)

/--
`getRocks dat` returns the array of the positions of rock described by the paths in `dat`.
-/
def getRocks (dat : Array String) : Array pos := Id.run do
  let mut rocks := #[]
  for l in dat do
    let corners := (l.splitOn " -> ").map getCoords
    for (p, q) in corners.zip corners.tail do
      rocks := rocks ++ (segment p q).toArray
  return rocks

/-- `yMax inp` is the largest second coordinate of a position in `inp`. -/
def yMax (inp : Array pos) : Nat := (inp.toList.map Prod.snd).max?.get!.natAbs

/--
`occupied inp grains p` checks whether the position `p` is occupied, either by a rock in `inp`
or by a grain of sand in `grains`.
-/
def occupied (inp grains : HashSet pos) (p : pos) : Bool :=
  grains.contains p || inp.contains p

/--
`fallStep inp grains p` returns the position reached by a grain of sand at `p` after one step,
for the rocks `inp` and the grains of sand at rest `grains`.
If the grain cannot move, then it returns `p`.
-/
def fallStep (inp grains : HashSet pos) (p : pos) : pos :=
  if ! occupied inp grains (p + mv .D)
  then
    p + mv .D
  else if ! occupied inp grains (p + mv .D + mv .L) then
    p + mv .D + mv .L
  else if ! occupied inp grains (p + mv .D + mv .R) then
    p + mv .D + mv .R
  else
    p

/--
`toBot inp yM grains` lets a new grain of sand fall from `(500, 0)`, for the rocks `inp` and the
grains of sand at rest `grains`.
It returns the position where the grain comes to rest, together with `true` if the grain falls
below `yM`, that is, it falls forever, and `false` otherwise.
-/
def toBot (inp : HashSet pos) (yM : Nat) (grains : HashSet pos) : pos × Bool :=
  Id.run do
  let mut prev  := (500, 0)
  let mut new   := prev
  let mut exit  := false
  for _ in [0:yM + 2] do
    new := fallStep inp grains prev
    if new.2 > yM then
      exit := true
      break
    else
      if new == prev then break else prev := new
  return (prev, exit)

/--
`sandAtRest dat` returns the positions of the grains of sand that come to rest on the rocks
described by `dat`, before the sand starts falling forever.
-/
def sandAtRest (dat : Array String) : HashSet pos := Id.run do
  let inp := getRocks dat
  let yM := yMax inp
  let inp : HashSet pos := .ofArray inp
  let mut grains := {}
  -- the grains at rest lie in the triangle below `(500, 0)` and above `yM`
  for _ in [0:(yM + 1) ^ 2] do
    let (next, overflow?) := toBot inp yM grains
    if overflow? then
      break
    else
      grains := grains.insert next
  return grains

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := (sandAtRest dat).size

#assert part1 atest == 24

solve 1 805

/-!
#  Question 2
-/

/-- `isRock inp p` checks whether the position `p` is occupied by a rock in `inp`. -/
def isRock (inp : HashSet pos) (p : pos) : Bool :=
  inp.contains p

/--
`canReachFrom inp p` returns the positions below `p` that a grain of sand at `p` can reach in
one step, ignoring the other grains of sand.
-/
def canReachFrom (inp : HashSet pos) (p : pos) : List pos :=
  [] ++
    (if ! isRock inp (p + mv .D) then [p + mv .D] else []) ++
    (if ! isRock inp (p + mv .D + mv .L) then [p + mv .D + mv .L] else []) ++
    (if ! isRock inp (p + mv .D + mv .R) then [p + mv .D + mv .R] else [])

/--
`reachLine inp L` returns the positions that can be reached in one step from the positions
in `L`, without repetitions.
-/
def reachLine (inp : HashSet pos) (L : List pos) : List pos :=
  (L.map (canReachFrom inp)).flatten.eraseDups

/--
`reachLineRep inp l n` iterates `n` times `reachLine inp` starting from `l`.
It returns the final list, together with the total number of positions in all the lists
that it produced, including `l`.
-/
def reachLineRep (inp : HashSet pos) : List pos → Nat → (List pos × Nat)
  | l, 0     => (l, l.length)
  | l, n + 1 => let (lin, card) := reachLineRep inp l n
    let rl := reachLine inp lin
    (rl, card + rl.length)

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

If `inp` are the rocks, then the floor is at depth `yMax inp + 2`, so the grains of sand reach
depth at most `yMax inp + 1`.
-/
def part2 (dat : Array String) : Nat :=
  let inp := getRocks dat
  (reachLineRep (.ofArray inp) [(500, 0)] (yMax inp + 1)).2

#assert part2 atest == 93

solve 2 25161

end AoC2022_Day14
