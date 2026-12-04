import Advents.Utils

namespace AoC2022_Day22

/--
The four directions:
* `U` -- up;
* `D` -- down;
* `L` -- left;
* `R` -- right.
-/
inductive dirs | U | L | R | D deriving BEq, Inhabited

open dirs

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day22" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "        ...#
        .#..
        #...
        ....
...#.......#
........#...
..#....#....
..........#.
        ...#....
        .....#..
        .#......
        ......#.

10R5L5R10L4R5L5"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`nonNegMod z n` returns the remainder of the division of the integer `z` by the natural
number `n`, as a natural number in the range `[0, n)`, also when `z` is negative.
-/
def nonNegMod (z : Int) (n : Nat) : Nat :=
  ((n + (z % n)) % n).natAbs

/--
`parseNatDir l` splits the list of characters `l` into the maximal blocks of consecutive digits
and the single characters that are not digits.
-/
partial def parseNatDir : List Char → List String
  | []    => []
  | l@(m::ms) =>
    if m.isDigit then
      let cnat := l.takeWhile Char.isDigit
      String.ofList cnat :: parseNatDir (l.dropWhile Char.isDigit)
    else
      String.ofList [m] :: parseNatDir ms

#assert parseNatDir "10rs139g00h".toList == ["10", "r", "s", "139", "g", "00", "h"]

/--
`mvTurnAux f g l` pairs up the consecutive entries of `l`, applying `f` to the first and `g` to
the second entry of each pair.
If `l` has odd length, then its last entry is paired with `g ""`.
-/
def mvTurnAux {α β : Type} (f : String → α) (g : String → β) : List String → List (α × β)
  | n::r::rest => (f n, g r) :: mvTurnAux f g rest
  | [a] => [(f a, g "")]
  | [] => []

/--
`mvTurn L` converts the list `L` of instructions into the initial number of steps, together with
the list of pairs consisting of a turn and the number of steps that follow it.
-/
def mvTurn (L : List String) : Int × List (String × Int) :=
  (L[0]!.toInt!, mvTurnAux id String.toInt! (L.drop 1))

#assert mvTurn (parseNatDir "10r139g00h2".toList) == (10, [("r", 139), ("g", 0), ("h", 2)])

/-- `getMvs dat` extracts the instructions from the input `dat`, using `mvTurn`. -/
def getMvs (dat : Array String) : Int × List (String × Int) :=
  let mvs := dat.toList.filter (fun l : String => ! l.length == 0 && l.toList[0]!.isDigit)
  mvTurn (parseNatDir mvs[0]!.toList)

/--
`maze dat` extracts the map from the input `dat`.
The rows of the map are padded on the right with spaces, so that they all have the same length.
-/
def maze (dat : Array String) : List String :=
  let L := dat.toList.filter fun l : String => ! l.length == 0 && ! l.toList[0]!.isDigit
  let lth := (L.map (String.length)).max?.get!
  Id.run do
    let mut toPrint := []
    for li in [0:L.length] do
      let l := L[li]!
      let pad : String := String.ofList (List.replicate (lth - l.length) ' ')
      toPrint := toPrint ++ [l ++ pad]
    return toPrint

/--
`charBoundaries row` returns the pair consisting of the index of the first character of `row`
that is not a space and of the index right after the last character of `row` that is not a space.
-/
def charBoundaries (row : String) : Int × Int :=
  let rLth := row.length
  let sum := rLth - row.trimAscii.copy.length
  let first := (row.takeWhile (· == ' ')).copy.length
  (first, rLth - sum + first)

#assert charBoundaries "  a.#$   " == (2, 6)

/-- `lrBdry mz r` returns the `charBoundaries` of the row `r` of the map `mz`. -/
def lrBdry (mz : List String) (r : Nat) : Int × Int :=
  charBoundaries mz[r]!

/-- `udBdry mz c` returns the `charBoundaries` of the column `c` of the map `mz`. -/
def udBdry (mz : List String) (c : Nat) : Int × Int :=
  let col := Id.run do
    let mut lis := ""
    for i in [0:mz.length] do
      lis := lis.push mz[i]!.toList[c]!
    return lis
  charBoundaries col

/-- Adding a direction to a position moves the position one step in that direction. -/
instance : HAdd pos dirs pos where hAdd
  | v, U => v + (-1,0)
  | v, D => v + ( 1,0)
  | v, L => v + (0,-1)
  | v, R => v + (0, 1)

/-- Adding a turn, `"L"` or `"R"`, to a direction rotates the direction left or right. -/
instance : HAdd String dirs dirs where hAdd
  | "L", U => L      | "R", L => U
  | "L", L => D      | "R", D => L
  | "L", D => R      | "R", R => D
  | "L", R => U      | "R", U => R
  | _,   _ => panic! "unrecognized instruction!"

/--
`step mz p d` moves the position `p` one step in the direction `d` on the map `mz`.
It wraps around the boundaries of the map, but walks over `#`.
-/
def step (mz : List String) (p : pos) (d : dirs) : pos :=
  if d == L || d == R then
    let bds := lrBdry mz p.1.natAbs
    let diff := p - (0, bds.1) + d
    (diff.1, Int.ofNat (nonNegMod diff.2 (bds.2 - bds.1).natAbs)) + (0, bds.1)
  else
    let bds := udBdry mz p.2.natAbs
    let diff := p - (bds.1, 0) + d
    (Int.ofNat (nonNegMod diff.1 (bds.2 - bds.1).natAbs), diff.2) + (bds.1, 0)

#assert
  let diag :=  ["xxxxx", "xxxxx", "xxxxx", "xxxxx", "xxxxx"]
  let diag1 := [" xxxxx", "xxxxx", "xxxxx", "xxxxx", " xxxx"]
  step ["abcd"] (0,3) R == (0,0) &&
  step ["abcd"] (0,2) R == (0,3) &&
  step ["abcd"] (0,1) R == (0,2) &&
  step ["abcd"] (0,0) R == (0,1) &&
  step diag     (0,1) U == (4,1) &&
  step diag     (1,1) U == (0,1) &&
  step diag     (0,0) U == (4,0) &&
  step diag1    (1,0) U == (3,0)

/--
`mv m p d` moves the position `p` one step in the direction `d` on the map `m`, as `step` does,
unless the new position is a `#`, in which case it returns `p`.
-/
def mv (m : List String) (p : pos) (d : dirs) : pos :=
  let cand := step m p d
  if m[cand.1.natAbs]!.toList[cand.2.natAbs]! == '.' then cand else p

/--
`mvs m p d n` returns the list of the positions visited by moving `n` times with `mv`,
starting from `p` in the direction `d`, starting position included.
-/
def mvs (m : List String) (p : pos) (d : dirs) : Nat → List pos
  | 0     => [p]
  | n + 1 => p :: mvs m (mv m p d) d n

/--
`run mz Mvs` follows the instructions `Mvs` on the map `mz`, starting from the leftmost open
position of the top row, facing right.
It returns the list of the visited positions and the final direction.
-/
def run (mz : List String) (Mvs : Int × List (String × Int)) : List pos × dirs :=
  let init : pos := (0, mz[0]!.toList.idxOf '.')
  Id.run do
    let mut path := mvs mz init R Mvs.1.natAbs
    let mut d := R
    for move in Mvs.2 do
      let (rot, n) := move
      d := rot + d
      path := path ++ (mvs mz path.getLast! d n.natAbs)
    return (path, d)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Int :=
  let Mvs := getMvs dat
  let mz := maze dat
  let path := run mz Mvs
  let last := path.1.getLast! + R + D -- `R` and `D` to account for counting from `0` or `1`
  let dirVal := match path.2 with | R => 0 | D => 1 | L => 2 | U => 3
  1000 * last.1 + 4 * last.2 + dirVal

#assert part1 atest == 6032

solve 1 76332

/-!
#  Question 2
-/

/--
`lrBdryPosF S` returns the positions on the left and right boundary of the map `S`, each one
paired with the direction pointing outwards: for each row, the first position of the row,
paired with `L`, and the last position of the row, paired with `R`.
-/
def lrBdryPosF (S : List String) : List (pos × dirs) :=
  ((List.range S.length).reverse.map
    fun i => let (l, r) := lrBdry S i; [((i, l), L), ((i, r - 1), R)]).flatten

/--
`udBdryPosF S` returns the positions on the top and bottom boundary of the map `S`, each one
paired with the direction pointing outwards: for each column, the first position of the column,
paired with `U`, and the last position of the column, paired with `D`.
-/
def udBdryPosF (S : List String) : List (pos × dirs) :=
  ((List.range (S.map fun l => l.length).max?.get!).reverse.map
    fun i => let (u, d) := udBdry S i; [((u, i), U), ((d - 1, i), D)]).flatten

/--
`totBdryF L` returns the positions on the boundary of the map `L`, each one paired with the
direction pointing outwards.
A corner position appears twice, once for each of its outward-pointing directions.
-/
def totBdryF (L : List String) : List (pos × dirs) :=
  udBdryPosF L ++ lrBdryPosF L

/-- `dst p q` is the `L¹`-distance between the positions `p` and `q`. -/
def dst (p q : pos) : Nat := (p.1 - q.1).natAbs + (p.2 - q.2).natAbs

/--
The list of pairs `((l,d), (r,d'))` of entries of `Ld`, where
* `l` is one step to the left of `r`,
* `l` is one step either above or below `r`,
* there is no point in `Ld` whose position has distance one from both `l` and `r`.

```
----      ----
|l.|  or  |.r|
|.r|      |l.|
----      ----
```
These are the inner corners of the boundary of the map, where the scan of the edges that are
glued together starts.
-/
def breaksF (Ld : List (pos × dirs)) : List ((pos × dirs) × (pos × dirs)) :=
  let (Li, _) := Ld.unzip
  Id.run do
    let mut br := []
    for ld@(l, _) in Ld do
      if Li.contains (l + R) then continue
      let lur := Ld.find? (Prod.fst · == l + U + R)
      if lur.isSome && (! Li.contains (l + U))
        then br := (ld, lur.get!) :: br
      let ldr := Ld.find? (Prod.fst · == l + D + R)
      if ldr.isSome && (! Li.contains (l + D))
        then br := (ld, ldr.get!) :: br
    return br

/-- `cornerF? L l` checks whether the position `l` appears at least twice in `L`. -/
def cornerF? (L : List (pos × dirs)) (l : pos) : Bool :=
  2 ≤ (L.filter (Prod.fst · == l)).length

/--
`dstF p q` is the distance between the positions of `p` and `q`, increased by one if their
directions are different.
-/
def dstF (p q : pos × dirs) : Nat := dst p.1 q.1 + if p.2 == q.2 then 0 else 1

/--
`oneScanF L v0 w0` walks along the boundary `L` simultaneously from `v0` and from `w0`,
pairing up the entries that it meets, until it reaches a corner on both sides at the same time,
or it runs out of entries.
It returns the list of pairs and the entries of `L` that were not met.
-/
def oneScanF (L : List (pos × dirs)) (v0 w0 : pos × dirs) :
    List ((pos × dirs) × (pos × dirs)) × List (pos × dirs) :=
  Id.run do
    let mut L' := (L.erase v0).erase w0
    let mut v1? := L'.find? (dstF · v0 == 1)
    let mut w1? := L'.find? (dstF · w0 == 1)
    let mut fin := [(v0, w0)]
    while v1?.isSome && w1?.isSome do
      let v1 := v1?.get!
      let w1 := w1?.get!
      fin := fin ++ [(v1, w1)]
      L' := (L'.erase v1).erase w1
      if (cornerF? L v1.1 && cornerF? L w1.1) then break
      else
        v1? := L'.find? (dstF · v1 == 1)
        w1? := L'.find? (dstF · w1 == 1)
    return (fin, L')

/-- The negation of a direction is the opposite direction. -/
instance : Neg dirs where neg
  | U => D
  | D => U
  | L => R
  | R => L

/--
`cubeCorrespondence mz` glues the boundary of the map `mz` into a cube.
It returns the list of pairs `(v, w)`, where `v` is an entry of the boundary of `mz` and `w` is
the position and direction reached by walking out of `v`.
-/
def cubeCorrespondence (mz : List String) : List ((pos × dirs) × pos × dirs) :=
  Id.run do
    let mut totB := totBdryF mz
    let bks := breaksF totB
    let mut fin := []
    for bk in bks do
      let (part, newB) := oneScanF totB bk.1 bk.2
      totB := newB
      fin := fin ++ part
    let finFlip := fin ++ (fin.map fun x => (x.2, x.1))
    return finFlip.map fun x => (x.1, (x.2.1, -x.2.2))

/--
`stepCube mz v` moves the position of `v` one step in the direction of `v`, if `v` is not on
the boundary of the cube correspondence `mz`, and otherwise follows the cube correspondence.
It walks over `#`.
-/
def stepCube (mz : List ((pos × dirs) × pos × dirs)) (v : pos × dirs) : pos × dirs :=
  (mz.lookup v).getD (v.1 + v.2, v.2)

/--
`mvCube m cc p` moves the position and direction `p` one step on the map `m`, folded into a cube
using the cube correspondence `cc`, unless the new position is a `#`, in which case it
returns `p`.
-/
def mvCube (m : List String) (cc : List ((pos × dirs) × pos × dirs)) (p : pos × dirs) :
    pos × dirs :=
  let cand@((x, y), _) := stepCube cc p
  if m[x.natAbs]!.toList[y.natAbs]! == '.' then cand else p

/--
`mvsCube m cc p n` returns the list of the positions and directions visited by moving `n` times
with `mvCube`, starting from `p`, starting position included.
-/
def mvsCube (m : List String) (cc : List ((pos × dirs) × pos × dirs)) (p : pos × dirs) :
    Nat → List (pos × dirs)
  | 0     => [p]
  | n + 1 => p :: mvsCube m cc (mvCube m cc p) n

/--
`runCube mz cc Mvs` follows the instructions `Mvs` on the map `mz`, folded into a cube using
the cube correspondence `cc`, starting from the leftmost open position of the top row,
facing right.
It returns the list of the visited positions, with the corresponding directions.
-/
def runCube (mz : List String) (cc : List ((pos × dirs) × pos × dirs))
    (Mvs : Int × List (String × Int)) : List (pos × dirs) :=
  let init : pos × dirs := ((0, mz[0]!.toList.idxOf '.'), R)
  Id.run do
    let mut path := mvsCube mz cc init Mvs.1.natAbs
    for (rot, n) in Mvs.2 do
      let (lastPos, lastDir) := path.getLast!
      let newDir := rot + lastDir
      path := path ++ (mvsCube mz cc (lastPos, newDir) n.natAbs)
    return path

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Int :=
  let Mvs := getMvs dat
  let mz := maze dat
  let path := runCube mz (cubeCorrespondence mz) Mvs
  let (lastPos', lastDir) := path.getLast!
  let lastPos := lastPos' + R + D -- `R` and `D` to account for counting from `0` or `1`
  let dirVal := match lastDir with | R => 0 | D => 1 | L => 2 | U => 3
  1000 * lastPos.1 + 4 * lastPos.2 + dirVal

#assert part2 atest == 5031

solve 2 144012

end AoC2022_Day22
