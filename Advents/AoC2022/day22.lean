--import Std.Data.List.Basic
import Advents.Utils

/-!
Copied from `AoC/MyLems.lean` and `AoC/dirs.lean`: the only parts of them that this file uses.
-/

def nonNegMod (z : Int) (n : Nat) : Nat :=
((n + (z % n)) % n).natAbs

/--  The Type consisting of the 4 possible directions:
* `U` -- up;
* `D` -- down;
* `L` -- left;
* `R` -- right.
-/
inductive dirs | U | L | R | D deriving BEq, Inhabited

namespace dirs
open dirs

instance : ToString dirs where toString | U => "U" | L => "L" | R => "R" | D => "D"

end dirs

set_option profiler true

namespace Day22

def input : System.FilePath := ("Advents"/"AoC2022"/"day22" : System.FilePath).withExtension "input"

open dirs

partial def parseNatDir : List Char → List String
  | []    => []
  | l@(m::ms) =>
    if m.isDigit then
      let cnat := l.takeWhile Char.isDigit
      String.ofList cnat :: parseNatDir (l.dropWhile Char.isDigit)
    else
      String.ofList [m] :: parseNatDir ms

#eval parseNatDir "10rs139g00h".toList

def mvTurnAux (f : String → α) (g : String → β) : List String → List (α × β)
  | n::r::rest => (f n, g r) :: mvTurnAux f g rest
  | [a] => [(f a, g "")]
  | [] => []

def mvTurn (L : List String) : List (Int × String) × Int :=
(mvTurnAux String.toInt! id L.dropLast, L.getLast!.toInt!)

def mvTurn' (L : List String) : Int × List (String × Int) :=
(L[0]!.toInt!, mvTurnAux id String.toInt! (L.drop 1))

#eval mvTurn (parseNatDir "10r139g00h2".toList)
#eval mvTurn' (parseNatDir "10r139g00h2".toList)

def Mvs : IO (List (Int × String) × Int) := do
  let inp := (← IO.FS.lines input).toList
  let mvs := inp.filter (fun l : String => ! l.length == 0 && l.toList[0]!.isDigit)
  let mvStr := mvTurn (parseNatDir mvs[0]!.toList)
  return mvStr

def Mvs' : IO (Int × List (String × Int)) := do
  let inp := (← IO.FS.lines input).toList
  let mvs := inp.filter (fun l : String => ! l.length == 0 && l.toList[0]!.isDigit)
  let mvStr := mvTurn' (parseNatDir mvs[0]!.toList)
  return mvStr

set_option eval.pp false in #eval Mvs
set_option eval.pp false in #eval Mvs'
#check String.replace
def mazeC (c : Char) : IO (List String) := do
  let inp := (← IO.FS.lines input).toList
  let prem := inp.filter fun l : String => ! l.length == 0 && ! l.toList[0]!.isDigit
  return prem.map fun z => z.replace " " (String.ofList [c])

def maze : IO (List String) := do
  let L := ← mazeC ' '
  let lth := (L.map (String.length)).max?.get!
  let mut toPrint := []
  for li in [0:L.length] do
    let l := L[li]!
    let pad : String := String.ofList (List.replicate (lth - l.length) ' ')
    toPrint := toPrint ++ [l ++ pad]
  return toPrint

#eval maze

def mergeOne : List Char → List Char → String
  | [], _        => ""
  | m, []        => String.ofList m
  | m::ms, c::cs => (if m == '.' then String.ofList [c] else String.ofList [m]) ++ mergeOne ms cs

def merge (m s : List String) : List String :=
m.zipWith (fun x y => mergeOne x.toList y.toList) s ++ m.drop s.length

def padTo (m : List String) (n : Nat) : List String :=
m.map fun row => row ++ String.ofList (List.replicate (n - row.length) '.')

def draw (L : List String) : IO Unit :=
do
  let lth := (L.map String.length).max?.get!
  let seq : String := String.ofList ((List.range' 1 lth).reverse.map fun i => (Nat.toDigits 10 (lth - i)).getLast!)
  let sep : String := "|" ++ seq ++ "|"
  IO.println sep
  for li in [0:L.length] do
    let l := L[li]!
    let pad : String := String.ofList (List.replicate (lth - l.length) '@')
    let ls := (Nat.toDigits 10 li).foldl String.push ""
    let toPrint := "|" ++ l ++ pad ++ "|" ++ ls
    IO.println toPrint
  IO.println ("+".pushn '-' lth ++ "+")
  IO.println sep

def charBoundaries (row : String) : Int × Int :=
let rLth := row.length
let sum := rLth - row.trimAscii.copy.length
let first := (row.takeWhile (· == ' ')).copy.length
(first, rLth - sum + first)

#eval charBoundaries ["  a.#$   ", "   bcdefgb   "][0]

def lrBdry (mz : List String) (pos : Nat) : Int × Int :=
charBoundaries mz[pos]!

def udBdry (mz : List String) (pos : Nat) : Int × Int :=
let col := Id.run do
  let mut lis := ""
  for i in [0:mz.length] do
    lis := lis.push mz[i]!.toList[pos]!
  return lis
charBoundaries col

def changeSingle (S : List String) (pos : Int × Int) (c :  Char := ' ') : List String :=
Id.run do
let mut finS := []
for ri in [0:S.length] do
  if ! ri == pos.1.natAbs then
    finS := finS ++ [S[ri]!]
  else
    finS := finS ++ [String.ofList (S[ri]!.toList.toArray.modify pos.2.natAbs (fun _ => c)).toList]
return finS
--S.map (fun x => if ! S.pos x == pos.2.natAbs then x else ⟨(x.toList.toArray.modify pos.1.natAbs (fun _ => 'H')).toList⟩)
-- (f :  Char → Char := fun _ => 'H')
def change (S : List String) (pos : List (Int × Int)) (C : List Char := "0123456789".toList) : List String :=
Id.run do
let mut n := 0
match pos with
  | [] => S
  | p::ps => n := n + 1; change (changeSingle S p C[0]!) ps (C.drop n ++ C.take n)

#eval do
  let pat := ['a', 'b', 'c', 'd'].map fun x => "".pushn x 7
  draw (change pat [(0,0), (1,0), (2,0), (2,1)] ['1', '2', '3', '4'])

#eval do
  let pos := 6
  let str := ["  a.#$   ", "  a.#$   ", "  a.#$   ", "  a.#$   ", "a.#$       "]
  dbg_trace udBdry str pos
  draw str
  draw (← maze)

instance : HAdd (Int × Int) dirs (Int × Int) where hAdd
  | v, U => v + (-1,0)
  | v, D => v + ( 1,0)
  | v, L => v + (0,-1)
  | v, R => v + (0, 1)

instance : HAdd String dirs dirs where hAdd
  | "L", U => L      | "R", L => U
  | "L", L => D      | "R", D => L
  | "L", D => R      | "R", R => D
  | "L", R => U      | "R", U => R
  | _,   _ => panic! "unrecognized instruction!"

/--  Wraps around boundaries, but walks over `#`. -/
def step (mz : List String) (pos : Int × Int) (d : dirs) : Int × Int :=
if d == L || d == R then
  let bds := lrBdry mz pos.1.natAbs
  let diff := pos - (0, bds.1) + d
  (diff.1, Int.ofNat (nonNegMod diff.2 (bds.2 - bds.1).natAbs)) + (0, bds.1)
else
  let bds := udBdry mz pos.2.natAbs
  let diff := pos - (bds.1, 0) + d
  (Int.ofNat (nonNegMod diff.1 (bds.2 - bds.1).natAbs), diff.2) + (bds.1, 0)

/--  Wraps around boundaries, but walks over `#`. -/
def steps (mz : List String) (pos : Int × Int) (d : dirs) : Nat → List (Int × Int)
  | 0     => [pos]
  | n + 1 => pos :: steps mz (step mz pos d) d n

#eval do
--  let mvs := ← Mvs'
  let mz := ← maze
  let init : Int × Int := (0,mz[0]!.toList.idxOf '.')
  dbg_trace init
  dbg_trace lrBdry mz init.1.natAbs
--  let init := ((mz[0]!.toList.find? (! · == ' ')).get!.pos, 0)
  dbg_trace f!"{"L" + R}"
  draw (change mz (steps mz init R 10))

#eval do
  let ini := (2, 4)
  let pat := ['.', '.', '.', '.', '.', '.'].map (fun x => "".pushn x 8)
  IO.println ((ini + L) + L)
  IO.println ((ini + R) + R)
  draw (change pat [ini, (ini + L) + L])
--  draw (change pat [ini, step pat ini L])

#eval do
  let siz := 10
  let pat := (List.replicate siz '.').map (fun x => "".pushn x siz)
  let ini : Int × Int := (2,4)
  let poss := Id.run do
      let mut list := [ini]
      for _ in [0:siz] do
        list := list ++ [list.getLast! + U]
      list
  draw (change pat poss)

#eval maze

#eval do let pat := ["abcdefgh", "abcdefgh", "abcdefgh", "abcdefgh", "abcdefgh"]
         draw (change pat [(0,0)])

def stepTests : Bool :=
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

#eval stepTests

def mv (m : List String) (pos : Int × Int) (d : dirs) : Int × Int :=
let cand := step m pos d
if m[cand.1.natAbs]!.toList[cand.2.natAbs]! == '.' then cand else pos

def mvs (m : List String) (pos : Int × Int) (d : dirs) : Nat → List (Int × Int)
  | 0     => [pos]
  | n + 1 => pos :: mvs m (mv m pos d) d n

def run (mz : List String) (Mvs : Int × List (String × Int)) : List (Int × Int) × dirs :=
let init : Int × Int := (0, mz[0]!.toList.idxOf '.')
Id.run do
  let mut path := mvs mz init R Mvs.1.natAbs
  let mut dir := R
  for move in Mvs.2 do
    let (rot, n) := move
    dir := rot + dir
    path := path ++ (mvs mz path.getLast! dir n.natAbs)
  return (path, dir)

def test := [ "        ...#",
              "        .#..",
              "        #...",
              "        ....",
              "...#.......#",
              "........#...",
              "..#....#....",
              "..........#.",
              "        ...#....",
              "        .....#..",
              "        .#......",
              "        ......#.",
              "",
              "10R5L5R10L4R5L5"]

def MvsTest : Int × List (String × Int) :=
let mvs := test.filter fun l => ! l.length == 0 && l.toList[0]!.isDigit
mvTurn' (parseNatDir mvs[0]!.toList)

#eval MvsTest

def mazeCTest (c : Char) : List String :=
let prem := test.filter fun l => ! l.length == 0 && ! l.toList[0]!.isDigit
prem.map fun z => z.replace " " (String.ofList [c])

def mazeTest : List String :=
let L := mazeCTest ' '
let lth := (L.map (String.length)).max?.get!
Id.run do
let mut toPrint := []
for li in [0:L.length] do
  let l := L[li]!
  let pad : String := String.ofList (List.replicate (lth - l.length) ' ')
  toPrint := toPrint ++ [l ++ pad]
return toPrint

#eval draw mazeTest

#eval do
  let Mvs := MvsTest
  let mz := mazeTest
  let path := run mz Mvs
  let last := path.1.getLast! + R + D -- `R` and `D` to account for counting from `0` or `1`
  let dirVal := match path.2 with | R => 0 | D => 1 | L => 2 | U => 3
  IO.println f!"last position: {last}, last dir: {path.2}\n{1000 * last.1 + 4 * last.2 + dirVal}"
  draw (change mz path.1)

def part1 (Mvs : Int × List (String × Int)) (mz: List String) : Int :=
let path := run mz Mvs
let last := path.1.getLast! + R + D -- `R` and `D` to account for counting from `0` or `1`
let dirVal := match path.2 with | R => 0 | D => 1 | L => 2 | U => 3
1000 * last.1 + 4 * last.2 + dirVal

#eval part1 MvsTest mazeTest -- == 6032
-- #eval return part1 (← Mvs') (← maze) -- == 76332

#eval do draw (← maze)

def lrBdryPosF (S : List String) : List ((Int × Int) × dirs) :=
List.flatten $ (List.range' 1 S.length).reverse.map
  fun i' => let i := i' - 1; let (l, r) := lrBdry S i; [((i, l), L), ((i,r-1), R)]

/-  The points with a negative coordinate get an absolute value from `change` and
show as pointing *inwards* even though they really point *outwards*. -/
#eval do  let test := true
          let mz ← if test then pure mazeTest else maze
          let bd := lrBdryPosF mz
          let bn := List.flatten $ bd.map fun x : (Int × Int) × dirs => [x.1, x.1 + x.2]
          IO.println bn
          draw (change mz bn)
          draw mz

def udBdryPosF (L : List String) : List ((Int × Int) × dirs) :=
List.flatten $ (List.range' 1 (L.map fun l => l.length).max?.get!).reverse.map
  fun i' => let i := i' - 1; let (u, d) := udBdry L i; [((u, i), U), ((d-1, i), D)]

/-  The points with a negative coordinate get an absolute value from `change` and
show as pointing *inwards* even though they really point *outwards*. -/
#eval do  let test := true
          let mz ← if test then pure mazeTest else maze
          let bd := udBdryPosF mz
          let bn := List.flatten $ bd.map fun x : (Int × Int) × dirs => [x.1, x.1 + x.2]
          IO.println bn
          draw (change mz bn)
          draw mz

def totBdryF (L : List String) : List ((Int × Int) × dirs) :=
udBdryPosF L ++ lrBdryPosF L

#eval do
  let mz := mazeTest
--  let mz := ← maze
  draw mz
  let bd := totBdryF mz
  IO.println s!"\nThe boundary is\n{bd}"
  IO.println "\nThe top-left corner '(0,8)' appears twice in the boundary, with different outward-pointing normals:"
  IO.println f!"{bd.filter (Prod.fst · == (0,8))}\n"
  return bd.eraseDups == bd

def dst (p q : Int × Int) : Nat := (p.1 - q.1).natAbs + (p.2 - q.2).natAbs

/-- The list of pairs `((l,d), (r,d'))`, where
* `l` is one step to the left of `r`,
* `l` is one step either above or below `r`,
* there is no point in `Ld` whose position has distance one from both `l` and `r`.

```
----      ----
|l.|  or  |.r|
|.r|      |l.|
----      ----
```
-/
def breaksF (Ld : List ((Int × Int) × dirs)) :
  List (((Int × Int) × dirs) × ((Int × Int) × dirs)) :=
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

def cornerF? (L : List ((Int × Int) × dirs)) (l : Int × Int) : Bool :=
2 ≤ (L.filter (Prod.fst · == l)).length

#eval do  let test := true
          let mz ← if test then pure mazeTest else maze
          draw mz
          let totB := totBdryF mz
          return [(8,14), (8,15)].map $ cornerF? totB

def dstF (p q : (Int × Int) × dirs) : Nat := dst p.1 q.1 + if p.2 == q.2 then 0 else 1

def oneScanF (L : List ((Int × Int) × dirs)) (v0 w0 : (Int × Int) × dirs) :
  List (((Int × Int) × dirs) × ((Int × Int) × dirs)) × List ((Int × Int) × dirs) :=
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

instance : Neg dirs where neg
  | U => D
  | D => U
  | L => R
  | R => L

def cubeCorrespondence (mz : List String) : List (((Int × Int) × dirs) × (Int × Int) × dirs) :=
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

#eval do  let test := false
          let mz ← if test then pure mazeTest else maze
--          draw mz
          let mut totB := totBdryF mz
          let bks := breaksF totB
          let mut fin := []
          for bk in bks do
            let (part, newB) := oneScanF totB (Prod.fst bk) (Prod.snd bk)
            totB := newB
            fin := fin ++ part
          dbg_trace fin == cubeCorrespondence mz
          let refin := ((fin.map fun x => [Prod.fst (Prod.fst x), Prod.fst (Prod.snd x)]).flatten)
          draw (change mz refin)

/--  If `(pos, dir)` is not on the extended boundary, move `pos` in the direction `dir`,
otherwise follow the cube correspondence. -/
def stepCube (mz : List (((Int × Int) × dirs) × (Int × Int) × dirs)) (v : (Int × Int) × dirs) : (Int × Int) × dirs :=
(mz.lookup v).getD (v.1 + v.2, v.2)

def mvCube (m : List String) (cc : List (((Int × Int) × dirs) × (Int × Int) × dirs)) (pos : (Int × Int) × dirs) :
    (Int × Int) × dirs :=
let cand@((x, y), _) := stepCube cc pos
if m[x.natAbs]!.toList[y.natAbs]! == '.' then cand else pos

def mvsCube (m : List String) (cc : List (((Int × Int) × dirs) × (Int × Int) × dirs)) (pos : (Int × Int) × dirs) :
    Nat → List ((Int × Int) × dirs)
  | 0     => [pos]
  | n + 1 => pos :: mvsCube m cc (mvCube m cc pos) n

def runCube (mz : List String) (cc : List (((Int × Int) × dirs) × (Int × Int) × dirs)) (Mvs : Int × List (String × Int)) :
    List ((Int × Int) × dirs) :=
let init : (Int × Int) × dirs := ((0, mz[0]!.toList.idxOf '.'), R)
Id.run do
let mut path := mvsCube mz cc init Mvs.1.natAbs
for (rot, n) in Mvs.2 do
  let (lastPos, lastDir) := path.getLast!
  let newDir := rot + lastDir
  path := path ++ (mvsCube mz cc (lastPos, newDir) n.natAbs)
return path

def part2 (Mvs : Int × List (String × Int)) (mz: List String) (verbose? : Bool := false) : IO Int := do
let path := runCube mz (cubeCorrespondence mz) Mvs
let (lastPos', lastDir) := path.getLast!
let lastPos := lastPos' + R + D -- `R` and `D` to account for counting from `0` or `1`
let dirVal := match lastDir with | R => 0 | D => 1 | L => 2 | U => 3
let ans := 1000 * lastPos.1 + 4 * lastPos.2 + dirVal
if verbose? then
  dbg_trace f!"last position: {lastPos}, last dir: {lastDir}\n"
  draw (change mz (path.map Prod.fst))
else IO.print ""
return ans

#eval part2 MvsTest mazeTest true-- == 5031

#eval do part2 (← Mvs') (← maze) -- == 144012 15.5s

#exit
def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##

end Day22
