import Advents.Utils

/-!
Copied from `AoC/dirs.lean`: the only parts of it that this file uses.
-/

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

namespace Day17

open dirs

def input : System.FilePath := ("Advents"/"AoC2022"/"day17" : System.FilePath).withExtension "input"

def padTo (m : List String) (n : Nat) : List String :=
m.map (fun row => row ++ String.ofList (List.replicate (n - row.length) '.'))

def draw (L : List String) : IO Unit :=
do
  let sep : String := "|1234567|"
  IO.println sep
  for li in [0:L.length] do
    let l := L[li]!
    let pad : String := String.ofList (List.replicate (7 - l.length) '.')
    let ls := (Nat.toDigits 10 li).foldl String.push " "
    let toPrint := ("|" ++ l ++ pad ++ "|")
       ++ ls
    IO.println toPrint
  IO.println "+-------+"
  IO.println sep

def toDirs : Char → dirs
  | '>' => R
  | '<' => L
  | _   => U

def genMoves : IO (Array dirs) :=
do
  let inp := (((((← IO.FS.readFile input).toList.filter (· ≠ '\n')).map toDirs).intersperse D).toArray.push D)
  return inp
def getMove : IO (Nat → dirs) :=
do
  let mvs := (← genMoves)
  return (fun n => mvs[n % 20182]!)
#eval return (← genMoves).size
def test := ">>><<><>><<<>><>>><<<>>><<<><<<>><>><<>>"

def genMovesT : Array dirs :=
--((test.toList.map toDirs).intersperse D).toArray.push D
#[R, D, R, D, R, D, L, D, L, D, R, D, L, D, R, D, R, D, L, D, L, D, L, D, R, D, R, D, L, D, R, D, R, D, R, D, L, D, L, D, L, D, R, D, R, D, R, D, L, D, L, D, L, D, R, D, L, D, L, D, L, D, R, D, R, D, L, D, R, D, R, D, L, D, L, D, R, D, R, D]

def testfun (n : Nat) : dirs := genMovesT[n % 80]!

def inpShapes : String := "####

.#.
###
.#.

..#
..#
###

#
#
#
#

##
##"

def shapes : List (List String) := (inpShapes.splitOn "\n\n").map (fun x => String.splitOn x "\n")

def conv (s t : List Char) (c : Char) : Char :=
let nos := List.range' 1 s.length
match nos.find? (fun x => s[x-1]! == c) with
  | some n => t[n-1]!
  | none   => '.'

def shapesN : List (List String) :=
Id.run do
  let mut newSh : List (List String):= []
  for i in [0:5] do
    newSh := newSh ++ [shapes[i]!.map (fun x => (String.ofList (x.toList.map (conv ['#'] [(Nat.toDigits 10 i)[0]!]))))]
  return newSh

def shCondOneLine (maze new : List Char) : (List Bool) :=
new.zipWith (fun x y => ! ((x == '.') || (y == '.'))) maze

def shCond (maze sh : List String) : List (List Bool) :=
sh.zipWith (fun x y => shCondOneLine (String.toList x) (String.toList y)) maze

def overlap (maze sh : List String) : Bool :=
((shCond sh maze).map List.or).or

def mvLeftB? (L : List String) : Bool :=
(L.map (fun l => (l == "" || l.toList[0]! == '.' : Bool))).and

def mvRightB? (L : List String) : Bool :=
(L.map (fun l => ((l.toList.drop 6).map (· == '.')).and)).and

def mvOne (s : List String) : dirs → List String
  | U => s ++ [""]
  | D => [""] ++ s
  | R => s.map (fun x => "." ++ x)
  | L => s.map (fun x => (x.drop 1).toString)

def mv (L : List String) (d : dirs) (n : Nat := 1) : List String :=
match n with
  | 0    => L
  | n + 1 => mv (mvOne L d) d n

def mergeOne : List Char → List Char → String
  | [], _        => ""
  | m, []        => String.ofList m
  | m::ms, c::cs => (if m == '.' then String.ofList [c] else String.ofList [m]) ++ mergeOne ms cs

def merge (m s : List String) : List String :=
m.zipWith (fun x y => mergeOne x.toList y.toList) s ++ m.drop (s.length)

def canMv? (m s : List String) (d : dirs) (n : Nat := 1) : Bool :=
match n, d with
  | 0, _     => true
  | n + 1, D => let news := mvOne s D;
    if overlap m news then false else canMv? m news D n
  | n + 1, L => let news := mvOne s L;
    if ! mvLeftB? s          then false else
    if overlap m news then false else canMv? m news L n
  | n + 1, R => let news := mvOne s R;
    if ! mvRightB? s         then false else
    if overlap m news then false else canMv? m news R n
  | _,     U => true

partial def game (myDirs : Nat → dirs) (ct : Nat) (m s : List String) (dbg : Bool := false) :
  IO ((List String) × Nat) :=
do
  let d := myDirs ct
  let (news, crashD?) := if canMv? m s d then (mv s d, false) else (s, d == D)
  if dbg then (let s := s; draw (merge m s)) else IO.print ""
  if dbg then IO.println f!"move: {d}\n" else IO.print ""
  if crashD? then return (merge m s, ct + 1) else game myDirs (ct + 1) m news dbg

def resetMaze (m : List String) : List String :=
Id.run do
  let mut r := 0
  while "......." == m[r]! do
    r := r + 1
  return m.drop r

def oneRock (Mvs : Nat → dirs) (m : List String) (shPos : Nat) (dbg : Bool := false) : IO (List String × Nat) :=
  let news := mv shapesN[shPos % 5]! R 2
  let newm := padTo (List.replicate (3 + news.length) ".") 7 ++ (resetMaze m)
  game Mvs 0 newm news dbg

def part1 : IO Nat :=
do
  let mut myF : Nat → dirs := ← getMove
  let mut maze := ["#######"]
  for sPos in [0:2022] do
    let (newmaze, newcount) := ← oneRock myF maze sPos
    myF := fun x => myF (x + newcount)
    maze := newmaze
  return (resetMaze maze).length - 1

--#eval part1  -- 3147

--/-
--  running the input

def maze1 := [
"..0000.",
"...3...",
"...3...",
"...32..",
"...32..",
"..222..",
"...1...",
"..111..",
"...1..2",
"..00002",
"....222",
".44..1.",
".44.111",
".44..1.",
".440000",
"3.44..."]

def q := (1000000000000 - 10) / 1710
def r := (1000000000000 - 10) % 1710
#eval (q, r)
#eval 2717 + (q-1) * 2620 + 1641 --(1722-19)
 -- increase from 10 (19) to 1080 (1722), starting from the 20024th step!

#eval 10^12 == (10 +            q*1710 + 1080)
--    10^12 == (10 + 1710 + (q-1)*1710 + 1080)
--             (2717      + (q-1)*2620 + conv(1080))
#eval 10 + 1710 + (q-1)*1710
--#exit
-- 1532163742820 too high
-- 1532163742815 too high
-- 1532163742802 wrong
-- 1532163742801 wrong
-- 1532163742800 wrong
-- 1532163742758

/-
at [0:10 + 0*1710]: height 19
at [0:10 + 1*1710]: height 2717
at [0:10 + 2*1710]: height 5337
-/
def maze2 := [
"..44...",
"..44...",
"..2....",
"..2....",
"2221...",
"..111..",
"...1...",
".0000..",
"...3...",
"...3...",
".4432..",
".4432..",
"..222..",
"....33.",
"..1.33.",
".111332"
]

#eval 40206-20024
#exit
#eval do  -- 3147
  let mut newcs := 0
--  let mut old := 0
--  let mut new := 0
  let mut latestShape := 0
  let mut myF : Nat → dirs := ← getMove
  let mut maze := --maze2
                  ["#######"]
  for sPos in [0:1720+1080] do --[20025+0:20025+1080] do
    latestShape := sPos
--    new := (resetMaze maze).length - 1
--    IO.println (new - old)
--    old := new
--    tots := (resetMaze maze).length - 1
--    difs := (resetMaze maze).length - 1 - difs
--    IO.println ((resetMaze maze).length - 1)
--    IO.println f!"{sPos}:"
    let (newmaze, newcount) := ← oneRock myF maze sPos
--    IO.println "\n"
    myF := fun x => myF (x + newcount)
--    if 100 ≤ newmaze.length then
--      maze := newmaze.take (newmaze.length - 50)
--      newcs := newcs + 50
--    else
    maze := newmaze
    newcs := newcs + newcount
--    if newcs % 20182 == 0 then dbg_trace newcs; draw (newmaze.take 30); break else continue
  IO.println f!"height: {(resetMaze maze).length - 1}"
  IO.println f!"latest shape: {latestShape}"
  IO.println f!"number of moves (chosen to be 20182): {newcs}"
--  IO.println maze.length
  draw ((resetMaze maze))
--/-

def newStart := 1
def shift := 1710

#eval ((1000000000000 - 11) / shift * 2620 + 11, (1000000000000 - 11) % shift, (1000000000000 / shift) * 2620)

#eval (1000000000000 % shift, 1000000000000 / shift, (1000000000000 / shift) * 2620)
#exit

#eval do  -- 3147
  let mut newcs := 0
  let mut latestShape := 0
  let mut myF : Nat → dirs := ← getMove
  let mut maze := maze1
  for sPos in [newStart:2022] do
    latestShape := sPos
    let (newmaze, newcount) := ← oneRock myF maze sPos
    myF := fun x => myF (x + newcount)
    maze := newmaze
    newcs := newcs + newcount
    if newcs % 20182 == 0 then dbg_trace newcs; draw (newmaze.take 30); break else continue
  IO.println f!"height: {(resetMaze maze).length - 1}"
  IO.println f!"latest shape: {latestShape}"
  IO.println f!"number of moves (chosen to be 20182): {newcs}"
  draw (resetMaze maze)
--  IO.println f!"lat shape: {latestShape}"
--  IO.println newcs
#eval do  -- 3147
  let mut newcs := 0
  let mut latestShape := 0
  let mut myF : Nat → dirs := ← getMove
  let mut maze := maze1
  for sPos in [shift+1:shift+1711] do
    latestShape := sPos
    let (newmaze, newcount) := ← oneRock myF maze sPos
    myF := fun x => myF (x + newcount)
    maze := newmaze
    newcs := newcs + newcount
    if newcs % 20182 == 0 then dbg_trace newcs; draw (newmaze.take 30); break else continue
  IO.println f!"height: {(resetMaze maze).length - 1}"
  IO.println f!"latest shape: {latestShape}"
  IO.println f!"number of moves (chosen to be 20182): {newcs}"
--  draw (resetMaze maze)



#exit

  20182         20182
  |1234567|     |1234567|
  |.......| 0   |.......| 0
  |.......| 1   |.......| 1
  |.......| 2   |.......| 2
  |..0000.| 3   |..0000.| 3
  |...3...| 4   |...3...| 4
  |...3...| 5   |...3...| 5
  |...32..| 6   |...32..| 6
  |...32..| 7   |...32..| 7
  |..222..| 8   |..222..| 8
  |...1...| 9   |...1...| 9
  |..111..| 10  |..111..| 10
  |...1..2| 11  |...1..2| 11
  |..00002| 12  |..00002| 12
  |....222| 13  |....222| 13
  |.44..1.| 14  |.44..1.| 14
  |.44.111| 15  |.44.111| 15
  |.44..1.| 16  |.44..1.| 16
  |.440000| 17  |.440000| 17
  |3.44...| 18  |3.44...| 18
  |3.44...| 19  |3.44...| 19
  |3.2....| 20  |3.2....| 20
  |3.2....| 21  |3.2....| 21
  |2221...| 22  |2221...| 22
  |..111..| 23  |..111..| 23
  |...1...| 24  |...1...| 24
  |.0000..| 25  |.0000..| 25
  |...3...| 26  |...3...| 26
  |...3...| 27  |...3...| 27
  |.4432..| 28  |.4432..| 28
  |.4432..| 29  |.4432..| 29
  +-------+
  |1234567|
height: 2732
latest shape: 1730
number of moves (chosen to be 20182): 20182

  3147          46
  23730         23730
  |1234567|     |1234567|
  |....1..| 0   |....1..| 0
  |...111.| 1   |...111.| 1
  |....1..| 2   |....1..| 2
  |..0000.| 3   |..0000.| 3
  |..3....| 4   |..3....| 4
  |..3....| 5   |..3....| 5
  |..3....| 6   |..3....| 6
  |..3....| 7   |..3....| 7
  |..2....| 8   |..2....| 8
  |..2....| 9   |..2....| 9
  |2221.44| 10  |2221.44| 10
  |..11144| 11  |..11144| 11
  |...144.| 12  |...144.| 12
  |....44.| 13  |....44.| 13
  |....2..| 14  |....2..| 14
  |00002..| 15  |00002..| 15
  |..222..| 16  |..222..| 16
  |..3..1.| 17  |..3..1.| 17
  |..3.111| 18  |..3.111| 18
  |.33..1.| 19  |.33..1.| 19
  |.330000| 20  |.330000| 20
  |.3244..| 21  |.3244..| 21
  |.3244..| 22  |.3244..| 22
  |2221...| 23  |2221...| 23
  |..111..| 24  |..111..| 24
  |...1...| 25  |...1...| 25
  |0000...| 26  |0000...| 26
  |..44...| 27  |..44...| 27
  |..44...| 28  |..44...| 28
  |..2....| 29  |..2....| 29
  |..2....| 30  |..2....| 30
  |222.3..| 31  |222.3..| 31
  |..1.3..| 32  |..1.3..| 32
  |.1113..| 33  |.1113..| 33
  |..1.3..| 34  |..1.3..| 34
  |..0000.| 35  |..0000.| 35

  20192
  |1234567|
  |.......| 0
  |.......| 1
  |.......| 2
  |.......| 3
  |.1.....| 4
  |111....| 5
  |.10000.| 6
  |...3...| 7
  |...3...| 8
  |...32..| 9
  |...32..| 10
  |..222..| 11
  |...1...| 12
  |..111..| 13
  |...1..2| 14
  |..00002| 15
  |....222| 16
  |.44..1.| 17
  |.44.111| 18
  |.44..1.| 19
  |.440000| 20
  |3.44...| 21
  |3.44...| 22
  |3.2....| 23
  |3.2....| 24
  |2221...| 25
  |..111..| 26
  |...1...| 27
  |.0000..| 28
  |...3...| 29
  +-------+
  |1234567|
  3147
  3538


  19
  |1234567|
  |..##...| 0
  |..##...| 1
  |..#....| 2
  |..#....| 3
  |..#.#..| 4
  |..#.#..| 5
  |..###..| 6
  |..#....| 7
  |.###...| 8
  |..#####| 9
  |..##...| 10
  |..##...| 11
  |..#..#.| 12
  |..#..#.| 13
  |..####.| 14
  |..##...| 15
  |..###..| 16
  |...#...| 17
  |####...| 18
  |#######| 19
  +-------+
  |1234567|

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##
-/

end Day17
