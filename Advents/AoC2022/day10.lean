import Advents.Utils

namespace AoC2022_Day10

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day10" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "addx 15
addx -11
addx 6
addx -3
addx 5
addx -1
addx -8
addx 13
addx 4
noop
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx -35
addx 1
addx 24
addx -19
addx 1
addx 16
addx -11
noop
noop
addx 21
addx -15
noop
noop
addx -3
addx 9
addx 1
addx -3
addx 8
addx 1
addx 5
noop
noop
noop
noop
noop
addx -36
noop
addx 1
addx 7
noop
noop
noop
addx 2
addx 6
noop
noop
noop
noop
noop
addx 1
noop
noop
addx 7
addx 1
noop
addx -13
addx 13
addx 7
noop
addx 1
addx -33
noop
noop
noop
addx 2
noop
noop
noop
addx 8
noop
addx -1
addx 2
addx 1
noop
addx 17
addx -9
addx 1
addx 1
addx -3
addx 11
noop
noop
addx 1
noop
addx 1
noop
noop
addx -13
addx -19
addx 1
addx 3
addx 26
addx -30
addx 12
addx -1
addx 3
addx 1
noop
noop
noop
addx -9
addx 18
addx 1
addx 2
noop
noop
addx 9
noop
noop
noop
addx -1
addx 2
addx -37
addx 1
addx 3
noop
addx 15
addx -21
addx 22
addx -6
addx 1
noop
addx 2
addx 1
noop
addx -10
noop
noop
addx 20
addx 1
addx 2
addx 2
addx -6
addx -11
noop
noop
noop"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
The sum of two lists is the entry-wise sum, after padding the shorter list with `0`s at the end.
-/
local instance {α} [OfNat α 0] [Add α] : Add (List α) where
  add := fun l m =>
    if l.length < m.length then
      (l ++ List.replicate (m.length - l.length) 0).zipWith (· + ·) m
    else
      l.zipWith (· + ·) (m ++ List.replicate (l.length - m.length) 0)

/--
`toData is` converts the instructions `is` into the list of the changes to the register,
one for each cycle.
The `n`-th entry of the list is the amount by which the register changes at the start of the
`n + 1`-st cycle.
-/
def toData : List String → List Int
  | [] => []
  | "noop"::is => [0] ++ toData is
  | st::is => let ins := st.splitOn; let dat := [0, 0] ++ (toData is)
            [(0 : Int), 0, ins[1]!.toInt!] + dat

/--
`spriteC dat n` returns the value of the register during the `n`-th cycle,
where `dat` is the output of `toData`.
-/
def spriteC (dat : List Int) (n : Nat) : Int :=
  (dat.take n).sum + 1

#assert (List.range' 1 6).map (spriteC (toData ["noop", "addx 3", "addx -5"])) ==
  [1, 1, 1, 4, 4, -1]

/-- The product of an integer and a natural number, as an integer. -/
local instance : HMul Int Nat Int where
  hMul := fun z n => z * Int.ofNat n

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Int :=
  let dat := toData dat.toList
  let inds := (List.range' 1 6).reverse.map fun i => 20 + 40 * (6 - i)
  ((inds.map (spriteC dat)).zipWith (· * ·) inds).sum

#assert part1 atest == 13140

solve 1 13920

/-!
#  Question 2
-/

/--
`drawing dat` returns the rows of the picture drawn by the CRT, using `#` for the lit pixels.
Only the first 39 columns of each row are drawn.
-/
def drawing (dat : Array String) : Array String := Id.run do
  let dat := toData dat.toList
  let spriteP := (List.range' 1 dat.length).map (spriteC dat)
  let mut rows := #[]
  for i in [0:6] do
    let curSpr := spriteP.drop (i * 40)
    let vis? := (List.range' 1 39).map
      fun pos => ((pos - 1 - (curSpr[(pos - 1)]!)).natAbs ≤ 1 : Bool)
    let row := vis?.map fun px => if px then '#' else ' '
    rows := rows.push (row.foldl String.push "")
  return rows

#assert drawing atest == #[
  "##  ##  ##  ##  ##  ##  ##  ##  ##  ## ",
  "###   ###   ###   ###   ###   ###   ###",
  "####    ####    ####    ####    ####   ",
  "#####     #####     #####     #####    ",
  "######      ######      ######      ###",
  "#######       #######       #######    "]

/--
`glyphs rows` cuts the picture `rows` into the pictures of its letters.
Each letter is 4 pixels wide and consecutive letters are separated by a column of unlit pixels.
-/
def glyphs (rows : Array String) : List (List String) :=
  (List.range ((rows[0]!.length + 1) / 5)).map fun k =>
    rows.toList.map fun r => String.ofList ((r.toList.drop (5 * k)).take 4)

/--
`font` assigns to the picture of each capital letter that Advent of Code draws on a screen the
corresponding character.
These are the 18 letters `ABCEFGHIJKLOPRSUYZ`, below drawn side by side as on the CRT;
the shapes are the ones collected by the Python package `advent-of-code-ocr`.
-/
def font : List (List String × Char) :=
  (glyphs #[
    " ##  ###   ##  #### ####  ##  #  #  ###   ## #  # #     ##  ###  ###   ### #  # #    ####",
    "#  # #  # #  # #    #    #  # #  #   #     # # #  #    #  # #  # #  # #    #  # #       #",
    "#  # ###  #    ###  ###  #    ####   #     # ##   #    #  # #  # #  # #    #  #  # #   # ",
    "#### #  # #    #    #    # ## #  #   #     # # #  #    #  # ###  ###   ##  #  #   #   #  ",
    "#  # #  # #  # #    #    #  # #  #   #  #  # # #  #    #  # #    # #     # #  #   #  #   ",
    "#  # ###   ##  #### #     ### #  #  ###  ##  #  # ####  ##  #    #  # ###   ##    #  ####"]
  ).zip "ABCEFGHIJKLOPRSUYZ".toList

#assert font.length == 18

/--
`toLetters rows` reads the letters in the picture `rows`.
A letter that is not in `font` becomes `?`.
-/
def toLetters (rows : Array String) : String :=
  .ofList <| (glyphs rows).map fun g => (font.lookup g).getD '?'

/--
A `Screen` is the solution to part 2: the `letters` drawn by the CRT, together with the `picture`
from which they are read.
-/
structure Screen where
  /-- The letters read off `picture`. -/
  letters : String
  /-- The rows of the picture drawn by the CRT. -/
  picture : Array String
  deriving BEq

/-- A `Screen` is displayed as its letters, followed by its picture, one row per line. -/
instance : ToString Screen where
  toString s := "\n".intercalate (s.letters :: s.picture.toList)

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Screen :=
  let picture := drawing dat
  ⟨toLetters picture, picture⟩

solve 2 ⟨"EGLHBLFJ", #[
  "####  ##  #    #  # ###  #    ####   ##",
  "#    #  # #    #  # #  # #    #       #",
  "###  #    #    #### ###  #    ###     #",
  "#    # ## #    #  # #  # #    #       #",
  "#    #  # #    #  # #  # #    #    #  #",
  "####  ### #### #  # ###  #### #     ## "]⟩

end AoC2022_Day10
