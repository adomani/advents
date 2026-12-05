import Advents.AoC2022.day12
import Advents.AoC2022.day14
import Advents.AoC2022.day17
import Advents.AoC2022.day18
import Advents.AoC2022.day22
import Advents.AoC2022.day24

/-!
#  Drawings for 2022

Pictures of some of the puzzles of 2022, drawn with the functions of the solutions.
Each picture is printed by an `#eval` and `#guard_msgs` checks it against the picture written
above it, so the pictures in this file are the ones that the code draws.

Except for day 17, the pictures use `draw` from `Advents.Utils`, which numbers the rows and the
columns.
-/

open Std

namespace AoC2022_Day12

/--
`drawPath dat stops` returns the heightmap `dat` with the path through `stops`, as found by
`totPath`: each position of the path, except the last one, shows the arrow towards the next one.
-/
def drawPath (dat : Array String) (stops : List pos) : Array String := Id.run do
  let path := (totPath (dat.toList.map String.toList) stops).eraseDups
  let mut rows := dat.map (·.toList.toArray)
  for (p, q) in path.zip path.tail do
    rows := rows.modify p.1.toNat (·.set! p.2.toNat ((toString (toDir (q - p))).front))
  return rows.map (String.ofList ·.toList)

-- The path of part 1 on the example.
/--
info: __01234567_
0|Sab↓←←←←|
1|→↓c↓↓←←↑|
2|a→↓↓zE↑↑|
3|ac↓→→→↑↑|
4|ab→→→→→↑|
¯¯01234567¯
-/
#guard_msgs in
#eval draw (drawPath atest part1ShortestTest)

-- The path of part 1 on the input.
/--
info: ___0123456789012345678901234567890123456789012345678901234567890123456_
 0|abaaaaacaaaacccccccccaaaaaaccccccccccccccccccccccccccccccccccaaaaaa|
 1|abaaaaacaaaaccccaaaaaaaaaaccccccc→→→→→→→→→→→→↓cccccccccccccccaaaaaa|
 2|abaaacccaaaaccccaaaaaaaaaaacccaac↑cccccccccaa↓ccccccccccccccccaaaaa|
 3|abaaaacccaacccccaaaaaaaaaaaaaaaaa↑cccccccccca↓ccccccccccccccccccaaa|
 4|abacaacccccccccccaaaaaaaaaaaaaaaa↑cccccccccaa→→↓ccccccccccccccccaaa|
 5|abcccacccccccccccaaaaaaaccaaaaaaa↑cccccccccclll→→↓ccacccccccccccaac|
 6|abccccccccccccccccaaaaaccccccc→→→↑cccccccclllllll→↓cccccccccccccccc|
 7|abaaacccccccccccccaaaaaccccccc↑ccccccccaa→→→→→→↓ll→↓cccccccaacccccc|
 8|abaaacccccccccccacccaaaccccccc↑cccccccca→↑klppp→↓ll→↓ddaaacaacccccc|
 9|abaaacccaaacccccaacaaacccccccc↑cccccccc→↑kkppppp→↓ll→↓dddaaaacccccc|
10|abaacccaaaacccccaaaaaccccccccc↑ccccccc→↑kk→→→→→↓p→↓mm→→↓dddaaaacccc|
11|abaaaccaaaaccccccaaaaaacaaaccc↑cccccc→↑kk→↑puuu→↓p→↓mmm→→↓ddaaacccc|
12|abaaacccaaaccccaaaaaaaacaaaacc↑cccc→→↑kk→↑puuuuu→↓q→↓mmmm→→↓ddacccc|
13|abcccccccccccccaaaaaaaacaaaacc↑cc→→↑kkk→↑pp→→→↓uu↓qq→→→↓mmm→↓ddcccc|
14|abccccccccccccccccaaccccaaaccc↑j→↑jk→→→↑oo→↑ux→↓u→↓qqqq→→↓mm↓decccc|
15|abacaaccccccccccccaa→→→→→→→→→→↑j↑jj→↑oooo→↑uxxx→↓v→→→↓qqq↓mm↓eecccc|
16|abaaaacccccccacccacc↑cccccccccjj↑jo↑ot→→→↑uuxxxy↓vvvv→→↓q↓mm↓eecccc|
17|abaaaaacccccaaacaaac↑cccccccccjj↑oo↑ot↑uuuuuxxyy→→→→↓vv↓q↓nn↓eecccc|
18|abaaaaaccaaaaaaaaaac↑ccccccaccjj↑oo↑tt↑txxxxxxyyyyyy↓vv↓q↓nn↓eecccc|
19|abaaaccccaaaaaaaaaac↑cccccaaccjj↑oo↑tt↑xxxxxxxyyyyyy↓vq↓q↓nn↓eecccc|
20|S↓caaccccaaaaaaaaaac↑ccaaaaacajj↑nn↑tt↑xxxxEzzzyyyyv↓vr↓q↓nn↓eccccc|
21|a↓cccccccaaaaaaaaaaa↑ccaaaaaaaaj↑←n↑←t↑←xx→→↑yyyyvv↓←r↓←n↓ne↓eccccc|
22|a↓cccccccaaaaaaaaaaa↑ccccaaaaccjj↑nn↑←t↑tt↑xyyyyywv↓r↓←nn↓ee↓cccccc|
23|a↓cccccccccaaaaaacca↑cccaaaaaccci↑←nn↑←↑tx↑yyyyyyyw↓r↓nn↓←e↓←cccccc|
24|a↓ccccccccccccaaa→→→↑cccaacaaaccci↑←nn↑↑tx↑yywwyyyw↓r↓nn↓ff↓ccccccc|
25|a↓ccccccccccccaaa↑ccccccaccaaacccii↑nn↑↑tw↑←←←←←←←←←r↓rn↓ff↓ccccccc|
26|a→→→→→→→→→→→→→→→→↑cccccccccccccccii↑nn↑↑twwwwsswwwwwr↓rn↓ff↓ccccccc|
27|abaaaccaaccccccccccccccccccccccccci↑nn↑↑tswwwssswwwwr↓ro↓ff↓acccccc|
28|abaaccaaaaaacccccccccccccccccaaacci↑nn↑↑←←←←←←←←←←←←←←oo↓ff↓acccccc|
29|abaccccaaaaacccccccaaacccccccaaaaci↑nn↑ssssssmmssssrrroo↓f↓←acccccc|
30|abaacaaaaaaacccccccaaaaccccccaaaaci↑←n↑←←ssmmmmmoosrooo↓←f↓aaaacccc|
31|abaaaaaaaaaaaccccccaaaaccccccaaaccii↑mmm↑←←←←←←←←←←←←←←←ff↓aaaacccc|
32|abcaaaaaaaaaaccccccaaaacccccccccccci↑hmmmmmmmhggoooooooff↓←aaaccccc|
33|abcccccaaacaccccccccaaccccccccccccch↑←←←←←←←←←←←←←←←←←←←←←aaacccccc|
34|abaccccaacccccccccccaaaccccccccccccchhhhhhhhhhgggggggggggcaaacccccc|
35|abaaaccccaccccccccccaaaacccaacccccccchhhhhhhaaaaaggggggcccccccccccc|
36|abaaaccccaaacaaaccccaaaacaaaacccccccccccccccaaaacccccccccccccccaaac|
37|abaacccccaaaaaaaccccaaaaaaaaacccccccccccccccaaacccccccccccccccccaaa|
38|abaaaccccaaaaaaccccaaaaaaaaccccccccccccccccccaacccccccccccccccccaaa|
39|abccccccaaaaaaaaaaaaaaaaaaacccccccccccccccccaaccccccccccccccccaaaaa|
40|abcccccaaaaaaaaaaaaaaaaaaaaacccccccccccccccccccccccccccccccccaaaaaa|
¯¯¯0123456789012345678901234567890123456789012345678901234567890123456¯
-/
#guard_msgs in
#eval do draw (drawPath (← IO.FS.lines input) part1Shortest)

end AoC2022_Day12

namespace AoC2022_Day14

/--
`drawSand rocks sand` returns the picture of the rocks `rocks` (`#`), of the grains of sand at
rest `sand` (`o`) and of the source of the sand (`+`), if no grain covers it, in the smallest
rectangle containing all of them.
-/
def drawSand (rocks sand : HashSet pos) : Array String :=
  let all := rocks.toList ++ sand.toList ++ [(500, 0)]
  let (xs, ys) := (all.map Prod.fst, all.map Prod.snd)
  let (x0, x1, y0, y1) := (xs.min?.get!, xs.max?.get!, ys.min?.get!, ys.max?.get!)
  (List.range (y1 - y0 + 1).toNat).toArray.map fun (j : Nat) =>
    String.ofList <| (List.range (x1 - x0 + 1).toNat).map fun (i : Nat) =>
      let p : pos := (x0 + i, y0 + j)
      if sand.contains p then 'o' else if rocks.contains p then '#'
      else if p == (500, 0) then '+' else '.'

/--
`sandWithFloor dat` returns the positions of the grains of sand at rest at the end of part 2:
the positions that `reachLine` reaches, row by row, down to the row above the floor.
-/
def sandWithFloor (dat : Array String) : HashSet pos := Id.run do
  let inp := getRocks dat
  let rocks : HashSet pos := .ofArray inp
  let mut line := [(500, 0)]
  let mut sand : HashSet pos := .ofList line
  for _ in [0:yMax inp + 1] do
    line := reachLine rocks line
    sand := sand.insertMany line
  return sand

#assert (sandWithFloor atest).size == part2 atest

/--
`drawSandWithFloor dat` returns the picture of part 2: the rocks, the floor and the grains of
sand at rest.
-/
def drawSandWithFloor (dat : Array String) : Array String :=
  let inp := getRocks dat
  let sand := sandWithFloor dat
  let xs := sand.toList.map Prod.fst
  let floor := (List.range ((xs.max?.get! - xs.min?.get! + 3).toNat)).map fun (i : Nat) =>
    ((xs.min?.get! - 1 + i, yMax inp + 2) : pos)
  drawSand (HashSet.ofArray inp |>.insertMany floor) sand

-- The sand at rest at the end of part 1 on the example.
/--
info: ___0123456789_
 0|......+...|
 1|..........|
 2|......o...|
 3|.....ooo..|
 4|....#ooo##|
 5|...o#ooo#.|
 6|..###ooo#.|
 7|....oooo#.|
 8|.o.ooooo#.|
 9|#########.|
¯¯¯0123456789¯
-/
#guard_msgs in
#eval draw (drawSand (.ofArray (getRocks atest)) (sandAtRest atest))

-- The sand at rest at the end of part 2 on the example.
/--
info: ___01234567890123456789012_
 0|...........o...........|
 1|..........ooo..........|
 2|.........ooooo.........|
 3|........ooooooo........|
 4|.......oo#ooo##o.......|
 5|......ooo#ooo#ooo......|
 6|.....oo###ooo#oooo.....|
 7|....oooo.oooo#ooooo....|
 8|...oooooooooo#oooooo...|
 9|..ooo#########ooooooo..|
10|.ooooo.......ooooooooo.|
11|#######################|
¯¯¯01234567890123456789012¯
-/
#guard_msgs in
#eval draw (drawSandWithFloor atest)

-- The sand at rest at the end of part 1 on the input.
/--
info: ____0123456789012345678901234567890123456789012345678901234567890_
  0|........................................................+....|
  1|.............................................................|
  2|.............................................................|
  3|.............................................................|
  4|.............................................................|
  5|.............................................................|
  6|.............................................................|
  7|.............................................................|
  8|.............................................................|
  9|.............................................................|
 10|.............................................................|
 11|.............................................................|
 12|.............................................................|
 13|........................................................o....|
 14|.......................................................ooo#..|
 15|......................................................#ooo#..|
 16|.....................................................o#o#o#..|
 17|....................................................oo#o#o#.#|
 18|...................................................o#o#o#o#.#|
 19|..................................................oo#o#o#o#.#|
 20|.................................................ooo#o#o#o#.#|
 21|................................................oooo#o#o#o#.#|
 22|...............................................ooo#o#o#o#o#.#|
 23|..............................................oooo###########|
 24|.............................................oooooo..........|
 25|............................................oooooooo.........|
 26|...........................................o#o#o#o#oo...#....|
 27|..........................................oo#o#o#o#ooo..#....|
 28|.........................................ooo#o#o#o#o#oo.#....|
 29|........................................oooo#o#o#o#o#ooo#....|
 30|.......................................ooooo#o#o#o#o#ooo#....|
 31|......................................oo#o#o#o#o#o#o#ooo#....|
 32|.....................................ooo#o#o#o#o#o#o#ooo#....|
 33|....................................oooo#o#o#o#o#o#o#o#o#....|
 34|...................................ooooo#o#o#o#o#o#o#o#o#....|
 35|..................................oooooo#o#o#o#o#o#o#o#o#....|
 36|.................................ooooooo#################....|
 37|................................ooooooooo....................|
 38|...............................ooooooooooo...................|
 39|..............................ooooooooooooo..................|
 40|.............................#oooooooooooooo...#.............|
 41|.............................###################.............|
 42|............................o................................|
 43|...........................ooo...............................|
 44|..........................#####..............................|
 45|.........................o...................................|
 46|........................ooo..................................|
 47|.......................#####.#####...........................|
 48|.....................oo......................................|
 49|....................oooo.....................................|
 50|...................o#####.#####.#####........................|
 51|..................ooo........................................|
 52|.................ooooo.......................................|
 53|................o#####o......................................|
 54|...............ooo...ooo.....................................|
 55|..............#####.#####o...................................|
 56|........................ooo..................................|
 57|...........#####.#####.#####.................................|
 58|.............................................................|
 59|.............................................................|
 60|.............................................................|
 61|.............................................................|
 62|.............................................................|
 63|...........................oo................................|
 64|..........................ooo#...............................|
 65|.........................oooo#...............................|
 66|........................ooooo#...............................|
 67|.......................oooooo#...............................|
 68|......................ooooo#o#...............................|
 69|.....................oooo#o#o#o..............................|
 70|....................ooooo#####oo.............................|
 71|...................ooooooo...oooo............................|
 72|................#.ooooooooo.ooooo#...........................|
 73|................##################o..........................|
 74|.................................ooo.........................|
 75|................................ooooo........................|
 76|...............................#oooo#o.......................|
 77|...............................#oooo#oo......................|
 78|...............................#oooo#ooo.....................|
 79|...............................#oooo#oooo....................|
 80|..............................##oooo######...................|
 81|..............................#oooooo....#...................|
 82|..............................#ooooooo...#...................|
 83|..............................#oooooooo..#...................|
 84|..............................#ooooooooo.#...................|
 85|..............................#oooooooooo#...................|
 86|..............................############...................|
 87|.............................................................|
 88|.........................................oo..................|
 89|........................................#oo#.................|
 90|........................................#oo#.................|
 91|........................................#oo#o................|
 92|......................................###oo###...............|
 93|......................................#.oooo.#...............|
 94|......................................#oooooo#...............|
 95|......................................#oooooo#...............|
 96|......................................#oooooo#...............|
 97|......................................#oooooo#...............|
 98|......................................#oooooo#...............|
 99|......................................#oooooo#...............|
100|......................................########...............|
101|..............................................o..............|
102|.............................................ooo.............|
103|............................................#oooo#...........|
104|...........................................o#oooo#...........|
105|..........................................oo#oooo#...........|
106|.........................................ooo#oooo#...........|
107|........................................ooo##oooo##..........|
108|.......................................oooo#oooooo#..........|
109|......................................ooooo#oooooo#..........|
110|.....................................oooooo#oooooo#..........|
111|....................................ooooooo########..........|
112|...................................ooooooooo.................|
113|..................................ooooooooooo................|
114|.................................ooooooooooooo....#..........|
115|................................oo#################..........|
116|...............................oooo..........................|
117|..............................oooooo.........................|
118|.............................oooooooo........................|
119|............................#ooooooo#o.......................|
120|............................#########oo......................|
121|....................................oooo.....................|
122|...................................oooooo....................|
123|............................#.....#ooooooo#..................|
124|............................#.....#ooooooo#..................|
125|............................#.....#ooooooo#.#................|
126|............................#.....#ooooooo#.#................|
127|............................#.....#ooooooo#.#................|
128|............................#.....#ooooooo#.#................|
129|............................#.....#ooooooo#.#................|
130|............................#.....#o#ooooo#.#................|
131|...........................o#.#...#o#o#ooo#.#................|
132|..........................oo#.#.#.#o#o#o#o#.#................|
133|.........................ooo#################................|
134|........................ooooo................................|
135|.......................ooooooo...............................|
136|......................oooo#ooo#..............................|
137|.....................ooooo#ooo#..............................|
138|....................#######ooo#######........................|
139|....................#.....ooooo.....#........................|
140|....................#....ooooooo....#........................|
141|....................#...ooooooooo...#........................|
142|....................#..ooooooooooo..#........................|
143|...................o#.ooooooooooooo.#........................|
144|..................oo#ooooooooooooooo#........................|
145|.................ooo#################........................|
146|................ooooo........................................|
147|...............ooooooo.......................................|
148|..............oo######o......................................|
149|.............oooo....ooo.....................................|
150|............o######.######...................................|
151|...........ooo...............................................|
152|..........######.######.######...............................|
153|........oo...................................................|
154|.......oooo..................................................|
155|......######.................................................|
156|............o................................................|
157|...........ooo...............................................|
158|...######.######.............................................|
159|.........o...................................................|
160|........ooo..................................................|
161|######.######.######.........................................|
¯¯¯¯0123456789012345678901234567890123456789012345678901234567890¯
-/
#guard_msgs in
#eval do
  let dat ← IO.FS.lines input
  draw (drawSand (.ofArray (getRocks dat)) (sandAtRest dat))

end AoC2022_Day14

namespace AoC2022_Day17

/--
`drawTower rows` prints the rows `rows` of the chamber between its walls.
As in `chamber`, each rock is drawn with the index, from `0` to `4`, of its shape in `shapesN`.
If `floor?` is `true`, then the last row is the floor, and it is drawn as `+-------+`.
-/
def drawTower (rows : List String) (floor? : Bool := true) : IO Unit := do
  for r in if floor? then rows.dropLast else rows do
    IO.println s!"|{r}|"
  if floor? then IO.println "+-------+"

-- The tower after 10 rocks on the example.
/--
info: |....3..|
|....3..|
|....32.|
|44..32.|
|441222.|
|.111...|
|..1....|
|.0000..|
|....44.|
|....44.|
|....3..|
|..2.3..|
|..2.3..|
|22213..|
|..111..|
|...1...|
|..0000.|
+-------+
-/
#guard_msgs in
#eval drawTower (chamber test 10)

-- The top 20 rows of the tower after 2022 rocks on the input.
/--
info: |....1..|
|...111.|
|....1..|
|..0000.|
|..3....|
|..3....|
|..3....|
|..3....|
|..2....|
|..2....|
|2221.44|
|..11144|
|...144.|
|....44.|
|....2..|
|00002..|
|..222..|
|..3..1.|
|..3.111|
|.33..1.|
-/
#guard_msgs in
#eval do drawTower ((chamber (← IO.FS.readFile input) 2022).take 20) false

end AoC2022_Day17

namespace AoC2022_Day18

/--
`drawSlices dat xs ny nz` returns, for each `x` in `xs`, the slice of the droplet `dat` with
first coordinate `x`: its rows are the second coordinates in `[0, ny)` and its columns are the
third coordinates in `[0, nz)`.
A cube of lava is `#`, a cube of air outside the droplet is `.` and a cube of air trapped inside
the droplet is `o`.
-/
def drawSlices (dat : Array String) (xs : List Nat) (ny nz : Nat) : List (Nat × Array String) :=
  let lava : HashSet V := .ofArray (cubes dat)
  let out := outCubes lava
  xs.map fun x => (x, (List.range ny).toArray.map fun (y : Nat) =>
    String.ofList <| (List.range nz).map fun (z : Nat) =>
      let c : V := ((x : Int), (y : Int), (z : Int))
      if lava.contains c then '#' else if out.contains c then '.' else 'o')

/-- `printSlices sl` prints the slices `sl` produced by `drawSlices`, with their `x`. -/
def printSlices (sl : List (Nat × Array String)) : IO Unit := do
  for (x, pic) in sl do
    IO.println s!"x = {x}"
    draw pic

-- The three slices of the droplet of the example: the cube `2,2,5` is trapped inside it.
/--
info: x = 1
__01234567_
0|........|
1|........|
2|..#..#..|
3|........|
4|........|
¯¯01234567¯

x = 2
__01234567_
0|........|
1|..#..#..|
2|.####o#.|
3|..#..#..|
4|........|
¯¯01234567¯

x = 3
__01234567_
0|........|
1|........|
2|..#..#..|
3|........|
4|........|
¯¯01234567¯
-/
#guard_msgs in
#eval printSlices (drawSlices atest [1, 2, 3] 5 8)

-- Some slices of the droplet of the input, which contains a large hollow region.
/--
info: x = 3
___0123456789012345678901_
 0|......................|
 1|......................|
 2|......................|
 3|......................|
 4|............#.........|
 5|......#.########......|
 6|.......########.......|
 7|.....############.....|
 8|.....############.....|
 9|....#############.....|
10|....#o######o##o###...|
11|.....#.##o#o######....|
12|.....###oo#######.....|
13|.....###########......|
14|.....############.....|
15|......##########......|
16|.......#.######.......|
17|........#.#.#.#.......|
18|...........#..........|
19|......................|
20|......................|
21|......................|
¯¯¯0123456789012345678901¯

x = 7
___0123456789012345678901_
 0|......................|
 1|..........#.#.........|
 2|.......#######........|
 3|.....#########.#......|
 4|....######oo#####.....|
 5|..####o#oooooo#####...|
 6|..#####oooooo#o####...|
 7|...##oooooooooooo##...|
 8|....###ooooooooooo#...|
 9|.####oooooooooooo###..|
10|..##oooooooooooooo##..|
11|..##ooooooooooooo####.|
12|..###ooo#oooooooo####.|
13|..###ooooooooooo#####.|
14|...###o#oooooooo###...|
15|...#####oooooooo##....|
16|.....######o##o####...|
17|....##o##########.....|
18|.....####o#######.....|
19|.......#o###.###......|
20|........#.............|
21|......................|
¯¯¯0123456789012345678901¯

x = 11
___0123456789012345678901_
 0|......................|
 1|........#####.........|
 2|......##########......|
 3|....########o####.....|
 4|..######oooo###o##....|
 5|...#ooooooooooo#####..|
 6|..####oooooooooo####..|
 7|..###ooooooooooo#oo##.|
 8|.###ooooooooooooo####.|
 9|.####oooooooooooooo##.|
10|.##oooooooooooooooo#..|
11|..###oooooooooooo####.|
12|.###oooooooooooooo###.|
13|.####oooooooooooo####.|
14|.####ooooooooooooo###.|
15|..####oooooooooo####..|
16|...######oooooo#####..|
17|...######o##o##o##....|
18|....####o########.....|
19|.......##########.....|
20|.....#..##..#.........|
21|......................|
¯¯¯0123456789012345678901¯

x = 15
___0123456789012345678901_
 0|......................|
 1|......................|
 2|.......##.##..........|
 3|......###########.....|
 4|.....############.....|
 5|....###o##oo#o####....|
 6|..#####ooo#o#o####....|
 7|..####o#oo##o#o####...|
 8|..#####oooooo#oo###...|
 9|..####ooooooooo#####..|
10|..####ooooooooooo####.|
11|..####oooooooooo####..|
12|...#####ooooooooo###..|
13|..######ooooooo#####..|
14|...##o##oo#o#oo####...|
15|...######oooooo####...|
16|...##o######oo####....|
17|....##############....|
18|.......##########.....|
19|.........#####........|
20|........#.............|
21|......................|
¯¯¯0123456789012345678901¯

x = 19
___0123456789012345678901_
 0|......................|
 1|......................|
 2|......................|
 3|......................|
 4|......................|
 5|.........#............|
 6|.......#####.#........|
 7|......##########......|
 8|......#######.#.......|
 9|.......########.......|
10|......##########......|
11|.....###########......|
12|......###########.....|
13|.....##.#######.......|
14|......##.#######......|
15|........##.###........|
16|..........##..........|
17|......................|
18|......................|
19|......................|
20|......................|
21|......................|
¯¯¯0123456789012345678901¯
-/
#guard_msgs in
#eval do printSlices (drawSlices (← IO.FS.lines input) [3, 7, 11, 15, 19] 22 22)

end AoC2022_Day18

namespace AoC2022_Day22

/--
`drawPath mz path` returns the map `mz` with the positions of `path`: each position shows the
arrow of its direction the last time that the path visits it.
-/
def drawPath (mz : List String) (path : List (pos × dir)) : Array String := Id.run do
  let mut rows := mz.toArray.map (·.toList.toArray)
  for (p, d) in path do
    rows := rows.modify p.1.toNat (·.set! p.2.toNat (toString d).front)
  return rows.map (String.ofList ·.toList)

-- The path of part 1 on the example.
/--
info: ___0123456789012345_
 0|        →→↓#    |
 1|        .#↓.    |
 2|        #.↓.    |
 3|        ..↓.    |
 4|...#...↓..↓#    |
 5|→→→↓...→#.→→    |
 6|..#↓...#....    |
 7|...→→→→↓..#.    |
 8|        ...#....|
 9|        .....#..|
10|        .#......|
11|        ......#.|
¯¯¯0123456789012345¯
-/
#guard_msgs in
#eval draw (drawPath (maze atest) (run (maze atest) (getMvs atest)))

-- The path of part 2 on the example: the map is folded into a cube.
/--
info: ___0123456789012345_
 0|        →→↓#    |
 1|        .#↓.    |
 2|        #.↓.    |
 3|        ..↓.    |
 4|...#..↑...↓#    |
 5|.→→→→→↑.#.→→    |
 6|.↑#....#....    |
 7|.↑........#.    |
 8|        ...#..↓.|
 9|        .....#↓.|
10|        .#↓←←←←.|
11|        ..↓...#.|
¯¯¯0123456789012345¯
-/
#guard_msgs in
#eval draw <|
  drawPath (maze atest) (runCube (maze atest) (cubeCorrespondence (maze atest)) (getMvs atest))

end AoC2022_Day22

namespace AoC2022_Day24

/--
`valleyAt dat t` returns the valley `dat` at minute `t`.
Inside the walls, a position with no blizzard is `.`, a position with one blizzard shows its
direction and a position with more than one blizzard shows their number.
-/
def valleyAt (dat : Array String) (t : Nat) : Array String :=
  let masks := maskInner' dat.toList
  dat.mapIdx fun i row => String.ofList <| row.toList.mapIdx fun j c =>
    if i == 0 || i + 1 == dat.size || j == 0 || j + 1 == row.length then c else
    match (masks.blizAt t (i - 1, j - 1)).filter (· != '.') with
      | [] => '.'
      | [b] => b
      | bs => Char.ofNat (48 + bs.length)

-- The valley of the example at minutes 0 to 3.
/--
info: Minute 0
__01234567_
0|#.######|
1|#>>.<^<#|
2|#.<..<<#|
3|#>v.><>#|
4|#<^v^^>#|
5|######.#|
¯¯01234567¯

Minute 1
__01234567_
0|#.######|
1|#.>3.<.#|
2|#<..<<.#|
3|#>2.22.#|
4|#>v..^<#|
5|######.#|
¯¯01234567¯

Minute 2
__01234567_
0|#.######|
1|#.2>2..#|
2|#.^22^<#|
3|#.>2.^>#|
4|#.>..<.#|
5|######.#|
¯¯01234567¯

Minute 3
__01234567_
0|#.######|
1|#<^<22.#|
2|#.2<.2.#|
3|#><2>..#|
4|#..><..#|
5|######.#|
¯¯01234567¯
-/
#guard_msgs in
#eval do
  for t in [0:4] do
    IO.println s!"Minute {t}"
    draw (valleyAt atest t)

-- The valley of the input at minute `240`, when the expedition reaches the exit.
/--
info: ___012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901_
 0|#.####################################################################################################|
 1|#...^v.v..><v.>v<.....^>....>2v..^^2.>.<2.3^v22..v22.22<.v>2.<^.2.<222>.v>.>32.v^233v^.2.v2.v>>..>>2>#|
 2|#.^.>.>23^..2..v.^^2...3.>...^<vv.<22.2^32...v<>2^....<2v.<.....<>...<^2<>>22<2.22v32>222.2v>..^2.^2.#|
 3|#..>^2.32<<<<.32v<><.>^2.>.>.32^^v..2>.22^.v^>..2.>3><.3v2v^v2.2^.v...>..v<...<322..v.<2.<.v<...v....#|
 4|#......<222..32.v<vv...>2.<.>3.v2v.^^<33.><v.2v<>...2^222...2v>v2<.^.2.<3..>.2<2.22v^3..<.>.2><>v^..<#|
 5|#.2>..v.22.2^2^22vv^.v..22.3>v.^^v2<..2.2^2>..3.v2><>v2v^v32.2<>22.v.2>3...3332.<2v>22>.vvvv..>^...>.#|
 6|#>.^.vvv<.2^v>^2...<<v<<^22.>v.2..<<....2>v.2^vv2...^<<.2.v..>3^^>.2><<2^22v^<<<<><<<.^<v<..^<..4<^v.#|
 7|#.2<.^2<<2.>.^v<.<>^<22>..<.v>^.22<v^2.<>22.>v3..^22<v.3222<.3^.>.>>v2>2vv..>2v..>22^.>.<322^^..vvv2.#|
 8|#.2.>2.^<2..>..v^>....23.3.v^.v.2.^><2<.2>v.^....2.2>.>..>2.2>^>>>v.2.>v.<.....2^><v2.22^2.<.>3>.><..#|
 9|#.2^2.2.>v<..<2v2.3.....v..2>.>2v2v<.22.>.v.2>^2..vv^..v.<2<^2^<<v.^22v3v.>2.<..^2.<.2.<>2v>.2.3v...<#|
10|#<v.v..v.2v<2.v.v.v>v....422..<.4^<>>v2>.>v<>..>^.2.>v.v3...3.2v.<^..^v<..vv.2.<22<<.2<<<.vv3.^.<^.3>#|
11|#..2.23v..v<.v2.^..2>>.>2....><2<..v..^^>.^^2<<^2.2>v>3.><4>.<><.>.^>.vv.....<>.2>..vv.<2.>^.2.2.^23.#|
12|#.>2<3.>..>..^2v>^.2^<v.2..2.v..>2^3....><.v^.2>2..2^v2v..v<.v..232.2>..>v.2.^>>.^>.<v.^^.^3.^2......#|
13|#.23>.^2.>..<<>.<.2..2....>vv.<><>v332.2vv2..v^2>^2.2..<..vv2<..2.>^>>.4.<2^<v<..<2.v22.^>..v^v2..<^.#|
14|#2^v.<2>.2v.2.^...>v^^<.^^.>2.v..vv<2..v<.<<<>22.v..^....2v.2<.>.^...23<<v..v..23<v..<2.<..^v>^^>.<..#|
15|#<.v2..22<<.......2>>..2v<...<2^<>.2.22.>...332..v2..>v.^.v>.2.^....>v.v...>3<..^.v22vv2.<.v>23..^^.<#|
16|#.2>.22..22.><...v..>2v^v.>22>2.^22v22<<..2.>....2vv^.v2.2vv32.v.>.>23>.<v><<^3.2.2....^<2.3^^^>2<.>>#|
17|#<^^..v...>>2v>>^22v32v^v..>>2^..>>.22.<^..>v.<2^<>.^vv<>>2222v^2>^2.<.2<>.vv.<v2.><>...<><.<..v2>22.#|
18|#.^^<v2<>222.<^>..>>2.<.2<<2>.2.<2v..>..><v<v>>v^.^2v.^223^2.3v.vv>v^<.>.2...^>2<.^<^^v.2v..2<2>.2.v.#|
19|#.<2...v2.2..^.2v<.2^.^...>..2.^<^<^.322.>>^>2.22v<<.<2<v2..2>.2>>2>...2.232222v>..2v.v.2<>.^2>.>..v.#|
20|#>>2vv..^vv3..v.<v.3.v^<222.>.v.22..>.2^.<>.>2^v>.<2..<2.2.^<3..v.>^^.v^>32v2..<>.2....222v.>.^.2<2..#|
21|#.v<.3>v..222.v2.2..^^^>.>^2>.>.22>>v.^^.2>v2^v..v.>2>..^2<><2.2<>2<<..>..2^.^2v>..2.><.v.^^222......#|
22|#.3<^.^v^....^...>><2>.v.2.v>>>..<^.^^vv..v<.2<2v.232<<.>.>^<<^222..v2v.<v.2.v..2>^<.><<.>2<2<.>2.^..#|
23|#..22.2^4<3...^2..>.2....^.2.^^<2..2><.<><222<^>^.2<3.<.2.>..2><.v>v>..>><.v^2...v.<.22...<..22><.2..#|
24|#>3>.^.v..>><..<v..2..2.<.v2v.vv2v.^.2>.<^2.^.2^>2<32.>.<..222^2<<2..2.^<.>^.3v.<v<>^<2...>>.>.<^.2v<#|
25|#>.2.<..v.^.2<.v22.><.22>.<^...>v>>.v.3^23>>.<.<vv..<2..<3>2^.v...<22.2.>>2^....3>22.v>.>22>v..2.222.#|
26|#..v>..<v..v3v2^<vvv4v<<.<.2.2<>...v^2.2.22.>.3^2^.v....^..v2>^>^..^>..v2<^><<<3>.2.v<..>.2<.>..v^>2.#|
27|#22.<.....<2>.^<v<.>v.>2.2vv..2..>3>>22^<<.v2v^.<>v2<v<>>2v>.<.^v22.3.3^v<v>.<<v>.3.32...2.<22..>^>..#|
28|#...><v<2<...v32>^>2.^>...3.2....2.^..^232.^<<v...<2<^2.2.3.>.<2><...2<vv3^.3>v<.2<2^22.<..<.2.v232<>#|
29|#..<v2.v..v..^....22.<.>^v.^3>2234<.<...2^<.^.^v^v2>..2>vv>.^2.32<.>2^..^<..22^...<v.^.2.22..>23..<<.#|
30|#>v>.>.2..v<3<.322..<.v^3.3^3v.2.>..2..^^<2.32vv..>>2v2....<2<v..^22^^>^.v2v.^<.2<3>.>2<v<><.v2^...<.#|
31|#....2..23>.v..^<v.>v<..<<2.v^^>234<<23..>.<^.2...>^...2>..<<2<..<v22<.>.2.^^v3.v2..32<2<...2^.22>><<#|
32|#.<2..2...v2^....>><32<....<<v.>.<><^>.v<..>v.^<....>vv>.vv^2<..>22^vv<<>><^2v.vv<2.>.^3<2v2>...>v<^.#|
33|#.<...22..<.2..><^.v322.2...><2v>32.vv2.^.32..<<v>.2....v>.<23^<>3v>.^2.2v>2<22^>.v2.>.^<><^.>.^..vv.#|
34|#.v<<>>v<22>^.>...><...v^2v.<>v>v3..3..>2<222^2.<..3..^>v2<..<..^v2...>.v.2.2>.^>22<^.22^.v2..2..2<.>#|
35|#..2>.^2222.>...^..2^.v.2^v>3v.>..2^.^.2><<<>><v.2<.2...2<3.>3.2..2...v..2.<..23..v..<.^<..^.v22<2..<#|
36|####################################################################################################.#|
¯¯¯012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901¯
-/
#guard_msgs in
#eval do draw (valleyAt (← IO.FS.lines input) 240)

end AoC2022_Day24
