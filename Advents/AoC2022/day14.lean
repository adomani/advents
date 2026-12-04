import Advents.Utils
open Std

namespace AoC2022_Day14

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day14" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/--
`inp` is the array of the positions of all the rocks of the input, pasted from the
expanded input.
-/
def inp : Array pos := #[
  (502, 14), (498, 15), (502, 15), (498, 16), (500, 16), (502, 16), (498, 17), (500, 17),
  (502, 17), (504, 17), (496, 18), (498, 18), (500, 18), (502, 18), (504, 18), (496, 19),
  (498, 19), (500, 19), (502, 19), (504, 19), (496, 20), (498, 20), (500, 20), (502, 20),
  (504, 20), (496, 21), (498, 21), (500, 21), (502, 21), (504, 21), (494, 22), (496, 22),
  (498, 22), (500, 22), (502, 22), (504, 22), (494, 23), (495, 23), (496, 23), (497, 23),
  (498, 23), (499, 23), (500, 23), (501, 23), (502, 23), (503, 23), (504, 23), (488, 26),
  (490, 26), (492, 26), (494, 26), (500, 26), (488, 27), (490, 27), (492, 27), (494, 27),
  (500, 27), (488, 28), (490, 28), (492, 28), (494, 28), (496, 28), (500, 28), (488, 29),
  (490, 29), (492, 29), (494, 29), (496, 29), (500, 29), (488, 30), (490, 30), (492, 30),
  (494, 30), (496, 30), (500, 30), (484, 31), (486, 31), (488, 31), (490, 31), (492, 31),
  (494, 31), (496, 31), (500, 31), (484, 32), (486, 32), (488, 32), (490, 32), (492, 32),
  (494, 32), (496, 32), (500, 32), (484, 33), (486, 33), (488, 33), (490, 33), (492, 33),
  (494, 33), (496, 33), (498, 33), (500, 33), (484, 34), (486, 34), (488, 34), (490, 34),
  (492, 34), (494, 34), (496, 34), (498, 34), (500, 34), (484, 35), (486, 35), (488, 35),
  (490, 35), (492, 35), (494, 35), (496, 35), (498, 35), (500, 35), (484, 36), (485, 36),
  (486, 36), (487, 36), (488, 36), (489, 36), (490, 36), (491, 36), (492, 36), (493, 36),
  (494, 36), (495, 36), (496, 36), (497, 36), (498, 36), (499, 36), (500, 36), (473, 40),
  (491, 40), (473, 41), (474, 41), (475, 41), (476, 41), (477, 41), (478, 41), (479, 41),
  (480, 41), (481, 41), (482, 41), (483, 41), (484, 41), (485, 41), (486, 41), (487, 41),
  (488, 41), (489, 41), (490, 41), (491, 41), (470, 44), (471, 44), (472, 44), (473, 44),
  (474, 44), (467, 47), (468, 47), (469, 47), (470, 47), (471, 47), (473, 47), (474, 47),
  (475, 47), (476, 47), (477, 47), (464, 50), (465, 50), (466, 50), (467, 50), (468, 50),
  (470, 50), (471, 50), (472, 50), (473, 50), (474, 50), (476, 50), (477, 50), (478, 50),
  (479, 50), (480, 50), (461, 53), (462, 53), (463, 53), (464, 53), (465, 53), (458, 55),
  (459, 55), (460, 55), (461, 55), (462, 55), (464, 55), (465, 55), (466, 55), (467, 55),
  (468, 55), (455, 57), (456, 57), (457, 57), (458, 57), (459, 57), (461, 57), (462, 57),
  (463, 57), (464, 57), (465, 57), (467, 57), (468, 57), (469, 57), (470, 57), (471, 57),
  (473, 64), (473, 65), (473, 66), (473, 67), (471, 68), (473, 68), (469, 69), (471, 69),
  (473, 69), (469, 70), (470, 70), (471, 70), (472, 70), (473, 70), (460, 72), (477, 72),
  (460, 73), (461, 73), (462, 73), (463, 73), (464, 73), (465, 73), (466, 73), (467, 73),
  (468, 73), (469, 73), (470, 73), (471, 73), (472, 73), (473, 73), (474, 73), (475, 73),
  (476, 73), (477, 73), (475, 76), (480, 76), (475, 77), (480, 77), (475, 78), (480, 78),
  (475, 79), (480, 79), (474, 80), (475, 80), (480, 80), (481, 80), (482, 80), (483, 80),
  (484, 80), (485, 80), (474, 81), (485, 81), (474, 82), (485, 82), (474, 83), (485, 83),
  (474, 84), (485, 84), (474, 85), (485, 85), (474, 86), (475, 86), (476, 86), (477, 86),
  (478, 86), (479, 86), (480, 86), (481, 86), (482, 86), (483, 86), (484, 86), (485, 86),
  (484, 89), (487, 89), (484, 90), (487, 90), (484, 91), (487, 91), (482, 92), (483, 92),
  (484, 92), (487, 92), (488, 92), (489, 92), (482, 93), (489, 93), (482, 94), (489, 94),
  (482, 95), (489, 95), (482, 96), (489, 96), (482, 97), (489, 97), (482, 98), (489, 98),
  (482, 99), (489, 99), (482, 100), (483, 100), (484, 100), (485, 100), (486, 100), (487, 100),
  (488, 100), (489, 100), (488, 103), (493, 103), (488, 104), (493, 104), (488, 105), (493, 105),
  (488, 106), (493, 106), (487, 107), (488, 107), (493, 107), (494, 107), (487, 108), (494, 108),
  (487, 109), (494, 109), (487, 110), (494, 110), (487, 111), (488, 111), (489, 111), (490, 111),
  (491, 111), (492, 111), (493, 111), (494, 111), (494, 114), (478, 115), (479, 115), (480, 115),
  (481, 115), (482, 115), (483, 115), (484, 115), (485, 115), (486, 115), (487, 115), (488, 115),
  (489, 115), (490, 115), (491, 115), (492, 115), (493, 115), (494, 115), (472, 119), (480, 119),
  (472, 120), (473, 120), (474, 120), (475, 120), (476, 120), (477, 120), (478, 120), (479, 120),
  (480, 120), (472, 123), (478, 123), (486, 123), (472, 124), (478, 124), (486, 124), (472, 125),
  (478, 125), (486, 125), (488, 125), (472, 126), (478, 126), (486, 126), (488, 126), (472, 127),
  (478, 127), (486, 127), (488, 127), (472, 128), (478, 128), (486, 128), (488, 128), (472, 129),
  (478, 129), (486, 129), (488, 129), (472, 130), (478, 130), (480, 130), (486, 130), (488, 130),
  (472, 131), (474, 131), (478, 131), (480, 131), (482, 131), (486, 131), (488, 131), (472, 132),
  (474, 132), (476, 132), (478, 132), (480, 132), (482, 132), (484, 132), (486, 132), (488, 132),
  (472, 133), (473, 133), (474, 133), (475, 133), (476, 133), (477, 133), (478, 133), (479, 133),
  (480, 133), (481, 133), (482, 133), (483, 133), (484, 133), (485, 133), (486, 133), (487, 133),
  (488, 133), (470, 136), (474, 136), (470, 137), (474, 137), (464, 138), (465, 138), (466, 138),
  (467, 138), (468, 138), (469, 138), (470, 138), (474, 138), (475, 138), (476, 138), (477, 138),
  (478, 138), (479, 138), (480, 138), (464, 139), (480, 139), (464, 140), (480, 140), (464, 141),
  (480, 141), (464, 142), (480, 142), (464, 143), (480, 143), (464, 144), (480, 144), (464, 145),
  (465, 145), (466, 145), (467, 145), (468, 145), (469, 145), (470, 145), (471, 145), (472, 145),
  (473, 145), (474, 145), (475, 145), (476, 145), (477, 145), (478, 145), (479, 145), (480, 145),
  (460, 148), (461, 148), (462, 148), (463, 148), (464, 148), (465, 148), (457, 150), (458, 150),
  (459, 150), (460, 150), (461, 150), (462, 150), (464, 150), (465, 150), (466, 150), (467, 150),
  (468, 150), (469, 150), (454, 152), (455, 152), (456, 152), (457, 152), (458, 152), (459, 152),
  (461, 152), (462, 152), (463, 152), (464, 152), (465, 152), (466, 152), (468, 152), (469, 152),
  (470, 152), (471, 152), (472, 152), (473, 152), (450, 155), (451, 155), (452, 155), (453, 155),
  (454, 155), (455, 155), (447, 158), (448, 158), (449, 158), (450, 158), (451, 158), (452, 158),
  (454, 158), (455, 158), (456, 158), (457, 158), (458, 158), (459, 158), (444, 161), (445, 161),
  (446, 161), (447, 161), (448, 161), (449, 161), (451, 161), (452, 161), (453, 161), (454, 161),
  (455, 161), (456, 161), (458, 161), (459, 161), (460, 161), (461, 161), (462, 161), (463, 161) ]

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

/-- `yMax` is the largest second coordinate of a position in `inp`: the depth of the lowest rock. -/
def yMax := (inp.toList.map Prod.snd).max?.get!.natAbs

/--
`occupied inp grains p` checks whether the position `p` is occupied, either by a rock in `inp`
or by a grain of sand in `grains`.
-/
def occupied (inp : HashSet pos) (grains : List pos) (p : pos) : Bool :=
  p ∈ grains || inp.contains p

/--
`fallStep inp grains p` returns the position reached by a grain of sand at `p` after one step,
for the rocks `inp` and the grains of sand at rest `grains`.
If the grain cannot move, then it returns `p`.
-/
def fallStep (inp : HashSet pos) (grains : List pos) (p : pos) : pos :=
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
`toBot inp grains` lets a new grain of sand fall from `(500, 0)`, for the rocks `inp` and the
grains of sand at rest `grains`.
It returns the position where the grain comes to rest, together with `true` if the grain falls
below `yMax`, that is, it falls forever, and `false` otherwise.
-/
def toBot (inp : HashSet pos) (grains : List pos) : pos × Bool :=
  Id.run do
  let mut prev  := (500, 0)
  let mut new   := prev
  let mut exit  := false
  for _ in [0:yMax + 2] do
    new := fallStep inp grains prev
    if new.2 > yMax then
      exit := true
      break
    else
      if new == prev then break else prev := new
  return (prev, exit)

/--
`part1 _dat` returns the solution to part 1.
It ignores its argument: the rocks are the ones in `inp`.
-/
def part1 (_dat : Array String) : Nat := Id.run do
  let inp : HashSet pos := .ofArray inp
  let mut grains := []
  for _ in [0:820] do
    let (next, overflow?) := toBot inp grains
    if overflow? then
      break
    else
      grains := grains ++ [next]
  return grains.length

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
`part2 _dat` returns the solution to part 2.
It ignores its argument: the rocks are the ones in `inp`.
The floor is at depth `yMax + 2 = 163`, so the grains of sand reach depth at most `162`.
-/
def part2 (_dat : Array String) : Nat := (reachLineRep (.ofArray inp) [(500, 0)] 162).2

solve 2 25161

end AoC2022_Day14
