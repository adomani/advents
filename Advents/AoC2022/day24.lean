import Advents.Utils
import Std.Data.TreeSet

namespace AoC2022_Day24

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day24" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "#.######
#>>.<^<#
#.<..<<#
#>v.><>#
#<^v^^>#
######.#"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`nonNegMod z n` returns the remainder of the division of the integer `z` by the positive
natural number `n`, as a natural number in the range `[0, n)`.
-/
def nonNegMod (z : Int) (n : Nat) : Nat :=
  ((n + (z % n)) % n).natAbs

#assert [(1, 2, 1), (-1, 2, 1), (-1, 20, 19)].all fun (z, n, res) => nonNegMod z n == res

/--
`List.transposeHalf L` transposes each entry in the second half of `L`,
leaving the entries in the first half unchanged.
-/
def _root_.List.transposeHalf {α} [Inhabited α] (L : List (List (List α))) :
    List (List (List α)) :=
  L.take (L.length / 2) ++ ((L.drop (L.length / 2)).map transpose)
where
  /-- `transpose l` transposes the list of lists `l`, assuming that all its entries have the
  same length. -/
  transpose (l : List (List α)) : List (List α) :=
    (l.map List.toArray).toArray.transpose.toList.map Array.toList

/--
`maskOne L c d` converts each string in `L` to a list of characters,
replacing by `d` every character that is not `c`.
-/
def maskOne (L : List String) (c : Char) (d : Char := '.') : List (List Char) :=
  L.map fun l => l.toList.map fun x => if x == c then c else d

/--
`maskInput L` returns the four masks `maskOne L c`, for `c` equal to `<`, `>`, `^`, `v`,
in this order.
-/
def maskInput (L : List String) : List (List (List Char)) :=
  ['<', '>', '^', 'v'].map (fun x => (maskOne L x))

/--
`maskInner L` returns the four masks `maskInput` of the inside of the valley `L`,
after removing the surrounding walls.
-/
def maskInner (L : List String) : List (List (List Char)) :=
  maskInput ((L.dropLast.drop 1).map fun l => ((l.dropEnd 1).drop 1).copy)

/--
`maskInner' L` is the same as `maskInner L`, except that the masks of `^` and `v` are
transposed: they consist of the columns of the valley, rather than of its rows.
-/
def maskInner' (L : List String) : List (List (List Char)) :=
  (maskInner L).transposeHalf

/--
`List.shGet L sh pos` returns the entry of `L` in position `sh + pos`, where positions are
taken modulo the length of `L`.
If `L` is empty, then it returns `default`.
-/
def _root_.List.shGet {α} [Inhabited α] (L : List α) (sh : Int) (pos : Nat) : α :=
  L.getD (nonNegMod (sh + pos) L.length) default

/--
`List.blizAt time pos L` takes the four masks `L` of `<`, `>`, `^`, `v`, as produced by
`maskInner'`, and returns the characters that they have at position `pos` at minute `time`.
Each character is either `.`, if there is no blizzard, or the direction of the blizzard.

If `pos` is outside the valley, then one of the masks has no row (or column) for `pos`,
and the corresponding character is `default`, so that `pos` is not free.
-/
def _root_.List.blizAt (time : Int) (pos : Nat × Nat) : List (List (List Char)) → List Char
  | [left, right, up, down] =>
    [ (left.getD pos.1 []).shGet ( time) pos.2,
     (right.getD pos.1 []).shGet (-time) pos.2,
        (up.getD pos.2 []).shGet ( time) pos.1,
      (down.getD pos.2 []).shGet (-time) pos.1]
  | _ => unreachable!

/--
`List.blizAt? time pos L` checks whether there is a blizzard at position `pos` at minute `time`,
where `L` are the four masks produced by `maskInner'`.
-/
def _root_.List.blizAt? (time : Int) (pos : Nat × Nat) (L : List (List (List Char))) : Bool :=
  ((L.blizAt time pos).find? (! · == '.')).isSome

/--
Adding a `dir`ection to a pair of natural numbers moves it by one step in that direction.
Since the coordinates are natural numbers, moving up from row `0` or left from column `0`
leaves the position unchanged.
-/
instance : HAdd (Nat × Nat) dir (Nat × Nat) where hAdd
  | pos, .X => pos
  | pos, .U => (pos.1 - 1, pos.2)
  | pos, .D => (pos.1 + 1, pos.2)
  | pos, .L => (pos.1,     pos.2 - 1)
  | pos, .R => (pos.1,     pos.2 + 1)

/--
`fromTo mz ini fin min0 bd` returns the minute at which the expedition leaves the valley `mz`
through the opening next to position `fin`, if it is at position `ini` at minute `min0`.
Positions are the coordinates inside the walls of the valley.

At each minute, the set `q` contains the positions that the expedition can occupy.
If the expedition cannot reach `fin` within `bd` minutes, then the output is `0`.
-/
def fromTo (mz : List String) (ini fin : Nat × Nat) (min0 : Nat) (bd : Nat := 250) : Nat :=
  let pa := maskInner' mz
  let _ := @lexOrd
  Id.run do
  let mut q : Std.TreeSet (Nat × (Nat × Nat)) compare := {(min0, ini)}
  let mut mi := min0
  let mut final := 0
  while ! q.isEmpty && mi ≤ min0 + bd do
    mi := mi + 1
    for qi@(_, pos) in q do
      if pos == fin then
        q := q.filter (fun _ => false)
        final := qi.1 + 1
        break
      let cands := [dir.X, .U, .D, .L, .R].filter (fun d : dir => ! pa.blizAt? mi (pos + d))
      let nPos := (cands.map (pos + · : dir → Nat × Nat)).eraseDups
      for np in nPos do
        q := q.insert (mi, np)
      q := q.erase qi
  return final

/--
`nextFree mz pos time` returns the first minute after `time` at which there is no blizzard
at position `pos` of the valley `mz`.
-/
def nextFree (mz : List String) (pos : Nat × Nat) (time : Nat) : Nat :=
  let pa := maskInner' mz
  Id.run do
  let mut min := time + 1
  while pa.blizAt? min pos do
    min := min + 1
  return min

/--
`trip mz ini fin time` returns the minute at which the expedition leaves the valley `mz`
through the opening next to position `fin`, if it enters the valley at position `ini`
after minute `time`.

The expedition enters at the first minute at which `ini` is free: if `fromTo` finds no way out
from there, then it tries again from the next minute at which `ini` is free, and so on.
-/
def trip (mz : List String) (ini fin : Nat × Nat) (time : Nat) (bd : Nat := 250) : Nat :=
  Id.run do
  let mut first := nextFree mz ini time
  let mut newt := 0
  while newt == 0 do
    newt := fromTo mz ini fin first bd
    first := nextFree mz ini first
  return newt

/--
`ends dat` returns the positions inside the walls of the valley `dat` that are next to the
entrance and next to the exit.
-/
def ends (dat : Array String) : (Nat × Nat) × (Nat × Nat) :=
  ((0, 0), (dat.size - 3, dat[0]!.length - 3))

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  let (ini, fin) := ends dat
  trip dat.toList ini fin 0

#assert part1 atest == 18

solve 1 240

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  let mz := dat.toList
  let (ini, fin) := ends dat
  let there := trip mz ini fin 0
  let back := trip mz fin ini there
  trip mz ini fin back 300

#assert part2 atest == 54

solve 2 717

end AoC2022_Day24
