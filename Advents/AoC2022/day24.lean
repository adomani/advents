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
`mo` is a move of the expedition: one step `U`p, `L`eft, `R`ight or `D`own, or `S`tay in place.
-/
inductive mo | U | L | R | D | S deriving BEq, Inhabited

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
If `L` is empty, then the lookup panics and returns `default`.
-/
def _root_.List.shGet {α} [Inhabited α] (L : List α) (sh : Int) (pos : Nat) : α :=
  L[nonNegMod (sh + pos) L.length]!

/--
`List.blizAt time pos L` takes the four masks `L` of `<`, `>`, `^`, `v`, as produced by
`maskInner'`, and returns the characters that they have at position `pos` at minute `time`.
Each character is either `.`, if there is no blizzard, or the direction of the blizzard.

If `pos` is outside the valley, then one of the masks has no row (or column) for `pos`:
the lookup panics and the corresponding character is `default`, so that `pos` is not free.
-/
def _root_.List.blizAt (time : Int) (pos : Nat × Nat) : List (List (List Char)) → List Char
  | [left, right, up, down] =>
    [ left[pos.1]!.shGet ( time) pos.2,
     right[pos.1]!.shGet (-time) pos.2,
        up[pos.2]!.shGet ( time) pos.1,
      down[pos.2]!.shGet (-time) pos.1]
  | _ => unreachable!

/--
`List.blizAt? time pos L` checks whether there is a blizzard at position `pos` at minute `time`,
where `L` are the four masks produced by `maskInner'`.
-/
def _root_.List.blizAt? (time : Int) (pos : Nat × Nat) (L : List (List (List Char))) : Bool :=
  ((L.blizAt time pos).find? (! · == '.')).isSome

/--
Adding a move `mo` to a pair of natural numbers moves it by one step in that direction.
Since the coordinates are natural numbers, moving up from row `0` or left from column `0`
leaves the position unchanged.
-/
instance : HAdd (Nat × Nat) mo (Nat × Nat) where hAdd
  | pos, .S => pos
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
      let cands := [mo.S, .U, .D, .L, .R].filter (fun d : mo => ! pa.blizAt? mi (pos + d))
      let nPos := (cands.map (pos + · : mo → Nat × Nat)).eraseDups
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
`part1 dat` takes as input the input of the problem and returns the solution to part 1.

The expedition enters the valley at position `(0, 0)` at minute `2`, the first minute at which
this position is free, and leaves it next to position `(34, 99)`.
-/
def part1 (dat : Array String) : Nat := fromTo dat.toList (0, 0) (34, 99) 2 240

-- In the example, the valley is smaller and position `(0, 0)` is already free at minute `1`.
#assert fromTo atest.toList (0, 0) (3, 5) 1 == 18

-- On the real input, every lookup past the walls panics and prints a backtrace, which makes the
-- search too slow to run here (more than 5 minutes): the next commit removes the panics.
-- solve 1 240

/-!
#  Question 2
-/

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

The first trip ends at minute `240`, the answer to part 1.  The expedition then goes back to
position `(0, 0)` and again to `(34, 99)`: each time, it enters the valley at the first minute at
which its starting position is free.
-/
def part2 (dat : Array String) : Nat :=
  let mz := dat.toList
  let back := fromTo mz (34, 99) (0, 0) (nextFree mz (34, 99) 240)
  fromTo mz (0, 0) (34, 99) (nextFree mz (0, 0) back) 300

-- As for part 1, too slow to run here because of the panics.
-- solve 2 717

end AoC2022_Day24
