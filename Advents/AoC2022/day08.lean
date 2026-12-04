import Advents.Utils

namespace AoC2022_Day08

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day08" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "30373
25512
65332
33549
35390"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`pairVisible l m` compares the lists `l` and `m` entry by entry.
It returns the pair consisting of
* the list of booleans recording whether the entry of `l` is smaller than the entry of `m`;
* the list of the maxima of the entries of `l` and `m`.
-/
def pairVisible (l m : List Nat) : (List Bool) × (List Nat) :=
  ((l.zip m).map (fun x => if x.1 < x.2 then (true, x.2) else (false, x.1))).unzip

/--
`scanAux ms rows` returns, for each row of `rows`, the list of booleans recording which entries
are larger than all the entries above them.
The list `ms` contains the maxima of the entries of each column above the first row of `rows`.
-/
def scanAux : List Nat → List (List Nat) → List (List Bool)
  | _,  []    => []
  | ms, a::bs => let (bools, maxs) := pairVisible ms a
               [bools] ++ scanAux maxs bs

/--
`scan1 sq` returns the list of booleans recording which entries of `sq` are visible from the top,
that is, which entries are larger than all the entries above them.
-/
def scan1 (sq : List (List Nat)) : List (List Bool) :=
  [(List.replicate sq[0]!.length 0).map (fun _ => true)] ++ scanAux sq[0]! (sq.drop 1)

/--
`transpose sq` transposes the list of lists `sq`,
assuming that all the lists in `sq` have the same length.
-/
def transpose {α} [Inhabited α] (sq : List (List α)) : List (List α) :=
  (sq.map List.toArray).toArray.transpose.toList.map Array.toList

/-- `rotate sq` rotates the square `sq` clockwise. -/
def rotate {α} [Inhabited α] (sq : List (List α)) : List (List α) := transpose sq.reverse

/-- `rotate' sq` rotates the square `sq` counterclockwise. -/
def rotate' {α} [Inhabited α] (sq : List (List α)) : List (List α) := (transpose sq).reverse

/--
`scans sq` returns the four lists of booleans recording which entries of `sq` are visible from
the top, the left, the bottom and the right.
-/
def scans (sq : List (List Nat)) :
    (List (List Bool)) × (List (List Bool)) × (List (List Bool)) × (List (List Bool)) :=
  ( scan1 sq, rotate' (scan1 (rotate sq)), rotate' (rotate' (scan1 (rotate (rotate sq)))),
    rotate (scan1 (rotate' sq)) )

/-- The "sum" of two booleans is their `or`. -/
local instance : Add Bool where
  add := or

/-- The sum of two lists is the entry-wise sum. -/
local instance {α} [Add α] : Add (List α) where
  add := List.zipWith (·+·)

/-- The product of two lists is the entry-wise product. -/
local instance {α} [HMul α α α] : HMul (List α) (List α) (List α) where
  hMul := List.zipWith (·*·)

/-- `toNats dat` converts the input `dat` into the list of rows of digits. -/
def toNats (dat : Array String) : List (List Nat) :=
  dat.toList.map fun li => li.toList.map fun c => ("".push c).toNat!

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  let (s1,s2,s3,s4) := scans (toNats dat)
  ((s1 + s2 + s3 + s4).flatten.filter id).length

#assert part1 atest == 21

solve 1 1546

/-!
#  Question 2
-/

/--
`seesUntil n l` returns the number of entries of `l` that can be seen from a tree of height `n`
looking along `l`: the view stops at the first entry that is at least `n`, which is visible.
-/
def seesUntil (n : Nat ) : List Nat → Nat
  | []    => 0
  | [_]   => 1
  | a::as => if a < n then seesUntil n as + 1 else 1

/--
`sees1 l` returns, for each entry of `l`, the number of the entries that it can see
looking towards the end of `l`.
-/
def sees1 : List Nat → List Nat
  | [] => []
  | a::as => seesUntil a as :: sees1 as

/--
`sees sq` returns the four lists of viewing distances of the entries of `sq`, looking to the right,
up, to the left and down.
-/
def sees (sq : List (List Nat)) :
    (List (List Nat)) × (List (List Nat)) × (List (List Nat)) × (List (List Nat)) :=
  ( sq.map sees1, rotate' ((rotate sq).map sees1),
    rotate' (rotate' ((rotate (rotate sq)).map sees1)), rotate ((rotate' sq).map sees1) )

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  let (t1,t2,t3,t4) := sees (toNats dat)
  (t1 * t2 * t3 * t4).flatten.max?.get!

#assert part2 atest == 8

solve 2 519064

end AoC2022_Day08
