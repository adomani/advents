import Advents.Utils

namespace AoC2022_Day05

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day05" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "    [D]
[N] [C]
[Z] [M] [P]
 1   2   3

move 1 from 2 to 1
move 3 from 1 to 3
move 2 from 2 to 1
move 1 from 1 to 2"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`toListNat S` extracts a list of `Nat`s from the string `S`.
It separates the string at spaces ` ` and converts the resulting "words",
whenever they are natural numbers.
-/
def toListNat (S : String) : List Nat := ((S.splitOn " ").filter String.isNat).map String.toNat!

#assert toListNat "move 6 from 3 to 8" == [6, 3, 8]

/--
`extra l` extracts the entries from a row `l` of the drawing of the stacks of crates,
as in the statement of the puzzle.
An empty position becomes a space ` `.
-/
def extra : List Char → List Char
  | _::x::_::_::a => [x] ++ extra a
  | _::y::f       => if f = [']'] then [y] else panic! "sorry"
  | _             => []

#assert extra "    [c]     [a] [b]".toList == [' ', 'c', ' ', 'a', 'b']

/--
`oneMove rev? n f t` moves the last `n` entries of the list `f` to the end of the list `t`,
reversing their order if `rev?` is `true`.
It returns the pair consisting of the updated lists `f` and `t`.
-/
def oneMove (rev? : Bool) (n : Nat) (f t : List α) : (List α × List α) :=
  (f.take (f.length - n), t ++ (if rev? then List.reverse else id) (f.drop (f.length - n)))

#assert oneMove true  2 [1, 2, 3] [4] == ([1], [4, 3, 2])
#assert oneMove false 2 [1, 2, 3] [4] == ([1], [4, 2, 3])

/-- `subst a n L` replaces the entry in position `n` of the list `L` by `a`. -/
def subst [BEq α] [Inhabited α] (a : α) : Nat → List α → List α
  | 0,   L => L.replace L[0]! a
  | n+1, L => L[0]! :: subst a n (L.drop 1)

#assert subst 0 1 [1, 2, 3] == [1, 0, 3]

/--
`moveIn rev? dat n f t` moves the last `n` entries of the list in position `f` of `dat` to the
end of the list in position `t` of `dat`, reversing their order if `rev?` is `true`.
-/
def moveIn [BEq α] [Inhabited α] (rev? : Bool) (dat : List (List α)) (n f t : Nat) :
    List (List α) :=
  let (n1, n2) := oneMove rev? n dat[f]! dat[t]!
  subst n2 t (subst n1 f dat)

/--
`applymoves rev? st moves` performs, in order, all the moves in `moves` on the stacks `st`.
Each move is a list `[n, f, t]`: move `n` crates from stack `f` to stack `t`,
where the stacks are numbered starting from `1`.
The order of the moved crates is reversed if `rev?` is `true`.
-/
def applymoves (rev? : Bool) : List (List String) → List (List Nat) → List (List String)
  | st, []    => st
  | st, m::ms => applymoves rev? (moveIn rev? st m[0]! (m[1]! - 1) (m[2]! - 1)) ms

/--
`transpose l` is the transpose of the list of lists `l`, treated as a matrix.
```
transpose [[1, 2], [3, 4], [5, 6]] = [[1, 3, 5], [2, 4, 6]]
```
If a row is shorter than the ones below it, then its entries go in the first columns
and the remaining columns do not get an entry from this row.

This is a copy of `List.transpose` from `Batteries.Data.List.Basic`, a file that
`Advents.Utils` does not import.
-/
def transpose (l : List (List α)) : List (List α) := (l.foldr go #[]).toList where
  /-- `pop : List α → StateM (List α) (List α)` transforms the input list `old`
  by taking the head of the current state and pushing it on the head of `old`.
  If the state list is empty, then `old` is left unchanged. -/
  pop (old : List α) : StateM (List α) (List α)
    | [] => (old, [])
    | a :: l => (a :: old, l)

  /-- `go : List α → Array (List α) → Array (List α)` handles the insertion of
  a new list into all the lists in the array:
  `go [a, b, c] #[l₁, l₂, l₃] = #[a::l₁, b::l₂, c::l₃]`.
  If the new list is too short, the later lists are unchanged, and if it is too long
  the array is extended:
  ```
  go [a] #[l₁, l₂, l₃] = #[a::l₁, l₂, l₃]
  go [a, b, c, d] #[l₁, l₂, l₃] = #[a::l₁, b::l₂, c::l₃, [d]]
  ```
  -/
  go (l : List α) (acc : Array (List α)) : Array (List α) :=
    let (acc, l) := acc.mapM pop l
    l.foldl (init := acc) fun arr a => arr.push [a]

#assert transpose [[1, 2], [3, 4], [5, 6]] == [[1, 3, 5], [2, 4, 6]]
#assert transpose [[1], [3, 4], [5, 6, 7]] == [[1, 3, 5], [4, 6], [7]]

/--
`solv rev? moves file` reads the stacks of crates from `file`, performs the moves `moves`
on them, reversing the order of the moved crates if `rev?` is `true`, and returns the string
made up of the crates at the top of each stack.
-/
def solv (rev? : Bool) (moves : List (List Nat)) (file : Array String) : String :=
  let topOfFile      := file.toList.filter (fun lic => lic.contains '[')
  let letters        := (topOfFile.map (fun ent => extra ent.toList))
  let wordsAsChars   := ((transpose letters).map List.reverse).map (List.filter (· ≠ ' '))
  let wordsAsStrings := wordsAsChars.map (List.map "".push)
  String.join ((applymoves rev? wordsAsStrings moves).map List.getLast!)

/--
`getMoves dat` returns the list of the moves in `dat`: the lines of `dat` starting with `move`
and containing exactly three natural numbers, converted to the list of these numbers.

Without the check that the line starts with `move`, the line ` 1   2   3` numbering the stacks
of the example would also count as a move.
-/
def getMoves (dat : Array String) : List (List Nat) :=
  ((dat.toList.filter (·.startsWith "move")).map toListNat).filter (fun sli => sli.length = 3)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : String := solv true (getMoves dat) dat

#assert part1 atest == "CMZ"

solve 1 "ZSQVCCJLL"

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : String := solv false (getMoves dat) dat

#assert part2 atest == "MCD"

solve 2 "QZFJRWHGS"

end AoC2022_Day05
