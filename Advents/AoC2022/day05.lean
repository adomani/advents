import Std.Data.List.Basic

set_option profiler true

namespace Day05

def input : System.FilePath := "/home/damiano/Advent_of_Code_2022/AoC/ind05"

/-- Extracts a list of `Nat`s from a string.  It separates the string at spaces ` ` and
converts the resulting "words", whenever they are natural numbers.
```lean
#eval toListNat "move 6 from 3 to 8" -- [6, 3, 8]
```
-/
def toListNat (S : String) : List Nat := ((S.splitOn " ").filter String.isNat).map String.toNat!

/- Extracts the entries from a list of column vectors as in the statement of the puzzle.
```lean
#eval extra "    [c]     [a] [b]".toList -- [' ', 'c', ' ', 'a', 'b']
```
-/
def extra : List Char → List Char
  | _::x::_::_::a => [x] ++ extra a
  | _::y::f       => if f = [']'] then [y] else panic "sorry"
  | _             => []

def oneMove [BEq α] [Inhabited α] (rev? : Bool) (n : Nat) (f t : List α) : (List α × List α) :=
(f.take (f.length - n), t ++ (if rev? then List.reverse else id) (f.drop (f.length - n)))

--#eval oneMove true  2 [1,2,3] [4]
--#eval oneMove false 2 [1,2,3] [4]

def subst [BEq α] [Inhabited α] (a : α) : Nat → List α → List α
  | 0,   L => L.replace L[0]! a
  | n+1, L => L[0]! :: subst a n (L.drop 1)

def moveIn [BEq α] [Inhabited α] (rev? : Bool) (dat : List (List α)) (n f t : Nat) : List (List α) :=
let (n1, n2) := oneMove rev? n dat[f]! dat[t]!
subst n2 t (subst n1 f dat)

def applymoves (rev? : Bool) : List (List String) → List (List Nat) → List (List String)
  | st, []    => st
  | st, m::ms => applymoves rev? (moveIn rev? st m[0]! (m[1]! - 1) (m[2]! - 1)) ms

def solv (rev? : Bool) (moves : List (List Nat)) (file : Array String) : String :=
  let topOfFile      := file.toList.filter (fun lic => lic.contains '[')
  let letters        := (topOfFile.map (fun ent => extra ent.toList))
  let wordsAsChars   := (letters.transpose.map List.reverse).map (List.filter (· ≠ ' '))
  let wordsAsStrings := wordsAsChars.map (List.map "".push)
  String.join ((applymoves rev? wordsAsStrings moves).map List.getLast!)

def part (n : Nat) : IO String := do
  let moves := ((← IO.FS.lines input).toList.map toListNat).filter (fun sli => sli.length = 3)
  let file ← IO.FS.lines input
  match n with
    | 1 => return solv true moves file
    | 2 => return solv false moves file
    | _ => panic "There were only two parts!"

#eval part 1 -- "ZSQVCCJLL"
#eval part 2 -- "QZFJRWHGS"

end Day05
