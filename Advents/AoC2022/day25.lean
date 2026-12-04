--import Std.Data.List.Basic
import Advents.Utils

/-- Copied from `AoC/MyLems.lean`. -/
def nonNegMod (z : Int) (n : Nat) : Nat :=
((n + (z % n)) % n).natAbs

/-- `List.iota` is no longer in core: `List.iota n` is `[n, n - 1, ..., 1]`. -/
def List.iota (n : Nat) : List Nat := (List.range' 1 n).reverse

set_option profiler true

namespace Day25

def input : System.FilePath := ("Advents"/"AoC2022"/"day25" : System.FilePath).withExtension "input"

def test := [ "1=-0-2", "12111", "2=0=", "21", "2=01", "111", "20012", "112", "1=-1=",
              "1-12", "12", "1=", "122"]

def parseMin : Char → Int
  | '-' => -1
  | '=' => -2
  | x   => String.toInt! (String.ofList [x])

def parseBack (n : Int) : Char :=
if n == -2 then '=' else
if n == -1 then '-' else
if n ==  0 then '0' else
if n ==  1 then '1' else
if n ==  2 then '2' else
'x'

partial def toBase10 : List Int → Int
  | [] => 0
  | [a] => a
  | m::n::ns => toBase10 ((5*m + n) :: ns)

def lastDigit (n : Int) : Int :=
let first := nonNegMod n 5
if 3 ≤ first then first - 5 else first

partial def toSnafuStep (n : Int) : List Int × Int :=
let last := lastDigit n
let two := [(n - last) / 5, last]
(two, toBase10 two)

#eval (List.iota 28).map (toSnafuStep ∘ Int.ofNat)

def toSnafuAux (n : Int) : List Int :=
Id.run do
let mut part := []
let mut cn := n
for _ in [0:n.natAbs] do
  let last := lastDigit cn
  part := last :: part
  cn := (cn - last) / 5
  if cn == 0 then return part else continue
return part

def toSnafu (n : Int) : String := String.ofList ((toSnafuAux n).map parseBack)

def part1 (dat : List String) : String :=
toSnafu (dat.map <| fun i => toBase10 <| i.toList.map parseMin).sum

#eval part1 test -- 2=-1=0
#eval return part1 (← IO.FS.lines input).toList -- 2-=2-0=-0-=0200=--21

#eval ((List.iota 50).map <| fun x => toBase10 <| (toSnafuAux (Int.ofNat x))) == ((List.iota 50).map Int.ofNat)

#eval (List.iota 12).map (lastDigit ∘ Int.ofNat)

#eval toBase10 [1,6,2]

#eval do
  let inp := (← IO.FS.lines input).toList
  return inp[0]!.toList.map parseMin

#eval  -- gives the correct decimal number
  let inp := test
  let in10 := inp.map <| fun i => toBase10 <| i.toList.map parseMin
  toSnafu in10.sum

#eval do
  let inp := (← IO.FS.lines input).toList
  let in10 := inp.map <| fun i => toBase10 <| List.map parseMin (String.toList i)
  return toSnafu in10.sum


def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##

end Day25
