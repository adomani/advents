import Advents.Utils

namespace AoC2022_Day25

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day25" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "1=-0-2
12111
2=0=
21
2=01
111
20012
112
1=-1=
1-12
12
1=
122"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`nonNegMod z n` returns the remainder of the division of the integer `z` by the natural
number `n`, as a natural number in the range `[0, n)`, also when `z` is negative.
-/
def nonNegMod (z : Int) (n : Nat) : Nat :=
  ((n + (z % n)) % n).natAbs

#assert [(1, 2, 1), (-1, 2, 1), (-1, 20, 19)].all fun (z, n, res) => nonNegMod z n == res

/--
`parseMin c` returns the value of the SNAFU digit `c`: `-` is `-1`, `=` is `-2` and the
digits `0`, `1`, `2` are themselves.
-/
def parseMin : Char → Int
  | '-' => -1
  | '=' => -2
  | x   => (String.ofList [x]).toInt!

/--
`parseBack n` returns the SNAFU digit representing the integer `n`, assuming that `n` is
between `-2` and `2`.  It returns `x` for any other input.
-/
def parseBack (n : Int) : Char :=
  if n == -2 then '=' else
  if n == -1 then '-' else
  if n ==  0 then '0' else
  if n ==  1 then '1' else
  if n ==  2 then '2' else
  'x'

/--
`toBase10 l` returns the integer whose base-`5` digits are the entries of `l`,
most significant digit first.  The digits are allowed to be any integer.
-/
partial def toBase10 : List Int → Int
  | [] => 0
  | [a] => a
  | m::n::ns => toBase10 ((5*m + n) :: ns)

#assert toBase10 [1, 6, 2] == 57

/--
`lastDigit n` returns the last SNAFU digit of the integer `n`: it is the integer in the range
`[-2, 2]` that is congruent to `n` modulo `5`.
-/
def lastDigit (n : Int) : Int :=
  let first := nonNegMod n 5
  if 3 ≤ first then first - 5 else first

/--
`toSnafuAux n` returns the list of SNAFU digits of the integer `n`, as integers in the range
`[-2, 2]`, most significant digit first.
-/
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

#assert (List.range 50).all fun x => toBase10 (toSnafuAux x) == x

/-- `toSnafu n` returns the string representing the integer `n` in SNAFU notation. -/
def toSnafu (n : Int) : String := .ofList ((toSnafuAux n).map parseBack)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : String :=
  toSnafu (dat.toList.map fun i => toBase10 <| i.toList.map parseMin).sum

#assert part1 atest == "2=-1=0"

solve 1 "2-=2-0=-0-=0200=--21"

/-!
#  Question 2

Day 25 has no second puzzle: the second star comes from having collected all the other stars.
-/

end AoC2022_Day25
