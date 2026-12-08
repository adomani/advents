import Advents.Utils
open Std

namespace AoC2026_Day08

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day08" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "Seed: abcde
Password start: 60
Password length: 8"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- A `State` is the string expanded so far, together with the data of the password. -/
structure State where
  /-- `chars` is the string expanded so far. -/
  chars : Array Char
  /-- `start` is the position of the first character of the password, counting from `1`. -/
  start : Nat
  /-- `lth` is the length of the password. -/
  lth : Nat
  /-- `step` is the number of expansion steps performed so far. -/
  step : Nat

/-- `toState dat` is the `State` given by the input `dat`, with the seed as its string. -/
def toState (dat : Array String) : State where
  chars := (dat[0]!.split ' ').toStringArray[1]!.foldl .push ∅
  start := dat[1]!.getNats[0]!
  lth := dat[2]!.getNats[0]!
  step := 0

/--
`step s` performs one expansion step: step number `k` (counting from `0`) appends the characters
at positions `k, k + 1,..., 2k` (counting from `0`) in reverse order.
-/
def step (s : State) : State :=
  {s with
    chars := s.chars ++ (s.chars.extract s.step (2 * s.step + 1)).reverse
    step := s.step + 1
  }

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : String := Id.run do
  let mut s := toState dat
  while s.chars.size < s.start + s.lth do
    s := step s
  return (Array.range' (s.start - 1) s.lth).foldl (·.push <| s.chars[·]!) ""

#assert part1 atest == "dceacbed"

solve 1 "gngnvpfmrjnvgjpf"

/-!
#  Question 2
-/

/--
`hop L N` is the position, counting from `0`, that the character at position `N` was copied from,
when the seed has length `L`.
Positions in the seed, that is, smaller than `L`, are returned unchanged.

If `N = L + n * (n - 1) / 2 + r`, with `0 ≤ r < n`, then the character at position `N` is the
`r`-th character appended by step `n - 1` and it is a copy of the one at position `2 * n - r - 2`.
The `while` loop finds `n`: it runs at most once.
-/
def hop (L N : Nat) : Nat := Id.run do
  unless L ≤ N do
    return N
  let q := N - L
  let mut n := (2 * q).sqrt
  while n * (n + 1) ≤ 2 * q do
    n := n + 1
  let r := q - n * (n - 1) / 2
  return 2 * n - r - 2

/--
`hopAll s N` follows the copies of the character at position `N` back to the seed of `s`, and
returns the position in the seed that it came from.
-/
def hopAll (s : State) (N : Nat) : Nat := Id.run do
  let L := s.chars.size
  let mut N := N
  while L ≤ N do
    N := hop L N
  return N

-- Tracing back agrees with the expansion of part 1, at every position of the test string.
#assert Id.run do
  let s := toState atest
  let mut big := s
  while big.chars.size < 5000 do
    big := step big
  return (List.range big.chars.size).all fun i => s.chars[hopAll s i]! == big.chars[i]!

/--
`password s` is the password of `s`, computed by tracing each of its characters back to the seed,
which is all that `s.chars` should contain.
It never expands the string.
-/
def password (s : State) : String := Id.run do
  let mut password : String := ""
  for i in [s.start - 1:s.start - 1 + s.lth] do
    let hopped := hopAll s i
    password := password.push s.chars[hopped]!
  return password

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : String :=
  let s := toState dat
  password {s with start := s.start + 10 ^ 14}

#assert part2 atest == "edebcaac"

solve 2 "vmfpmrjnvpfgmrjn"

end AoC2026_Day08
