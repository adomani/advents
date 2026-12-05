import Advents.Utils
open Std

namespace AoC2026_Day05

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day05" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "[9] [*9] [/2] [1->9] [oct] [bksp]"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`parse s` converts the space-separated buttons in `s` into the operations they perform
on the displayed number `n`.
* `[d]` appends the digit `d`: `n * 10 + d`.
* `[*d]` multiplies by `d`.
* `[/d]` divides by `d`, rounding down.
* `[a->b]` replaces every digit `a` of `n` by `b`.
* `[oct]` writes `n` in base `8` and reads the digits back in base `10`.
* `[bksp]` removes the last digit: `n / 10`.

It panics on any other button.
-/
def parse (s : String) : Array (Nat → Nat) :=
  let buttons := (s.trimAscii.split ' ').toStringArray
  buttons.foldl (init := #[]) fun ops b =>
    match b.chars.toArray with
    | #['[', A, ']'] =>
      ops.push (· * 10 + ("".push A).toNat!)
    | #['[', '*', A, ']'] =>
      ops.push (· * ("".push A).toNat!)
    | #['[', '/', A, ']'] =>
      ops.push (· / ("".push A).toNat!)
    | #['[', A, '-', '>', B, ']'] =>
      ops.push fun n =>
        Nat.ofDigitChars 10 ((Nat.toDigits 10 n).map (fun x =>
          if x == A then B else x
        )) 0
    | #['[', 'o', 'c', 't', ']'] =>
      ops.push fun n =>
        Nat.ofDigitChars 10 (Nat.toDigits 8 n) 0
    | #['[', 'b', 'k', 's', 'p', ']'] =>
      ops.push (· / 10)
    | _ =>
      panic! "Not a valid button!"

/--
`part1 dat` takes as input the input of the problem and returns the solution to part 1.

Starting from `0`, it is the sum of the distinct numbers reachable with at most `3` presses.
-/
def part1 (dat : String) : Nat := Id.run do
  let buts := parse dat
  let mut tot : HashSet Nat := {0}
  for _ in [:3] do
    let mut newLayer : HashSet Nat := ∅
    for op in buts do
      newLayer := tot.fold (init := newLayer) (·.insert <| op ·)
    tot := tot ∪ newLayer
  return tot.fold (· + ·) 0

#assert part1 test == 4268

solve 1 18997 file

/-!
#  Question 2
-/

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

Starting from `0`, it is the sum of the distinct numbers reachable with any number of presses.
Numbers with at least 5 digits are discarded, so no sequence of presses passes through them.
The loop stops when a round of presses adds no new number.
-/
def part2 (dat : String) : Nat := Id.run do
  let buts := parse dat
  let mut tot : HashSet Nat := {0}
  let mut curr := tot.size
  while true do
    let mut newLayer : HashSet Nat := ∅
    for op in buts do
      newLayer := tot.fold (init := newLayer) fun acc n =>
        let opn := op n
        if opn < 10^4 then
          acc.insert opn
        else
          acc
    tot := tot ∪ newLayer
    if tot.size == curr then
      return tot.fold (· + ·) 0
    curr := tot.size
  return tot.fold (· + ·) 0

#assert part2 test == 35332647

solve 2 41593922 file

end AoC2026_Day05
