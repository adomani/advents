import Advents.Utils

namespace AoC2022_Day21

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day21" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "root: pppw + sjmn
dbpl: 5
cczh: sllz + lgvd
zczc: 2
ptdq: humn - dvpt
dvpt: 3
lfqf: 4
humn: 5
ljgn: 2
sjmn: drzm * dbpl
sllz: 4
pppw: cczh / lfqf
lgvd: ljgn * ptdq
drzm: hmdt - zczc
hmdt: 32"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`monkey udata S` returns the number yelled by the monkey `S`.

The list `udata` contains, for each monkey, a list whose first entry is the name of the monkey
and whose second entry is the job of the monkey.
-/
partial def monkey (udata : List (List String)) (S : String) : Int :=
  let inp := (udata.filter (fun x => x[0]! == S))[0]![1]!
  let XopY := String.splitOn inp " "
  match XopY with
    | [X, "+", Y] => monkey udata X + monkey udata Y
    | [X, "-", Y] => monkey udata X - monkey udata Y
    | [X, "*", Y] => monkey udata X * monkey udata Y
    | [X, "/", Y] => monkey udata X / monkey udata Y
    | [X]         => X.toInt!
    | _           => unreachable!

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Int :=
  let splinp := dat.toList.map (fun x => String.splitOn x ": ")
  monkey splinp "root"

#assert part1 atest == 152

solve 1 38914458159166

/-!
#  Question 2
-/

/--
`monkeyRat udata n S` returns the rational number yelled by the monkey `S`, assuming that the
monkey `humn` yells `n`.

The list `udata` is as in `monkey`.
-/
partial def monkeyRat (udata : List (List String)) (n : Rat) (S : String) : Rat :=
  if S == "humn" then n else
  let inp := (udata.filter (fun x => x[0]! == S))[0]![1]!
  let XopY := String.splitOn inp " "
  match XopY with
    | [X, "+", Y] => monkeyRat udata n X + monkeyRat udata n Y
    | [X, "-", Y] => monkeyRat udata n X - monkeyRat udata n Y
    | [X, "*", Y] => monkeyRat udata n X * monkeyRat udata n Y
    | [X, "/", Y] => monkeyRat udata n X / monkeyRat udata n Y
    | [X]         => Rat.ofInt X.toInt!
    | _           => unreachable!

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.

The difference between the numbers yelled by the two monkeys that `root` listens to is an affine
function of the number yelled by `humn`.
We evaluate it at `0` and at `1` and find the value of `humn` where it vanishes.
-/
def part2 (dat : Array String) : Int :=
  let splinp := dat.toList.map (fun x => String.splitOn x ": ")
  let rootJob := String.splitOn (splinp.filter (fun x => x[0]! == "root"))[0]![1]! " "
  let diff (n : Rat) : Rat := monkeyRat splinp n rootJob[0]! - monkeyRat splinp n rootJob[2]!
  let res := diff 0 / (diff 0 - diff 1)
  -- the value of `humn` that we found is an integer
  if res.den == 1 then res.num else panic! s!"The solution {res} is not an integer!"

#assert part2 atest == 301

solve 2 3665520865940

end AoC2022_Day21
