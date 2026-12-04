import Advents.Utils

namespace AoC2022_Day11

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day11" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "Monkey 0:
  Starting items: 79, 98
  Operation: new = old * 19
  Test: divisible by 23
    If true: throw to monkey 2
    If false: throw to monkey 3

Monkey 1:
  Starting items: 54, 65, 75, 74
  Operation: new = old + 6
  Test: divisible by 19
    If true: throw to monkey 2
    If false: throw to monkey 0

Monkey 2:
  Starting items: 79, 60, 97
  Operation: new = old * old
  Test: divisible by 13
    If true: throw to monkey 1
    If false: throw to monkey 3

Monkey 3:
  Starting items: 74
  Operation: new = old + 3
  Test: divisible by 17
    If true: throw to monkey 0
    If false: throw to monkey 1"

/-- `findMax l` returns the largest element of the list `l`, or `0` if `l` is empty. -/
def findMax : List Nat → Nat
  | (a::as) => let A := findMax as; max a A
  | _       => 0

/-- `remove a l` removes the first occurrence of `a` from the list `l`, if there is one. -/
def remove : Nat → List Nat → List Nat
  | _, []    => []
  | a, b::bs => if a = b then bs else b::remove a bs

/--
`topElts n l` returns the `n` largest elements of the list `l`, largest first.
If `l` has fewer than `n` elements, then it returns all of them.
-/
def topElts : Nat → List Nat → List Nat
  | _, []  => []
  | 0, _   => []
  | n+1, l => let L := findMax l; L::topElts n (remove L l)

/-- `newSplit sep S` splits each string in `S` at the separator `sep` and joins the results. -/
def newSplit (sep : String) (S : List String) : List String :=
  (S.map fun s => s.splitOn sep).flatten

/-- `newSplits seps w` splits the strings in `w` at each one of the separators in `seps`. -/
def newSplits : List String → List String → List String
  | [],    w => w
  | s::ss, w => newSplits ss (newSplit s w)

/-- `sq x` is the square of `x`. -/
def sq (x : Nat) : Nat := x ^ 2

/--
`pm M` parses the description `M` of a monkey.
It returns the pair consisting of
* the list of the natural numbers appearing in `M`: the worry levels of the items, the number in
  the operation (if there is one), the divisor of the test and the two target monkeys;
* the operation, encoded as an `Option Bool`:
  * `some true` means `+`;
  * `some false` means `*`;
  * `none` means `· ^ 2`.
-/
def pm (M : String) : (List Nat) × Option Bool :=
  let ini := (newSplits [", ", " "] (M.splitOn "\n"))
  (((ini.map fun s => if s.isNat then some s.toNat! else none).filter (· ≠ none)).map Option.get!,
    if (ini.filter (· == "old")).length == 2 then none
    else some (M.splitOn.filter (· == "*")).isEmpty)

/--
`pmFun1 M` converts the output `M` of `pm` into the pair consisting of
* the list of the worry levels of the items of the monkey;
* the function that takes a worry level and returns the pair consisting of the monkey to which the
  item is thrown and the new worry level, after the operation and the division by `3`.
-/
def pmFun1 (M : (List Nat) × Option Bool) : (List Nat) × (Nat → (Nat × Nat)) :=
  let (nos, cond) := M
  let mod := nos[nos.length - 3]!
  let fad := nos[nos.length - 4]!
  let nW := fun x => (match cond with
      | none        => sq
      | some isAdd? => if isAdd? then fad.add else fad.mul) x / 3
  let oldWorry := M.1.take (M.1.length - if M.2.isSome then 4 else 3)
  let fuw := fun w => let nw :=  (nW w)
    (if nw % mod = 0 then M.1[M.1.length - 2]! else M.1[M.1.length - 1]!, nw)
  (oldWorry, fuw)

/--
`monUpdate L mv` appends the worry level `mv.2` to the list of items of monkey `mv.1` in `L`.
-/
def monUpdate (L : List (List Nat)) (mv : Nat × Nat) : List (List Nat) :=
  L.take mv.1 ++ [L[mv.1]! ++ [mv.2]] ++ L.drop (mv.1 + 1)

/-- `monRec L mvs` performs all the updates `mvs` on `L`, using `monUpdate`. -/
def monRec (L : List (List Nat)) : List (Nat × Nat) → List (List Nat)
  | []      => L
  | m::ms => monRec (monUpdate L m) ms

/--
`oneMonkey j fns D` lets the monkey `j` inspect and throw all its items.
The list `fns` contains the functions computing the target monkey and the new worry level and
`D` contains the lists of items of the monkeys.
-/
def oneMonkey (j : Nat) (fns : List (Nat → Nat × Nat)) (D : List (List Nat)) : List (List Nat) :=
  let mvs := D[j]!.map fns[j]!
  monRec (D.take j ++ [[]] ++ D.drop (j + 1)) mvs

/--
`oneRound' fns D` performs one round of the monkeys' throws.
The last entry of `D` is the tally of the items inspected so far by each monkey,
the other entries are the lists of items of the monkeys.
-/
def oneRound' (fns : List (Nat → Nat × Nat)) (D : List (List Nat)) : List (List Nat) :=
  Id.run do
    let mut tally := []
    let mut new := D.take (D.length - 1)
    for i in [0:D.length - 1] do
      tally := tally ++ [new[i]!.length]
      new := oneMonkey i fns new
    return new ++ [D.getLast!.zipWith (· + ·) tally]

/-- `manyRounds' fns D n` performs `n` rounds of the monkeys' throws, using `oneRound'`. -/
def manyRounds' (fns : List (Nat → Nat × Nat)) : List (List Nat) → Nat → List (List Nat)
  | D, 0     => D
  | D, n + 1 => manyRounds' fns (oneRound' fns D) n

/--
`monkeyBusiness inp rds fufu` returns the product of the numbers of items inspected by the two
most active monkeys, after `rds` rounds, where `fufu` converts the output of `pm` into the
worry levels of the items and the function that throws them.
-/
def monkeyBusiness (inp : String) (rds : Nat)
    (fufu : (List Nat) × Option Bool → (List Nat) × (Nat → (Nat × Nat))) : Nat :=
  let (obMo, fuMo) := (((inp.splitOn "\n\n").map pm).map fufu).unzip
  let mob := (manyRounds' fuMo (obMo ++ [[0,0,0,0,0,0,0,0]]) rds).getLast!
  let fin1 := topElts 2 mob
  fin1.prod

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat := monkeyBusiness dat 20 pmFun1

#assert part1 test == 10605

solve 1 69918 file

/-!
#  Question 2
-/

/--
`modul` is the product of the divisors in the tests of the monkeys of the input:
`2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 = 9699690`.
Reducing the worry levels modulo `modul` does not change the outcome of any test.
-/
def modul := 9699690

/--
`pmFun2 M` converts the output `M` of `pm` into the pair consisting of
* the list of the worry levels of the items of the monkey;
* the function that takes a worry level and returns the pair consisting of the monkey to which the
  item is thrown and the new worry level, after the operation and the reduction modulo `modul`.
-/
def pmFun2 (M : (List Nat) × Option Bool) : (List Nat) × (Nat → (Nat × Nat)) :=
  let (nos, cond) := M
  let mod := nos[nos.length - 3]!
  let fad := nos[nos.length - 4]!
  let nW := fun x => (match cond with
      | none        => sq
      | some isAdd? => if isAdd? then fad.add else fad.mul) x
  let oldWorry := M.1.take (M.1.length - if M.2.isSome then 4 else 3)
  let fuw := fun w => let nw :=  (nW w) % modul
    (if nw % mod = 0 then M.1[M.1.length - 2]! else M.1[M.1.length - 1]!, nw)
  (oldWorry, fuw)

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : String) : Nat := monkeyBusiness dat 10000 pmFun2

solve 2 19573408701 file

end AoC2022_Day11
