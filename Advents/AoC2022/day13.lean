import Advents.Utils

namespace AoC2022_Day13

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day13" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "[1,1,3,1,1]
[1,1,5,1,1]

[[1],[2,3,4]]
[[1],4]

[9]
[[8,7,6]]

[[4,4],4,4]
[[4,4],4,4,4]

[7,7,7,7]
[7,7,7]

[]
[3]

[[[]]]
[[]]

[1,[2,[3,[4,[5,6,7]]]],8,9]
[1,[2,[3,[4,[5,6,0]]]],8,9]"

/-- An `HList` is either a natural number or a list of `HList`s. -/
inductive HList
  | fromNat : Nat → HList
  | fromList : List HList → HList
  deriving BEq, Inhabited

open HList

/-- A numeral `n` is the `HList` `fromNat n`. -/
instance (n : Nat) : OfNat HList n where
  ofNat := fromNat n

/-- If `α` coerces to `HList`, then so does `List α`, by applying `fromList`. -/
instance {α} [h : Coe α HList] : Coe (List α) HList where
  coe := fun l => fromList (l.map h.coe)

/-- A list of natural numbers coerces to the `HList` of the corresponding `fromNat`s. -/
instance : Coe (List Nat) HList where
  coe := fun l => fromList (l.map fromNat)

/--
`getNat ms` returns the natural number formed by the initial digits of `ms`, followed by the
remaining characters of `ms`.
-/
def getNat : List Char → Nat × List Char
  | ms => ((String.ofList (ms.takeWhile Char.isDigit)).toNat?.getD 0, ms.dropWhile Char.isDigit)

#assert getNat "123,45".toList == (123, ",45".toList)
#assert getNat ",45".toList == (0, ",45".toList)

/--
`countParens n cs` pairs each character of `cs` with the depth of the brackets that contain it,
starting at depth `n`.
An opening bracket counts as inside the brackets that it opens, a closing bracket as inside the
brackets that it closes.
-/
def countParens : Nat → List Char → List (Nat × Char)
  | _, []      => []
  | n, '['::cs => (n + 1, '[') :: countParens (n + 1) cs
  | n, ']'::cs => (n, ']') :: countParens (n - 1) cs
  | n, c::cs   => (n, c) :: countParens n cs

/--
`getParens L` splits `L` into the initial bracketed block of `L` and the remaining characters.
If `L` does not start with an opening bracket, then the initial block is empty.
-/
def getParens (L : List Char) : List Char × List Char :=
  if ! L[0]! == '[' then ([], L) else
  let cL := countParens 0 L
  ((cL.takeWhile (fun x => 1 ≤ x.1)).map Prod.snd, (cL.dropWhile (fun x => 1 ≤ x.1)).map Prod.snd)

#assert getParens "[1,[2],[],3,],".toList == ("[1,[2],[],3,]".toList, ",".toList)

/--
`readItems L` parses the comma-separated entries of `L` into a list of `HList`s.
Each entry is either a natural number or a bracketed list of comma-separated entries.
-/
partial def readItems : List Char → List HList
  | [] => []
  | L@('['::_) =>
    let (par, rest) := getParens L
    fromList (readItems (par.drop 1).dropLast) :: readItems (rest.drop 1)
  | L =>
    let (n, rest) := getNat L
    fromNat n :: readItems (rest.drop 1)

/-- `read str` parses the string `str`, representing a single packet, into an `HList`. -/
def read (str : String) : HList :=
  (readItems str.toList).headD default

#assert read "[1,[2,[3]],[],4]" == fromList [1, fromList [2, fromList [3]], fromList [], 4]

/--
`pairs dat` parses the input `dat` into the array of pairs of packets.
The pairs are separated by empty lines, the two packets of a pair are on consecutive lines.
-/
def pairs (dat : String) : Array (HList × HList) :=
  let pair := (String.splitOn dat "\n\n").map (fun y => String.splitOn y "\n")
  (pair.map fun p => (read p[0]!, read p[1]!)).toArray

/--
`digNat l r` digs simultaneously into `l` and `r` and returns the lists of natural numbers that
it finds in them, stopping as soon as one of the two lists runs out of entries.
A list that runs out first contributes no number, the other list contributes a `0`.
A natural number compared with a list is converted to the list containing only that number.
-/
partial def digNat : HList → HList → (List Nat) × List Nat
  | fromList (l::ls), fromList (m::ms) =>
    let (l1, m1) := digNat l m
    if l1.length == m1.length then
      let (l2, m2) := digNat (fromList ls) (fromList ms)
      (l1 ++ l2, m1 ++ m2)
    else
      (l1, m1)
  | fromNat n,   fromList l  => digNat (fromList [fromNat n]) (fromList l)
  | fromList l,  fromNat n   => digNat (fromList l) (fromList [fromNat n])
  | fromList [], fromList [] => ([], [])
  | fromList _,  fromList [] => ([0], [])
  | fromList [], fromList _  => ([], [0])
  | fromNat n,   fromNat m   => ([n], [m])

#assert digNat [1, 1, 3, 1, 1] [1, 1, 5, 1, 1] == ([1, 1, 3, 1, 1], [1, 1, 5, 1, 1])
#assert digNat [[1], [2, 3, 4]] (fromList [[1], 4]) == ([1, 2, 0], [1, 4])
#assert digNat [9] [[8, 7, 6]] == ([9], [8, 0])
#assert digNat (fromList [[4, 4], 4, 4]) (fromList [[4, 4], 4, 4, 4]) ==
  ([4, 4, 4, 4], [4, 4, 4, 4, 0])
#assert digNat [7, 7, 7, 7] [7, 7, 7] == ([7, 7, 7, 0], [7, 7, 7])
#assert digNat (fromList []) [3] == ([], [0])
#assert digNat (fromList [fromList [fromList []]]) (fromList [fromList []]) == ([0], [])

/--
`anc l r` returns whether the packets `l` and `r` are in the right order, comparing
lexicographically the lists of natural numbers that `digNat` extracts from them.
-/
partial def anc (l r : HList) : Bool :=
  let (l1, r1) := digNat l r
  match l1, r1 with
    | [], _ => true
    | _, [] => false
    | x::xs, y::ys => x < y || (x == y && anc xs ys)

-- the first seven pairs of packets of the example
#assert anc [1, 1, 3, 1, 1] [1, 1, 5, 1, 1]
#assert anc [[1], [2, 3, 4]] (fromList [[1], 4])
#assert !anc [9] [[8, 7, 6]]
#assert anc (fromList [[4, 4], 4, 4]) (fromList [[4, 4], 4, 4, 4])
#assert !anc [7, 7, 7, 7] [7, 7, 7]
#assert anc (fromList []) [3]
#assert !anc (fromList [fromList [fromList []]]) (fromList [fromList []])

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat := Id.run do
  let pinp := pairs dat
  let mut con := 0
  for i in [0:pinp.size] do
    let comp := anc pinp[i]!.1 pinp[i]!.2
    if comp then con := con + (i + 1)
  return con

#assert part1 test == 13

solve 1 6101 file

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : String) : Nat :=
  let (a1, a2) := (pairs dat).unzip
  let m1 := fromList [fromList [2]]
  let m2 := fromList [fromList [6]]
  let soList := (a1 ++ a2 ++ #[m1, m2]).qsort anc
  let s1 := (soList.takeWhile (! · == m1)).size
  let s2 := (soList.takeWhile (! · == m2)).size
  (s1 + 1) * (s2 + 1)

#assert part2 test == 140

solve 2 21909 file

end AoC2022_Day13
