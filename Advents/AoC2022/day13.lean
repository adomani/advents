import Advents.Utils

namespace AoC2022_Day13

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day13" : FilePath).withExtension "input"

/-!
#  Question 1
-/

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
`l ++ r` joins two `HList`s: if they are both lists, then it concatenates them,
otherwise it returns the list with entries `l` and `r`.
-/
instance : HAppend HList HList HList where
  hAppend
   | fromNat n,  fromNat m  => fromList [fromNat n, fromNat m]
   | fromList L, fromNat m  => fromList [fromList L, fromNat m]
   | fromNat m,  fromList L => fromList [fromNat m, fromList L]
   | fromList L, fromList M => fromList (L ++ M)

/--
`read L` is an attempt at parsing the characters `L` into an `HList`.

It splits the inside of the initial bracketed block at every comma, parses each piece and joins
the results with `++`.
This does not parse nested lists correctly: the commas of a nested list also split it, and
`++` nests the entries, so that `read "[1,2,3]".toList` is `[[1, 2], 3]`.
For this reason, the solution below uses the pasted input `pinp` instead.
-/
partial def read : List Char → HList
  | [] => fromList []
  | L@('['::_) =>
    let (par, rest) := getParens L
    let parsedPar :=
      (String.splitOn (String.ofList (par.drop 1).dropLast) ",").map (read ∘ String.toList)
    let joinedPar := match parsedPar with
      | [] => fromList []
      | c::cs => cs.foldl (fun x y => x ++ y) c
    if rest == [] then joinedPar else joinedPar ++ read (rest.drop 1)
  | L =>
    let (n, rest) := getNat L
    if rest == [] then fromNat n else fromNat n ++ read (rest.drop 1)

/--
`introIparAux cs` converts the characters `cs` of a packet into Lean syntax for an `HList`,
by writing `fromList` before every opening bracket.
-/
def introIparAux : List Char → String
  | []      => ""
  | '['::cs => "fromList [" ++ introIparAux cs
  | c::cs   => String.ofList [c] ++ introIparAux cs

/-- `introIpar str` converts the packet `str` into Lean syntax for an `HList`. -/
def introIpar (str : String) : String :=
  introIparAux str.toList

/--
`ipar` is an older name of `fromList`: when the input was converted to `pinp`,
`introIparAux` wrote `ipar` before every opening bracket.
-/
def ipar : List HList → HList := fromList

set_option maxRecDepth 10000 in
/--
`pinp` is the input of the problem: each packet was converted into Lean syntax by `introIpar`
and the result was pasted here.
-/
def pinp : Array (HList × HList) := #[
(ipar [ipar [],ipar [10,3,10,9]],
  ipar [ipar [ipar [7]],ipar []]),
(ipar [ipar [ipar [4],ipar [ipar [9,9,4,10,8],ipar [2,2,4,8,5],10,ipar [4,4,10,7,2]],5,7,7]],
  ipar [ipar [0,ipar [ipar [3,3,7],6,2,2],9,ipar [ipar [9,3,1,6],ipar [8,10]],0],ipar [ipar [4,ipar [9,7,2,3]],4,0]]),
(ipar [ipar [10],ipar [],ipar [ipar [ipar [6,5,2]],ipar [6,1,4,2,2],2,1],ipar [],ipar [2,2,ipar [ipar [10,8,5],5,ipar [5]]]],
  ipar [ipar [6],ipar [],ipar [10,3,ipar [4],9,ipar [ipar [10,0,9,5]]],ipar [ipar [ipar [3,10],ipar [10,2,8,5],0,7],1,ipar [ipar [],4,3],2,6]]),
(ipar [ipar [ipar [ipar [9,5,7,0,7],ipar [10,0]],9,ipar [],ipar [ipar [],ipar [],4,4,ipar [0,3,9]]],ipar [ipar [0,ipar [],ipar [4,7,6,3,7],5,ipar [9,3,5,7]],7],ipar [4,ipar [],7]],
  ipar [ipar [ipar [5],ipar [3,ipar [6,8],ipar [2,9,3],1,ipar [8,8,4,4]],ipar [ipar [1,9],ipar [6,7,6,8]]],ipar [ipar [1],ipar [3,ipar [2],ipar [3]],ipar [ipar [],5,0,ipar [2,8],ipar [9,5,4]]],ipar [7,6,6,10],ipar [5,ipar [5,ipar [9],ipar [2,10,7],10,ipar [2,3]]]]),
(ipar [ipar [3,10,9,7],ipar [ipar [ipar [0],ipar []],ipar [ipar [9,5,4],0,ipar [3],9,ipar [2,5]],6],ipar [9,0,8,3,0],ipar [7,8,6,8]],
  ipar [ipar [],ipar [3,ipar [ipar [],ipar [9,0],10,ipar [6,1,2],5]],ipar [],ipar [6,3,ipar [ipar [7,5,0,5]],10],ipar [ipar [1,3,7]]]),
(ipar [ipar [9,5,3,10,ipar [ipar [3,8,10]]],ipar []],
  ipar [ipar [1,ipar [ipar [8],ipar [6,3,1,7],7,5],ipar [],7,ipar [7,5,10,ipar [],9]],ipar [ipar [ipar [6],6,6],7]]),
(ipar [ipar [ipar [ipar [2,6,1],ipar [3,9],ipar []],ipar [9,5,ipar [3,10,4,6]],3],ipar [ipar [2,ipar [6,3,10]],ipar [0],6,2,ipar [ipar [6],ipar [],0,1]]],
  ipar [ipar [8],ipar [0,ipar [0,ipar [],ipar []]],ipar [6,ipar [ipar [8,6,3,4,3],8],1,ipar [10,3,4,ipar [1,6,10]]],ipar [ipar [],ipar [8,8],3],ipar [5,ipar [ipar [7,3,6,9],ipar [5,4],1],ipar [ipar [1,0,2,9],0,9,ipar [8,8,3,10],ipar [4,7,4]],ipar [ipar [2,9]]]]),
(ipar [ipar [],ipar [7],ipar [ipar [6,ipar [],5,2],ipar [4]],ipar [ipar [ipar [7,7,2,6],ipar [3,9,1],ipar [3,6,8,7,4]],ipar [ipar [2],5],ipar [5,2,ipar [3],1,10],ipar [],ipar []],ipar []],
  ipar [ipar [0,9,ipar [ipar [8,7,9,4],ipar [7],ipar [4,1,1,10],ipar [7,3,8,6]]]]),
(ipar [ipar [7,ipar [8,0,ipar [5,9],5,ipar [3,2,2]],1],ipar [ipar [],ipar [ipar [4,3,5,6,1]],ipar [10,ipar [2]],5],ipar [ipar [ipar [2,4,0,5]],ipar [2,4,ipar [0,8,10,2],ipar [5,10,9],7],4,ipar [ipar [],0]]],
  ipar [ipar [ipar [ipar [2,6,9,5],ipar [5,5,0,9],ipar [5],0],ipar [4,ipar [7,7,8,7],ipar [6,0,1],2]],ipar [ipar [6,ipar [1],ipar [9,4,1,1],7,ipar [5,3]],8,ipar [ipar [4]],ipar [ipar [10,9],9,4,2,ipar [9,3]],9]]),
(ipar [ipar [ipar [],6,ipar []],ipar [ipar [ipar [10,0,2,5]],5,ipar []],ipar [6],ipar [9,9]],
  ipar [ipar [ipar [ipar [0],ipar [7,6,10,3],0]],ipar [0,2,7,8],ipar [ipar [],ipar [6,9,3,3,8],ipar [8,ipar [9,6],1],3],ipar [],ipar []]),
(ipar [ipar [],ipar [0,0,2],ipar [9,7,ipar [ipar [5,1,8,6,2],ipar [3,7,9,2,4],10,ipar [0,1,8,6,3]]],ipar [9]],
  ipar [ipar [ipar [ipar [8,9,8],9,ipar [4,10],0]],ipar [ipar [8],7,ipar [],10],ipar [ipar [4,ipar [5,3],ipar [3,9,3,8,6],2],9,ipar [ipar [1,0],ipar [6,10,1]],3]]),
(ipar [ipar [ipar [ipar [7,9,6,9,7],5,7,ipar [7,4,2,7]],9],ipar [2,6]],
  ipar [ipar [],ipar [ipar [ipar [4],5,ipar [8,3,2,8],9,2],ipar [2,ipar [0],ipar [2,9,5,0,4],2,ipar [9,1,0,0]],1,3,4],ipar [6],ipar [ipar [10,10,5],9,ipar [8,0,ipar [],ipar [8]]],ipar [ipar [ipar [2,2,6]],ipar [],10,3,9]]),
(ipar [ipar [],ipar [ipar [ipar [3,9],7],ipar [ipar [1,8,4,8],ipar [4,4,3,5,10],ipar [5,1,10,3]]],ipar [ipar [ipar [1,10,5]],4],ipar [ipar [ipar [8,8,7,7,7],ipar [6,3,5,4],2,4],ipar [ipar [0,5,10],10,4,6,6],8],ipar [ipar [],5,5,7,10]],
  ipar [ipar [8,5,2,2,4],ipar [ipar [4,3],ipar [ipar [],ipar [7,8]],ipar [ipar [10,1,4,3],ipar [10],ipar [3,6],ipar [7,8,9],9]],ipar [ipar [6,ipar [1,6,1]],ipar [ipar [4],ipar [0,10,6,6,10],3,10],5,5],ipar [3,6,ipar [3,ipar [9,0,9,0,7],9,8,ipar [8,3,3,9]]]]),
(ipar [ipar [ipar [9]],ipar [ipar [],ipar [6],ipar [3,4,7]],ipar [8],ipar [8,6,ipar [],ipar [ipar [],10,0,6],ipar [ipar [10,6,4],3]]],
  ipar [ipar [7,ipar [],ipar [9,ipar [4,2],ipar [8,2,0]]],ipar [8,5,ipar [10,ipar [6,8],ipar [0,2,4,6,0],6,6],8],ipar [2,ipar [ipar [7,1],ipar [10],1,ipar [6,7,3],4],ipar [ipar [5,3,0]],ipar [2,ipar [2,10,2,5,1],10,10,ipar []]],ipar [7,1,0]]),
(ipar [ipar [3,1,2,10,1],ipar [7,ipar [ipar [3,5,9]]],ipar [5,ipar [1],6,3],ipar [3,ipar [ipar [],1,1,9,ipar [4]]]],
  ipar [ipar [ipar [ipar [3,7,9,7]],ipar [ipar [],6,7,2],ipar [],ipar [ipar [5],3,ipar [2,4,5,9,7],ipar [6]]],ipar [ipar [8,2,7,3,ipar []],5],ipar [ipar [3,7,ipar [0],1,5],8],ipar [ipar [],ipar [ipar [6,6,3,1],6,ipar [3],10,3],ipar [ipar [5],ipar [2,2,7,1,5],0],0]]),
(ipar [ipar [ipar [9],ipar [ipar [9,10,7,9,7],ipar [10,0]]],ipar [8],ipar [ipar [ipar [2,4,4,6,9],7,ipar [10,4],3,6],8,ipar [1,10,ipar [0,7,7,7]]],ipar [10,ipar [1,ipar [3,4,7,3,0],4],ipar [ipar [6],10],ipar [ipar [0],8,4,ipar [3],ipar [1,5,6,5]]],ipar [ipar [2,ipar [2,6,10,2,5],6],ipar [4,ipar [7,3,0,9,4],ipar [0],ipar [8]],ipar [10,1],0,5]],
  ipar [ipar [4,10],ipar [ipar [5,ipar [10],ipar [],9,2]],ipar [ipar [ipar [2],ipar [10,2,2]],ipar [0],ipar [ipar [8,7],5,ipar [5,2,7,0],10,ipar [8,1,2,3,3]]]]),
(ipar [ipar [ipar [],10,ipar [ipar [7,5,0],ipar [9,5]]],ipar [9,10,ipar [ipar [0,10,9,3,2],ipar [0,10,0,6,7],3],ipar [8],ipar [ipar [],ipar [10,4,4,5,8],3,ipar [8],4]],ipar [2]],
  ipar [ipar [10,ipar [0,9,ipar [4,4,6,5,7]],4],ipar [6,ipar [3],3,ipar [ipar [7],1,5,4]]]),
(ipar [ipar [ipar [ipar [],ipar [7,4,7,5],4],ipar [ipar [0,2,8,6,8],6,10],ipar [],4,ipar [0,ipar [7,9,4,7],2,9]]],
  ipar [ipar [ipar [ipar [],5,ipar [5],8,ipar [3,10,5,0]]],ipar [ipar [],6],ipar [6,6,9,ipar [ipar [10,7,0,3,2],ipar [9,6,1,5],9,8],ipar [ipar [7,7,0],3,ipar [],ipar [5,7,5,4,4]]],ipar [0,ipar [ipar [3,5,9],ipar [6,0],ipar [],ipar [5]],3,ipar [],5]]),
(ipar [ipar [6,ipar [0,ipar [],8,8,ipar [8,9,5,6]]],ipar [ipar [ipar [4],ipar [0,8],6,ipar [5,0]],2,ipar [ipar [7,6],ipar [5],9,ipar [3,2,3],3]],ipar [6,ipar [ipar [],8,ipar [10,9,10,6,0],2],ipar [7,3,ipar [10,2,2,9,1]],ipar [5,8],ipar [8]],ipar [ipar [ipar [3],ipar [6,9,1,10,10]],ipar [ipar []],5,8,ipar [3,ipar [8],ipar [6,0,3],ipar [9],ipar [0,9,2,8,8]]],ipar [ipar [4,3,ipar [],0,0],ipar [4,4,ipar [10,9,2,9]],10,ipar []]],
  ipar [ipar [ipar [1,4,4],9,ipar [ipar [5,1,1,8],ipar [9,8,10,1],5,ipar [1],4]],ipar [ipar [ipar [8,0,4,4,0]],2,ipar [ipar [7],6,1,2,7],5]]),
(ipar [ipar [],ipar []],
  ipar [ipar [],ipar [5]]),
(ipar [ipar [5,ipar [ipar [10,8],8,8,5],4],ipar [],ipar [1,6,2]],
  ipar [ipar [ipar [ipar [7,6,1,9,4],ipar [],ipar [0,3,3]],ipar [ipar [3,10,0,3,8],7,ipar [],5,ipar [2,4,6,0]],ipar [10,2,8],0,8],ipar [6,6,ipar [6,10,5,9,ipar [2,0,6]],ipar [9,7,3]]]),
(ipar [ipar [ipar [ipar [10,6],ipar [10,8],ipar [7,9,2,5,2]]],ipar [ipar [],4],ipar [8,ipar [ipar []],7,ipar [ipar [6,6],ipar [7,1,0,7,2]]]],
  ipar [ipar [ipar [ipar [4,1,0,0],ipar [],ipar [0,7,3],ipar [9],ipar [3,3,1,6]],ipar [0,1,ipar [10,2,0,7]],7,ipar [ipar [5],ipar [0,2,8],4]],ipar []]),
(ipar [ipar [],ipar [ipar [4,5,ipar [8,4,2],1]],ipar [ipar [],7,ipar [0],ipar [5],8],ipar [ipar [8,2,ipar []]]],
  ipar [ipar [8,6],ipar [ipar [ipar [4,1],ipar [],ipar [5,0],5]],ipar []]),
(ipar [ipar [9,ipar [8,ipar [7,6],ipar [9]]]],
  ipar [ipar [],ipar [ipar [1,10,ipar [0,8],8,7],2,ipar [1,ipar [9,5,10,1,1],4],ipar [10,ipar [1,2,4],5]],ipar [5,ipar [ipar [6,8],8,ipar [9,4]],3],ipar [4,8,ipar [ipar [8,5,10,2,5]]],ipar [8,4,ipar [],ipar [],ipar [ipar [7,3,1,4],ipar [10,1,6]]]]),
(ipar [ipar [4,ipar [4,ipar [0,10,6,5],ipar [2,2,7,7],8,ipar [6,8]]],ipar [10,4,6],ipar [ipar []]],
  ipar [ipar [6,6],ipar [],ipar [2,ipar [ipar [2,1,1,8,7],ipar [],ipar [5,8,8],ipar [8,7,0,7,8]],6],ipar [7,ipar [2,ipar [8,6,1,5,0],ipar [2,9],9],ipar [ipar [2,0,4],3,ipar [5,4],ipar []],ipar [1,ipar [10,0],10,ipar []],4],ipar [ipar [ipar [6,0,10],ipar [8,8]],10,ipar [3,ipar [10,1,7,5,9],10,ipar [5,4,0,2,4]],6]]),
(ipar [ipar [6,ipar [],ipar [ipar [8,3,9],ipar []]],ipar [8,ipar []],ipar [ipar [ipar [2,2,6],ipar [9,3],1,0,2],ipar [9,2,2,ipar [10,4]],1,ipar [7,5,ipar [1,8,5,9,9],ipar [4,6,8,6,4],4]],ipar [5,2,ipar [1,9,1,ipar [7,9,8,1]]]],
  ipar [ipar [2,ipar [ipar [7,8],1,2,ipar [7,10,2],0]],ipar [8],ipar [4],ipar [4,7],ipar [ipar [ipar [],0]]]),
(ipar [ipar [1],ipar [1,3,ipar [2],3],ipar [ipar [ipar [],ipar [7,10,5,8],ipar [3,6,4],5,9],7,7]],
  ipar [ipar [1,ipar [5,ipar [],9,ipar [0,4,0,2],5],2,ipar [ipar [2,2,6,8],ipar [2,5,10,3,10],ipar [8,0,1]]],ipar [10,ipar [ipar [],3,5,ipar [7,4,2,0]],0],ipar [ipar [0,5],6,1,ipar [0]]]),
(ipar [ipar [0,5,ipar [ipar [2,2,5]],1,ipar []],ipar [],ipar [2,ipar [ipar [1,5,0,3,2]],9],ipar []],
  ipar [ipar [ipar []],ipar [ipar [9,ipar [10,6],7,ipar [0,2,4,10,7],ipar [10,8]],ipar [ipar [3,3,10,10],ipar [],ipar [9],10,ipar [1,7,7]],4]]),
(ipar [ipar [],ipar [],ipar [],ipar [7,ipar [ipar [5],7,ipar [],0],ipar [ipar [2,5,9]],ipar [ipar [5,8,6,6,2],ipar [7]]]],
  ipar [ipar [ipar [ipar [],ipar [9],ipar [],ipar []],2],ipar [ipar [8,ipar [],ipar [9,9,6,9],ipar [],ipar [2,1,4,6]]]]),
(ipar [ipar [2,ipar [],ipar [6],ipar [7,4,4]]],
  ipar [ipar [ipar [ipar [3,1],ipar [7,3,10,0],6],ipar [ipar [5,7,6]],ipar [3],0],ipar [ipar [],2,ipar [ipar [9,0,0,0],3,5,5]],ipar [5,1],ipar [6,ipar [5,6,4],ipar [8,ipar [6,4],ipar [10]],ipar [10,10],ipar [5]]]),
(ipar [ipar [ipar [ipar [9,1],5,ipar []],ipar [],ipar [ipar [9,3],ipar [],2,5],8,3],ipar [ipar [7,9,ipar [0,5]]],ipar [ipar [ipar [4,3,10,4],8,4],ipar [],2,ipar [5,7,ipar [],9]],ipar [6]],
  ipar [ipar [ipar [ipar [2,0],ipar [1,4,5],4,ipar []],3]]),
(ipar [ipar [ipar [ipar [],4],1,ipar [ipar [],ipar [1,2,7,7],ipar [],ipar [0,1,1],ipar []]],ipar [10,9,ipar [ipar [8,4,5,1],10,6]]],
  ipar [ipar [ipar [2,ipar [],4,ipar [0,7,7,6],5],ipar [ipar [4,2,3],ipar [2,3,7],ipar [1],3]],ipar []]),
(ipar [ipar [ipar [5,5],ipar [],ipar [],ipar [3]],ipar [ipar [1,ipar [7,5,1,0],ipar [5,7,7,6],2,ipar [0,5,0,0]],ipar [ipar [],ipar [9,4,3,1],6,ipar [],ipar []],9],ipar []],
  ipar [ipar [ipar [2],ipar [2],4],ipar [5,7,4,4]]),
(ipar [ipar [5],ipar [],ipar [ipar [ipar [],3],ipar [2,6,ipar [],7,ipar [6,4]]],ipar [9,ipar [ipar [8],ipar [2,10],ipar [4,9,0,2],ipar [0,10,1]],ipar [6,8,0],ipar [ipar [7,2,1],6,5]],ipar [3,ipar [3,ipar [2,6,5,5,8],ipar [10,4,1],ipar [],5]]],
  ipar [ipar [10,ipar [7,1,3,1],9,2,ipar [ipar [0,1,4,10],ipar [7,5,0,6],ipar [],1]],ipar [5,ipar [0],6,3],ipar [ipar [0,2,3,ipar [10,8,2,3]]],ipar [5,2,8,3,5],ipar [5,ipar [],ipar [3,0],ipar [0,1,9,ipar [8],ipar [6,3,3,4,3]]]]),
(ipar [ipar [9,ipar [4,ipar [3,4,7,2],6],5,1],ipar [],ipar [ipar [4],ipar [ipar [6],8,0,0],ipar [4,ipar [10],9,8,ipar [0,10,7]],ipar [3],ipar [ipar [3,3,7,3],7,7,ipar [8,7,6,4,1],ipar [8,7,9]]]],
  ipar [ipar [ipar [2,6,9,ipar [4,10,8]],ipar [ipar [8,5,8,6],ipar [0,6,2,3,3],9],ipar [9],7,6]]),
(ipar [ipar [7,0]],
  ipar [ipar [ipar [ipar [5,4,0,10],9,ipar [7,9,3,1],ipar [10,5,5,9],ipar [2,5]]],ipar [ipar [6,ipar [4],1],ipar [6]],ipar [ipar [ipar [8],ipar [1,8,6,3,2],ipar [2,5,6],10,ipar []],2,ipar [9,10,ipar [0]]]]),
(ipar [ipar [3,ipar [7],ipar [ipar [4,5,8],ipar [6,9,6],ipar [7,1,5,2,1]]],ipar [ipar [3,ipar [7,10,6,6,1]],ipar [8,10],ipar [],ipar [0,ipar [10,1,9,8],2],8],ipar [ipar [ipar [10,6,8,9,4]],ipar [ipar [1,7,4,6,0],ipar [2,0]]],ipar [ipar [0,4,9,ipar [2],7],7,4],ipar [10]],
  ipar [ipar [8],ipar [4,5,7,ipar [10,ipar []]],ipar [0,4,ipar [ipar [5,8,9]],10,ipar [ipar [],8,ipar [2,0,6,5,9],ipar [10,6]]],ipar [ipar [10],ipar [6,ipar [4,6,1,4],ipar [6],ipar [10,2]]]]),
(ipar [ipar [ipar [10,7,ipar [1,6],8,6],ipar [],ipar [ipar [9,2,6,1,1],ipar [1,3,5,10],1],7],ipar [ipar [4,ipar [5,4]],2,8,ipar [6],9],ipar [ipar [ipar [0,2,2,5],6,ipar [],4],0,ipar [],ipar [5,ipar []]],ipar [ipar [],ipar [ipar [],6,ipar [5,3]],7]],
  ipar [ipar [ipar [9,ipar [1,0,8,7,1],4],ipar [1,4]],ipar [5,ipar [ipar [8,0,1,2],8],ipar [ipar [4,10,3,7,10],4,ipar []],ipar [5]],ipar [10,10],ipar [7]]),
(ipar [ipar [ipar [ipar [3,6,4,7]],ipar [10,0,ipar [10],4],10,ipar [ipar [0,9,3,0,6],10,2,ipar []],ipar [4]]],
  ipar [ipar [1,ipar [ipar [1],ipar [5],ipar [8,5,1]],1],ipar [ipar [ipar [9],ipar [6,3]],0],ipar [ipar [ipar [7,10,4,0,7],5],ipar [ipar [],8,ipar [0,6],7],10,8]]),
(ipar [ipar [],ipar [ipar [ipar [9,5,10,5],ipar [4,2],5,ipar []]]],
  ipar [ipar [ipar [ipar [1],6,ipar [9,9,7,1],ipar [5],8]]]),
(ipar [ipar [ipar [ipar [3],1]]],
  ipar [ipar [ipar [5],ipar [4],1]]),
(ipar [ipar [ipar [ipar []],0,10,7,ipar [0]],ipar [ipar [1,8,ipar [0,4],7],ipar [ipar [7],ipar [9,9],1],4,ipar [ipar [],10,ipar []]],ipar [ipar [ipar [5]],ipar [2,ipar [3,0,3,4],3,ipar [],ipar [8,4]],ipar [5,7,ipar [7,3],1,ipar []]]],
  ipar [ipar [ipar [9,1,ipar [4,6,5,7,9]],5],ipar [6,ipar [ipar [2,10]]]]),
(ipar [7,9,6,0],
  ipar [7,9,6,0,3]),
(ipar [ipar [ipar [ipar [7],ipar [10,9,2,5],7,ipar [6]],7,5],ipar [4,5,3,ipar [ipar [],3,10,0,ipar [8,0]]],ipar [4,6,ipar [9,ipar [],8,4,ipar [0]]],ipar [],ipar [7,ipar [1,ipar [1,9,9,5],ipar [4,2,6,1]],ipar [ipar [5],ipar [8],10,9]]],
  ipar [ipar [8,10],ipar [10,4,4,ipar [ipar [7,8,8,6],6]],ipar [7,ipar [3,7,ipar [6]],3,10,3]]),
(ipar [ipar [3,3,ipar [],0],ipar [ipar [5,ipar [2,1],7,6,0],ipar [ipar [1,7],ipar [8],ipar [2,6],6],0,ipar [1],ipar [ipar [10,5,6]]],ipar [],ipar [4,ipar [],ipar [9,9,ipar [0]],9,0]],
  ipar [ipar [0,ipar [2]],ipar [ipar [2,ipar [7]],8,3],ipar [ipar [7,ipar []],5,0,ipar [ipar [10,9]],0]]),
(ipar [ipar [8]],
  ipar [ipar [ipar [ipar [3,5,3,1,8],ipar [3,0,9],ipar [],ipar [4,9,8,10],5]]]),
(ipar [ipar [ipar [ipar [6],ipar [8,8,9,8,8]],5,2,9,ipar [ipar [2,8,7,5],2,0,10,2]],ipar [8,6,ipar [2,ipar [2,0,5,9]],4]],
  ipar [ipar [6,ipar [ipar [2],8],7,9],ipar [],ipar [1,ipar [],2,6],ipar [10,ipar [4]]]),
(ipar [ipar [],ipar [ipar []],ipar [],ipar [2,6,9]],
  ipar [ipar [ipar [ipar [2,2,3,8],ipar [],ipar [8,7,6],ipar [3,3,3,5]]],ipar [3,7,2],ipar [ipar [ipar [4,4]],5,ipar [ipar [4],4,5,ipar [6,7,1]],8]]),
(ipar [ipar [ipar [4,7,ipar [5,7],ipar [7,2],ipar [3]],ipar [ipar [3,5],ipar [8,5],ipar [8]],ipar [],9,ipar [7]],ipar [ipar [ipar [7],ipar [3,6],ipar [4,6,5,7,9]],ipar [2,ipar [3,2,2],3]],ipar []],
  ipar [ipar [],ipar [3,0,3,9],ipar [1,5,6,ipar [ipar [6,3,0,1,9],ipar [4],2,9]],ipar [4,ipar [8,2,6,9],ipar [ipar [5,0,6],ipar [5,9,8,6],1,8,5],9,5],ipar []]),
(ipar [ipar [],ipar [ipar [ipar [7,7,9,2,0]],7,ipar [0,ipar [],10,1,ipar [5,10,0]],ipar [ipar [2,2,1],0,5]],ipar []],
  ipar [ipar [10,ipar [0,1,ipar [6,10,7,3]],10,ipar [ipar [4,2,5],ipar [4,2,7]],6]]),
(ipar [ipar [2,ipar []]],
  ipar [ipar [8,ipar [ipar [1],0,1],ipar [ipar [10,1,0,3,5],ipar [6,6,3,3,10],ipar [9,7,2,5,8],7]]]),
(ipar [ipar [9,ipar []],ipar [],ipar [0]],
  ipar [ipar [ipar [ipar [3,6],9,ipar [],ipar [6]],ipar [7],6,4,8],ipar [ipar [ipar [10,5,8],ipar [6,7],ipar [],ipar [6]],10,ipar [6,ipar [10,4,7],5],ipar [1,3,10]],ipar [ipar [ipar [7,1,8,10]]]]),
(ipar [ipar [ipar [ipar []],ipar [3,5],9],ipar [ipar [ipar [0,6,2,6],2],ipar [ipar [8,6],ipar [3,8,6],4],ipar []]],
  ipar [ipar [5,ipar [0,ipar [],ipar [7,3,7],3,7],5,ipar [3],ipar [ipar [5,0,1],ipar [9,8,3,10,3],1]],ipar [ipar [4,ipar [5,8,4,7,2]],ipar [ipar [5,0,0,7,1],ipar [],1,6],ipar [9,0,3,2],6,ipar [ipar [],ipar []]],ipar [ipar [3,6,ipar [4,6,6,9,7],3],ipar [],1]]),
(ipar [ipar [ipar [4],ipar [ipar [8,10,2,5,0],8,10,ipar [2,4,10,0,4],1],4,ipar [ipar [0,7,9,2],10],8],ipar [ipar [ipar [6],ipar [7,7,10],ipar [5,7,6,8,9],ipar [3,1,1,5,10],ipar []],5,1,ipar [3,ipar [8,8]],7],ipar [5,ipar [3,ipar [2,8,6,10,10],1,ipar [3,0,8,9]],2],ipar []],
  ipar [ipar [6,ipar [8]],ipar [6,ipar [9,9]]]),
(ipar [ipar [5,10,0,8],ipar [3]],
  ipar [ipar [8,ipar [ipar [4,2,3],ipar [3,7,0,2,3],ipar [9,5,7],ipar [3]],2],ipar [ipar [ipar [0],ipar [3],ipar [4,5]],3,0,ipar [10]]]),
(ipar [ipar [8,10,0,9,ipar [ipar [7,2],ipar [10,9,9],5,4]],ipar [ipar []],ipar [9,3,7],ipar [ipar [ipar [0,1,10,5,7],ipar [7],0,5,ipar []],4,ipar []],ipar [ipar [3,10,1,ipar [4,7],8],2]],
  ipar [ipar [],ipar [8,1,ipar [2]],ipar [ipar [ipar [10],ipar [],ipar [5,2],8]],ipar [2],ipar [8,ipar [3,ipar [10,3,9]],ipar [5,ipar [1,4,8,4],ipar [8,1,3,9,9],ipar [0,2]]]]),
(ipar [ipar [8,ipar [10,ipar [],0,2,7],4,ipar [9,9,5]],ipar [4,0,2],ipar [0],ipar [6,5,ipar [0,1]]],
  ipar [ipar [4],ipar [],ipar [ipar [1,ipar [6],8,6,8],7,ipar [],10,8]]),
(ipar [ipar [],ipar [],ipar [3],ipar [8,ipar [10,ipar [3],ipar [],8,3]],ipar [4]],
  ipar [ipar [ipar [ipar [7,4,9,4],ipar [10,10,1]],ipar [ipar [0,0],2,ipar [6,5,10]],5,3]]),
(ipar [ipar [ipar [4],ipar [ipar [5,10,0,1,5],5,ipar [2,3],10],ipar [0,5,ipar [2,10,8]],ipar [ipar [2,2,10],ipar [3,2,0,0],ipar []],3]],
  ipar [ipar [ipar [4,ipar [9]],ipar [6,6]],ipar [ipar [],ipar [2,2,9],ipar [2,ipar [5,8,2,4],ipar [1,6,1,8,6],ipar [4],ipar [5]],4,3],ipar [ipar [10,ipar [10],ipar [1],ipar [1]],9]]),
(ipar [ipar [ipar [6,ipar [],ipar [5],6],ipar []],ipar [1,ipar [],7,10],ipar [8,8,1],ipar [7],ipar [ipar [3,3,5,1]]],
  ipar [ipar [9,1,ipar [ipar []],ipar []],ipar [ipar [ipar [8],ipar [],4,2,8],ipar [ipar [0,10,2]],3],ipar [ipar [2,ipar [7,9,6,4],10,ipar [10],ipar [7,9,4]],6,6],ipar [9,5,ipar [6,2,ipar [0,7,3,6],8,ipar [0,10,0,8]]]]),
(ipar [ipar [1,ipar [9,ipar [2,0,1],6,ipar [],2],ipar [4,4,0,ipar [6]],ipar [ipar [8,10,6,0],9,ipar [5]],10],ipar [ipar [6],ipar [7,3,9],ipar [3,9,7,ipar [6,9]]],ipar [ipar [8,ipar [0],9,2,ipar [0,5]],ipar [10,ipar [2,8,5],ipar [8,9,10,4]],ipar [9,ipar [7,5]]]],
  ipar [ipar [ipar [ipar [5,9,8,0,9],ipar [3],8],ipar [10,ipar [6,9,3,7,3],1,4,ipar [4,6,2,9,10]],8],ipar [ipar [ipar [4],ipar [5,7,4],ipar [],ipar [8,1],2]],ipar [ipar [7,9,4],ipar [ipar [9,10],5,3,7,10]],ipar [ipar [ipar [4,7,1,0]],8,8,6],ipar [0,ipar [3,ipar [7,9],1],ipar [10,3,ipar [7,5],2,8]]]),
(ipar [ipar [6],ipar [8,7,ipar [2,5,0],ipar [1,6,10,ipar [2],1]],ipar []],
  ipar [ipar [],ipar [ipar [ipar [3,5],8],1,4]]),
(ipar [ipar [1,0],ipar [ipar [6],2,7,ipar [ipar [],ipar [1,2,3]]],ipar [ipar []],ipar [8],ipar [4,10,ipar [ipar [7,1,5],ipar [8],7]]],
  ipar [ipar [9,4,ipar [],ipar [ipar [5,1,10,7,2],7,8,ipar [6,5,3,6,8]]]]),
(ipar [ipar [9,ipar [3],ipar [],ipar [],8],ipar [3,ipar [6,4,5,ipar [2,2,10,10],ipar []],1,6,6],ipar [4,ipar [ipar [9,6],ipar [10,3,9,7,9]],ipar [ipar [5,0],8,5]],ipar [2,ipar [ipar []],ipar [3,7,7,8,3],4]],
  ipar [ipar [ipar [3,ipar [1,7,7,5,7],7,ipar [2,1,6,6]],ipar [ipar [4,2,4,1],ipar [10,4]],3],ipar [ipar [],ipar [ipar [],ipar [0,10,1],0,7,9]],ipar [ipar [2,ipar [5],4,ipar [10,9,1,0,1]]],ipar [4,ipar [4,ipar []],ipar [ipar [],ipar [4],ipar [7,4,1,7]],2],ipar [0,6,ipar [ipar [7,9,3]],0,ipar []]]),
(ipar [ipar [ipar []]],
  ipar [ipar [0,ipar [],6],ipar [2,3],ipar [1,ipar [9],3,9,3],ipar [ipar [ipar [4,3,6,5,0],ipar [4,2,6,3]],4]]),
(ipar [ipar [ipar [10,3,0,2,9]],ipar [ipar [],6,5,2,ipar [0]],ipar [ipar [ipar [9,1],ipar [4,4,5,6],7,ipar [],ipar [10]],7,4,ipar [2,ipar [0,7,3,8]],ipar [9,9,ipar [0,2,10,6],ipar [1,10,8,0,4],1]],ipar [0,ipar [ipar [9,3,5,7,10],ipar [5,5],2],ipar [ipar [8,10,8,5,10],1,ipar [],ipar [9,5]],9]],
  ipar [ipar [2,ipar [0],5,3],ipar [],ipar [ipar [4,4,ipar [8,8,3,6,4],10,ipar []],10,0,1,2]]),
(ipar [ipar [ipar [ipar [6],ipar [9,8],ipar [5,3,9,8],7,ipar [5]],6,ipar [],ipar [ipar [4,4,10],7]],ipar [0],ipar [2,3,2,ipar [9,9,ipar [1,1],ipar [],ipar [5]],ipar [0,8]]],
  ipar [ipar [2,7]]),
(ipar [ipar [2,4,3,0,ipar [5,ipar [],9]],ipar [ipar [1,ipar [8,3,0,0,5],ipar [2,10,7],2,ipar []]]],
  ipar [ipar [ipar [10,6,ipar [0,6,3,0],7,ipar []]],ipar [],ipar [3,8]]),
(ipar [ipar [5,ipar [ipar [0],ipar [8,7,8,2,6],0,2,ipar [9]]],ipar [9,6,ipar [3,2],4,8]],
  ipar [ipar [ipar [2],ipar [ipar [3,1,6,8,1],9,9,ipar [4,7]],9,ipar []],ipar [ipar [ipar [3]],ipar [9,3,ipar [1,8,7,6,4],ipar [0,1,1]],5]]),
(ipar [ipar [],ipar [ipar [ipar [8,4,10,6],ipar [6,9,8,3,4],ipar [9,2,6]],ipar [ipar [8]],2]],
  ipar [ipar [2,8],ipar [ipar [1,1],4,4,ipar [ipar [7,1,1]]],ipar [ipar [],ipar [ipar []],ipar [ipar [0,2,10,10,9],ipar [1,0,6],ipar [],ipar [7,0,9,0,1],ipar [10,0,10,0]],0,10],ipar [ipar [ipar [2,1,9],ipar [5,8,0,6,6],5,3]],ipar [7,8,ipar [],ipar [ipar []]]]),
(ipar [ipar [0,2,6,10,5],ipar [ipar [ipar [3,3],ipar [6,5,6,2],ipar [3,6,8,5,10],8,ipar []]],ipar [ipar [],10,ipar [9,2,ipar [4]],2,1],ipar [7,0,ipar [5,2,3],10]],
  ipar [ipar [ipar [4,9,ipar [3,0,3,0,10]],ipar [8,ipar [1,0]],0,ipar [ipar [3],6]],ipar [1,ipar [ipar [2,9,1],ipar [1,8,9,3,6],3,8],0],ipar [ipar [8,ipar [2,10,8,5,6],ipar [9,2]]],ipar [ipar [ipar [],6,8,9,ipar [8,4,5,3,8]],ipar [0,7,ipar [5,8,9,7],10]]]),
(ipar [ipar [ipar [ipar [3,1,10,6,6],ipar [0],5],6,9,3],ipar [8],ipar [ipar [8,5,ipar [2,8,7,2,9],9],1,ipar [8,0,ipar [6,2,8,9,10],6],1,5]],
  ipar [ipar [3],ipar [ipar [6,5,10,ipar [4,1,1,5,0],4],ipar [],3,7],ipar [ipar [],ipar [ipar [],ipar [4,3,5,8,4],4],ipar [0,10],0,ipar [ipar [3,8,5,6,5],8]],ipar [ipar [5,ipar [8,5]]],ipar [ipar [ipar [],3]]]),
(ipar [ipar [],ipar [],ipar [ipar [2]],ipar [],ipar [ipar [ipar [3,1],4,9,ipar []],ipar [10,3,ipar [10,1,7,6],ipar [8,1,1,10,6]]]],
  ipar [ipar [ipar [10,6]],ipar [ipar [],ipar [ipar [],ipar [5,3,0],8],ipar [2,9],7],ipar [6,ipar [],7,2,8],ipar [0,ipar [],9,ipar [ipar [5,0,4]]],ipar []]),
(ipar [ipar [],ipar [ipar [8,1,0],6,ipar [7,ipar [5,7]]],ipar [3,ipar [3,10,ipar [],ipar [6],ipar [4]],ipar [],ipar [],ipar [ipar [2,4,5,4]]],ipar [7,3],ipar [2,ipar [10,0,ipar [3],ipar [6,10,7],ipar []]]],
  ipar [ipar [ipar [ipar [9,2,5,3,4],1]],ipar [ipar [ipar [3,2],ipar [0,6,10,10],ipar [7,8,1,8,0],ipar [],0],ipar [ipar [10,8,2,2]],0,ipar [ipar [2,9,10],ipar [4,0,0,9],6],2],ipar [],ipar []]),
(ipar [ipar [],ipar [ipar [4,ipar [7,5,5,8]],3]],
  ipar [ipar [ipar [5],5,0,6],ipar [ipar [],5,4],ipar [ipar [3]],ipar [6,4]]),
(ipar [ipar [ipar [ipar [4,6,0,4],0,ipar [6,4],2,7],ipar [ipar [],ipar [5],3,3],3,ipar [6]],ipar [ipar [8,ipar [3,8,10,1,0],ipar [5,7,5,3,6],ipar [6,1]],0],ipar []],
  ipar [ipar [10,1,ipar [ipar [6,4,10,0]],8,8],ipar [7,4,ipar [9],ipar [],7]]),
(ipar [ipar [4,9],ipar [1],ipar [],ipar []],
  ipar [ipar [ipar []],ipar [ipar []],ipar [8],ipar [ipar [9,ipar [6],ipar [7,7,10],5],4,ipar [ipar [9],5,0,3]]]),
(ipar [ipar [5,ipar [ipar [5,10,5,3,7],ipar []],ipar [ipar [2]],ipar [ipar [0,9,9,2,2]],ipar [0,8]]],
  ipar [ipar [],ipar [ipar [ipar [7,8,10,9,4],7],9,ipar [ipar [6,2,4],ipar [6]],ipar [4,0],ipar [4]],ipar [9,ipar [3,ipar [4,9,9]]],ipar [ipar []],ipar [ipar [],7,6]]),
(ipar [ipar [ipar [],0,ipar [0,4],ipar []],ipar []],
  ipar [ipar [ipar [ipar [4,0,10,0,8],8,ipar [2,9,2,7]],ipar [3,ipar [],ipar [7,6,2,0,0],ipar [10],ipar [6,10,10,0]]],ipar [ipar [ipar [6,0,3,1,3],10,10,2],ipar [ipar [7,3,5],4],4],ipar [],ipar [],ipar [0,4]]),
(ipar [ipar [0,5],ipar [0,0,1]],
  ipar [ipar [10,ipar [6]],ipar [ipar []]]),
(ipar [],
  ipar [ipar [ipar [1,ipar [],10,ipar [8,6,6]],7],ipar [3,ipar [ipar [7,6,3,6]]],ipar [7]]),
(ipar [ipar [ipar [],ipar [ipar [6,10],ipar [3,1],ipar [9,2,10],9],1]],
  ipar [ipar [],ipar [ipar [9,ipar []],ipar [ipar [4],ipar [2,0],ipar [9,8]],ipar [4,ipar [6,2,8,0],2],ipar [ipar [4,10,8,10,5],ipar [8,0,2,4],1,6,4],ipar []],ipar [6,ipar [ipar [],ipar [],9,1],1,ipar [ipar [],5,ipar [9],ipar [2,6,1],9]],ipar [9,ipar [ipar [],ipar [10,4,9,6,6]],ipar [],9,ipar [9,ipar [9,10],7,8]],ipar [ipar [],8,2]]),
(ipar [ipar [10,ipar [ipar []],ipar [5,ipar [2,4,4],ipar [6,0,0,8,9],ipar [7]],ipar [6]],ipar [ipar [8],8,ipar [ipar [10,3,9],3,10,ipar [9],3],ipar [],ipar [9,0,ipar [4,1,4,8,3]]],ipar [ipar [ipar [9,2,8,5],ipar [2,5],ipar []],ipar [2,4],ipar []]],
  ipar [ipar [4,3,10,ipar [6]],ipar [8,3,ipar [4]],ipar [10,ipar [ipar [8],ipar [4,8,9,0]]],ipar [10,4,6]]),
(ipar [ipar [ipar [],ipar [6,0,10,ipar [3,8,4,1]],10,4,5],ipar [5,ipar [2,ipar [5,9],ipar [10,2,2,5],ipar [0,5,5,6,0],6]],ipar []],
  ipar [ipar [ipar [6,ipar [10,6,0,1],ipar [9,2,7,2],ipar [],5],7,8,7],ipar [10,ipar [2,4,ipar []],4],ipar [ipar [ipar [1,10],5],2,ipar [6,6],9,3],ipar [1,5],ipar []]),
(ipar [ipar [0,10,ipar [ipar [4,4]]]],
  ipar [ipar [ipar [1],ipar [4,1,10,10],ipar [ipar [4,9,9,10],3],ipar [1,ipar [],2,ipar [8,10,9,0,1]],ipar [ipar [],9,ipar [],5,3]]]),
(ipar [ipar [ipar [7,ipar [4,8,4,8]],ipar [4,4,3],ipar [5,ipar [1,6,4,3],9]],ipar [1,8,1,ipar [9,6,0]],ipar [7],ipar []],
  ipar [ipar [ipar [9,6,ipar [7,9,1,4,6],6],ipar [],4,8,ipar [10,ipar [5],6]]]),
(ipar [ipar [],ipar [ipar [7],ipar []],ipar [ipar [ipar [3],ipar []]],ipar [],ipar []],
  ipar [ipar [0],ipar [],ipar []]),
(ipar [ipar [ipar []],ipar [10,0,ipar [ipar [8,0],6,ipar [5,1],4,0],ipar [7,ipar [10,7],ipar [5,0,9,5],ipar [4,5,0,7,1],10],ipar []],ipar [7,3,5,ipar [ipar [1,8,10,0],ipar [8],ipar [],ipar [9,1,8,5]],9],ipar []],
  ipar [ipar [ipar [ipar [7]],ipar [],ipar [8,8,ipar [5,6,2,3,9],ipar [4]],10,ipar []],ipar [],ipar [],ipar [ipar [ipar [5,5,8,2]],ipar [ipar [2,0,2],8],ipar [0],7]]),
(ipar [ipar [ipar [ipar [5,1],ipar [],10],ipar [10,ipar [],3,ipar [7,0,10],ipar [1,5]],ipar [1,2,ipar [6,8],1,4],ipar [6],7]],
  ipar [ipar []]),
(ipar [ipar [2,ipar [1,ipar [],ipar [3]],3],ipar [ipar [],ipar [ipar [],ipar [3,7,7],8,7],10,ipar [9,ipar [8,7,3,1,5],ipar [4,9]]],ipar [],ipar [0,1,7],ipar [ipar [7,8],2,8,ipar [ipar [7,8],ipar [6,6,4]],ipar [4,ipar [1,6,10,7,10],ipar [5,0,8,2]]]],
  ipar [ipar [],ipar [0,9,ipar [8,ipar [],ipar []],ipar [7,2,ipar [0]]],ipar [ipar [ipar [0],ipar [8,3,8,1,2],8,ipar [4,7,3,7,8],ipar [3,10]],ipar [8,ipar [2,1]],ipar [ipar [6,1,3,0,10],ipar [2],1,5],ipar [ipar [3,7,3],8,8],1],ipar [ipar [ipar [4,3,5],9,ipar [4,7,0,2],ipar [5,7],ipar [8,6,6,2,6]],1,ipar [ipar [2,7]],ipar [ipar [],ipar [3,8,7],ipar [10,1,6],1,ipar [4,5]],7]]),
(ipar [ipar [10,4,ipar [ipar [1]]],ipar [ipar [ipar []],ipar [ipar [],ipar [8,10,9,2]],ipar [0,ipar [6,8,0,8],ipar []],ipar [ipar [0,10,2,1,10],ipar [7,7],ipar [8,0,3,10,8],1],4],ipar [],ipar []],
  ipar [ipar [],ipar [2,ipar [9,0]],ipar [ipar [],10,ipar [ipar [],ipar [2,2],10,ipar [5,9,1,8,6],ipar [3]],ipar [],10],ipar [ipar [ipar [],7],ipar [6,ipar [8,7,6,9],4,8,5]]]),
(ipar [ipar [0,ipar []],ipar [ipar [0,ipar [5,6,1,2],6],8,8,ipar [],5],ipar [8,4]],
  ipar [ipar [],ipar [2,2,8,ipar [ipar [3,8],ipar [1,10]]],ipar [ipar [9,ipar [10]],6,ipar [ipar [9,4,1,4],ipar [],ipar [6,7,2],ipar [8]],ipar [ipar [8,10,7,5,2],ipar [8,5,10,0,2],5,4]],ipar [1,8,ipar [ipar [0,5,10,1,0],ipar []]]]),
(ipar [ipar [3,ipar [9]],ipar [4,5,2],ipar [ipar [4,10,ipar [4],6],1,ipar [ipar [],8,ipar [9]],3,2],ipar [ipar [0,ipar [2,8,10,5],1]]],
  ipar [ipar [2,ipar [ipar [10,4,4,5],ipar [6,1,5,10]]],ipar [5],ipar []]),
(ipar [ipar [3,ipar [6],ipar [10,ipar [3,3,5,10],ipar [6,7,1]],1,9]],
  ipar [ipar [9]]),
(ipar [ipar [ipar [5,ipar [0,9,5,1],ipar [],10],7,7,6,ipar [9,8,8,9]]],
  ipar [ipar [ipar [8],9,0],ipar [ipar [ipar [],9],7,ipar [ipar [10],2,ipar [0,0,8,7,10],ipar [],0],ipar [ipar [7,3,8,3,1],3,ipar [1,4,1],10],ipar []],ipar [ipar [ipar [4,10,0],4,ipar [],ipar [4,9,4,0],ipar [8,6,3,6]],10],ipar [3,4,ipar [ipar [4,8,7],ipar [6,1,7,6,0],8],ipar [ipar [7,1],ipar [4,3]]]]),
(ipar [ipar [ipar [7,ipar [6,9,4,3],7,ipar [7,9,10]]],ipar [ipar [ipar [3],5,3,2,ipar [10,6,5,2,6]],ipar [9,ipar [7,5,1]],6,7]],
  ipar [ipar [10,9],ipar [8],ipar [8],ipar [ipar [],ipar [ipar [3,10,4],8],ipar [ipar []],7],ipar [ipar [8,3,6]]]),
(ipar [ipar [ipar [ipar [10,1,2,2,4],2,ipar [8,3,7],ipar [3,0,3,9,4],7],ipar [ipar [],ipar [8,2,4,6],ipar [6,9],ipar [9,2,7,10]],ipar [7],1]],
  ipar [ipar [0,8],ipar [3],ipar [ipar [],ipar [ipar [2],2,7,ipar [2,4,6],ipar [7,0,6,9,10]],5]]),
(ipar [ipar [10],ipar [7,2,ipar [10,10,3,ipar [],4]]],
  ipar [ipar [],ipar [8,5,6,ipar [ipar [2,5,4],5,7]],ipar [ipar [3,2],ipar [9,ipar [0,5,4,2],ipar [4,1],ipar []]],ipar [6,ipar [5,5,0,1],6,8]]),
(ipar [ipar [ipar [0,0],9,ipar [5,5,ipar [4],ipar [5]],ipar []],ipar [4,ipar [ipar [],1,ipar [],5,7],ipar [ipar [2,7,9]],4,10]],
  ipar [ipar [ipar [],ipar [10,7,1,ipar [1],ipar [9,0,8,5,10]],9,ipar [1,ipar [],ipar [3],ipar [1,1,4,9],ipar [4,6,2,10,9]]],ipar [ipar [1,ipar [4,1,1]],6,0]]),
(ipar [ipar [5],ipar [ipar [ipar [6],2,0,ipar [10,5,4],4],4,7,9,9]],
  ipar [ipar [ipar [9],3],ipar [ipar [ipar [8]],ipar [5,0,1]],ipar [],ipar [3,6,9,2]]),
(ipar [ipar [9,2,ipar [ipar [4,0,3,8],ipar [9,1,0,1],ipar [8,2,1],ipar [],ipar []]],ipar [ipar [ipar [3,7,5,1,10],ipar [3,4,4],6],ipar [ipar [9],0,ipar []]]],
  ipar [ipar [ipar [ipar [],ipar [9]]],ipar [ipar [10,ipar [2,6,6]]],ipar [0,ipar [10,2,3,ipar [7,5,0,9]]]]),
(ipar [ipar [ipar [0,ipar [9,3,4,9,4],ipar [4,2,5,7],ipar [1]],ipar [ipar []],7,ipar [1,ipar [3,1,4]]],ipar [8,1,ipar [],ipar [7,4,8]],ipar [ipar [ipar [5]],ipar [],ipar [ipar [10,6,5,2]],8],ipar [ipar [ipar [1,5],3,2],ipar [5,8,9,ipar [2,10,1,3,4],ipar [10,10,9,5,10]],ipar [10],ipar [ipar [10,4,9]]],ipar [ipar [ipar [6,2],ipar [10,4,10,3]],ipar [7,ipar []],4,2,ipar [10,ipar [9,10,7]]]],
  ipar [ipar [5]]),
(ipar [ipar [],ipar [ipar [7,ipar [3,5,4],ipar []],ipar []],ipar [0,ipar [5,2,0,0],ipar [8,ipar [10],ipar [1,1,3,3],ipar [7,8,3]],ipar [ipar [],ipar [1,8,3],6]]],
  ipar [ipar [2,ipar [7,8,9],9],ipar [],ipar [ipar [2,5,ipar [4,5,3]],2,1,ipar [ipar [4,8,1,10],ipar [9,0],9,ipar [9,2,1,9,7],ipar [1,4,4,2]],5]]),
(ipar [ipar [],ipar [2,ipar [1],ipar [ipar [6,9],3],ipar [8,0,8]],ipar [3,ipar [ipar [8,2,6,10],9,ipar [7,4,3]],ipar [ipar [1,1,1,7,4],ipar [6,5,9,2,0],4,9],ipar [ipar [10],0,ipar [2,2]],ipar [ipar [1,7,2,9],1]],ipar []],
  ipar [ipar [2,ipar [6,2,1],6,10]]),
(ipar [ipar [ipar [10,ipar []],ipar [8],1,0,ipar []],ipar [ipar [ipar [6,1,9]],ipar [7],4,ipar [2]]],
  ipar [ipar [0,7,ipar [ipar [6],ipar [9,8,4,9],ipar [6],2],ipar [8]],ipar [ipar [ipar [10,7],2,2,0],ipar [ipar [4,1,8,10]],0,ipar [3,ipar [1,5,10,9,4],ipar [2,5],ipar [7,10,5],ipar []],ipar [8,ipar [9,7,5,0,5],3]]]),
(ipar [ipar [ipar [ipar [0,7,10,0],ipar [6,1],ipar [4],7]],ipar [9,5,ipar [0,2],ipar []],ipar [4,ipar [],6],ipar [ipar [],ipar [ipar [3,9],ipar [7,10,6]]],ipar []],
  ipar [ipar [7,0],ipar [10],ipar [ipar [ipar [0,8,10]],1,ipar [6,ipar [5,4,5],ipar [3,10,0,8]],ipar [],ipar [ipar [1],ipar [0],10,ipar [10,9,0]]],ipar [],ipar [8,ipar [],ipar [2,ipar [],4,ipar [8,6,6]],ipar [ipar [0,2,5,4,8],4,ipar [5,2]]]]),
(ipar [ipar [2],ipar [2,ipar [ipar [1,4]],ipar [],2],ipar [ipar [3,ipar [6,2,6],3,9,3],9,ipar [3],6],ipar [],ipar [ipar [8],ipar [ipar [4]],9,6,ipar [8,5,ipar [2,6,0,1],ipar [0,6,8,7,4],7]]],
  ipar [ipar [5,6],ipar [0,2,8,ipar [ipar [1,9,0]],2],ipar [ipar [ipar []],ipar [],4,ipar [7,10,ipar [],ipar [0],ipar [7,4,8,7,10]],6],ipar [ipar [3,6,ipar [4,2,8],ipar [3,1,1,2]],ipar [ipar [1,9,1],ipar [],4],ipar [],6,ipar [ipar [4],ipar [5,0,1,4],6]],ipar []]),
(ipar [ipar [1,ipar [4,3,6],ipar [2,4,4],ipar [0,ipar [4],ipar [3]],ipar [ipar [],ipar [6,5,5,8,6]]],ipar [ipar [ipar [0,6,5],8,ipar [],ipar []],3,ipar [ipar [1,5,4,3],ipar [9,9,7],1,1,ipar [1,1,1,2]],6],ipar [],ipar [],ipar [ipar [ipar [1,10,9,9,10],3,ipar [4,1,4,7]],2,5]],
  ipar [ipar [9,ipar [ipar [3,1,3],ipar [],1,10],ipar [ipar [0,7,7,0],ipar [1,0,3,2,1]]],ipar [ipar [ipar [9,10],ipar [10,3,3,4,0]],ipar [ipar [1]],5],ipar [ipar [ipar [9,10,4,6],5,ipar [],ipar [6,7,7,3],0]],ipar [9,ipar [4,9,ipar []],ipar [6],2],ipar [10,5,ipar [ipar [1,9,3],ipar [4,2,1,1],ipar [4,5,0],6,8]]]),
(ipar [ipar [2,0,7,4],ipar [],ipar [ipar [ipar [10,10],ipar [9],1]],ipar [5],ipar []],
  ipar [ipar [9,ipar [7,ipar [],4]],ipar [ipar [ipar [],ipar [5,2,1,10,0],ipar [4,0,7,7,5]],5,ipar [9,ipar [1,10,7,7]]]]),
(ipar [ipar [ipar [4],ipar [ipar [],9,5,ipar [9,5],ipar [0,4,1]],3,ipar [ipar [6,6,8]]],ipar [],ipar [ipar [9,9]]],
  ipar [ipar [9,ipar [ipar [1,3],8,8,7,ipar [7,8,9]],ipar [ipar [],6,9,1],6,ipar []],ipar [1,ipar [4,ipar [],ipar [10],4]],ipar [ipar [ipar [5],3,ipar [9,1,2],9,ipar []],4,10,ipar [ipar [],7,5,3,1]],ipar [0]]),
(ipar [ipar [],ipar [ipar [],4],ipar [2,ipar [ipar [4,7,0,7,8],1],ipar [],ipar [5,8,ipar [7,7],ipar [5]],ipar [ipar [],ipar [6],ipar [4,2,3,10,5]]]],
  ipar [ipar [ipar [9,10,ipar [7,4,8,7]],ipar [ipar [],ipar [],3,5]],ipar [9],ipar [9,2,3,9],ipar [ipar [3,ipar [9],7],ipar [10,1,ipar [4,3],ipar [8,1,6,4,8],1]]]),
(ipar [ipar [],ipar [ipar [ipar [4,6,1]],9,ipar [10,ipar [9,1,0]],ipar [0,ipar [9,6,0,8,2]]],ipar [0,ipar []]],
  ipar [ipar [],ipar [ipar [7,6],ipar [7],ipar [ipar [10,0,7,9,10],ipar [0,10],ipar [9],8,ipar []],ipar [ipar [9,0],7]],ipar [3,2,5,2]]),
(ipar [ipar [8,1],ipar [],ipar [7,ipar [2,6]]],
  ipar [ipar [ipar [ipar [0,10],ipar [1,9,5,4],ipar []],ipar [ipar [],9,ipar [2],9,ipar [2,1,8,6]],ipar [5,5,ipar [1,3,10,8,1],ipar [],ipar [6]],8],ipar [7,8,ipar [ipar [10,7,4,3],9,ipar [6,5,8],5,ipar [1,5,7,4]],ipar [5]],ipar [6],ipar [ipar [1,ipar [10,0]]]]),
(ipar [ipar [ipar [5,10],ipar [4,ipar [7,9,0,7,8],6],8,4,2],ipar [],ipar [ipar [ipar [],4]]],
  ipar [ipar [ipar [6,ipar [3,0,1,8],6],ipar []],ipar [1,ipar []]]),
(ipar [ipar [ipar [9,ipar [],ipar [8,0,3,6,2],ipar [],0],ipar [7,ipar [7]],0,2,7]],
  ipar [ipar [ipar [1,ipar [1,10,1,9],ipar [7,7,4,9]],5,9,7,0]]),
(ipar [ipar [5,ipar [8,7,ipar [7,3,10],ipar [7,9,3,4],9],ipar [7],5],ipar [3],ipar [ipar [ipar [10,2,0,4,5],3,6],4,1,4,ipar [9,ipar [2,2,6,7],ipar [8]]]],
  ipar [ipar [ipar [ipar [3,5],ipar [],7],ipar [0,2,ipar [5],ipar [4,9,7,10,8],4],ipar [4,6],ipar [4]]]),
(ipar [ipar [ipar [10,10,6,4,ipar []],0,ipar []]],
  ipar [ipar [4,9,10,1,10],ipar [],ipar [ipar [ipar [10,3,8,1,1],10,ipar [4,2]],ipar [ipar [],ipar [4,8,9,5]],7],ipar [3],ipar [6,0,ipar [],ipar [5],ipar [ipar [1,6,10],3]]]),
(ipar [ipar [],ipar [ipar [ipar [],2,ipar [3],9,6],5,ipar [5,ipar [7,6],5],ipar [ipar [],ipar [],10,3,ipar [9,6,3,2]]]],
  ipar [ipar [7,2],ipar [ipar [],ipar [9,ipar [10,1,1,0],3,4,3],5,ipar [ipar [3,8],4,8],0],ipar [10,10]]),
(ipar [ipar [ipar [10,ipar [7]]]],
  ipar [ipar [ipar [ipar [5],ipar [3,2,2,9,0],ipar [],ipar [6,10,5,6],9],ipar [0,ipar [],ipar [6,1,6,10],9,6],ipar [3,ipar [4],9]],ipar [7,ipar [1,ipar [],ipar [6,9],ipar [0,5,10,7,7],ipar [8,1,1,4,10]],4,ipar []]]),
(ipar [ipar [3],ipar [],ipar [],ipar [6],ipar [ipar [ipar [2,8,0,4]],ipar [7,5,1,0],ipar [9,10]]],
  ipar [ipar [ipar [5,10,ipar [4],6],8],ipar [ipar [ipar [],3,8,6,ipar [4,2,3,10]],ipar [7,ipar [7,8,9,2]],9]]),
(ipar [ipar [ipar [1,5,ipar [2,0,3,10],ipar [5]],0,ipar [ipar [6,8,10],ipar [10,3,1,4,8],ipar [7,5,6,10],1,ipar [6,2]]],ipar [0,ipar [8,2,ipar [6,3,7,8],4,ipar [9,4,0]],10],ipar [5,ipar [ipar [],2],5,ipar [ipar [9,3,9,10],0,8,ipar [10,6],7],ipar [ipar [9,9],10]]],
  ipar [ipar [ipar [ipar [],ipar [6,3,7]],ipar [],6],ipar [ipar [4,1,8,10,7],5],ipar [ipar [ipar [7,8,2],10,10],ipar [4,0]]]),
(ipar [ipar [ipar [ipar [3,10,10,5],ipar [4,9,7,6],ipar [1,4,4,4,10],2],3,ipar [10,9,ipar [],4,ipar [4,6,0,5]],ipar [],ipar [ipar [6,6,3],ipar [9,0],8,3,ipar [9]]],ipar [ipar [0,ipar [7],4],ipar [],10,9],ipar [4,ipar [9,ipar [],ipar [10,6,1,4,3],8,ipar [2,2,0]],ipar [],ipar [4],ipar []],ipar [0,4,ipar [ipar [1,6],0],ipar [5]],ipar [ipar [ipar [3,5,1,1],ipar [10,10,9]],2]],
  ipar [ipar [7,4,ipar [ipar [],ipar [6,1],ipar [7,1,10,1,4],ipar [6,5,6,3,10]],ipar [8,9],6],ipar [5],ipar [2,ipar [ipar [1,1,2,6,6]]],ipar [10,8,5],ipar [ipar [10,4,8,ipar [10],ipar [10,3,8]],0,8,ipar [ipar [2],3],5]]),
(ipar [ipar [0,5]],
  ipar [ipar [1,ipar []],ipar [ipar []],ipar [10,1,ipar [1,9,ipar [10,10,8,0,4],8],10,ipar [ipar [0,6,6,9,5]]],ipar [ipar [ipar [5],ipar [1],7,2]],ipar [ipar [9,ipar [1,10,5,8]],3,ipar [ipar [1,4],0,ipar [],ipar [7]],5,ipar []]]),
(ipar [ipar [2,ipar [],ipar [ipar [0,2,5,6]],2,8],ipar [],ipar [1,ipar [5,ipar [10,6,3,4],9,ipar [5]],6,ipar [],3],ipar [0,7],ipar [4,1,ipar [ipar [3,5]],9]],
  ipar [ipar [9],ipar [ipar [ipar [2],4,8,ipar [3],ipar [5,2]],0,ipar [6,ipar [2,2,9,0],ipar [6]]],ipar [ipar [0,ipar [4,1]],ipar [1,ipar [2],ipar []],ipar [ipar [],ipar [2,4,1],2]]]),
(ipar [ipar [ipar [ipar [0,2,3]],ipar [4,3],3,3],ipar [ipar [5,7,ipar []],9]],
  ipar [ipar [ipar [5],5,4,4,ipar [0,ipar [0,0,5,6,5],7,ipar [0,3,8,7,9],6]],ipar [ipar [ipar [5,3],ipar [1,9,2,1,1],0],ipar [1,0,3,ipar [10,7]],1],ipar [3,ipar [2,ipar [],4],ipar [],3],ipar [0,ipar [ipar [4,7],ipar [0,3]]],ipar [ipar [],ipar [9,ipar [4],ipar [5,9],ipar []],3]]),
(ipar [ipar [10],ipar [ipar [ipar [4]],4,ipar [ipar [2,9,7,10,7],2,5,ipar [5,2,10,10,10],ipar []],ipar [ipar [3,7,0,10],ipar [],6],10],ipar [0],ipar [7,ipar [ipar [],3,ipar [0,8,8,9]]]],
  ipar [ipar [2,6]]),
(ipar [ipar [ipar [ipar [],ipar [4]],ipar [2,0,ipar [8,0,0,8],ipar [9,1]]]],
  ipar [ipar [ipar [ipar [],6,6],8,ipar [ipar [1,4,1,0,5],3,ipar [3,8,10,5],5,ipar [10,6,6]],3,3]]),
(ipar [ipar [9],ipar [ipar [ipar []],7],ipar [ipar [ipar [],6,ipar [4,1,2],0],ipar [9,ipar [],ipar [10],6],0],ipar [0,ipar [8],4,ipar [ipar [7],ipar [7,10,1],ipar [4]],8],ipar [0,ipar [ipar [5,6,8,1,0],7,1]]],
  ipar [ipar [1,8],ipar [ipar [ipar [2,6,9,4,3],ipar [2,3,6,8]],ipar [1,1],ipar [ipar []]],ipar [3,4,10,4,9],ipar [ipar [6,8,ipar [6],ipar [3,8],2],10,1,ipar [8]]]),
(ipar [ipar [7,ipar [9,ipar [0],ipar [1,8,3]]],ipar [ipar [ipar [6,0,9,3],4,9,4,ipar [5,9,2]],7,0],ipar [ipar [ipar [3,2,10,10],ipar [4,6,8],3,ipar [],6]],ipar [ipar [8,ipar [],ipar [6,5,10,7],0]],ipar [ipar [ipar [8,9,7,8],ipar [8,3,6],7,2,9],ipar [9,3,5,ipar [7,0,7,3]],6,ipar [10,8,5],0]],
  ipar [ipar [],ipar [],ipar [1,5,ipar []]]),
(ipar [ipar [1],ipar [9,1,9,ipar [ipar [10,4,6,9],9,7,ipar [0]],ipar [ipar [2,2]]]],
  ipar [ipar [6,ipar [9,ipar [],4],ipar [8,6,ipar [4,0,0,10],ipar [9]],7,ipar [0,ipar [7,1,1,10,0],ipar [3,8,0,6,7],4,2]]]),
(ipar [ipar [ipar [ipar [1,8],8,ipar [7,3]],ipar [1,3,ipar [1,1,2]],7,ipar [9]],ipar [10,2,ipar [ipar [10,2]]],ipar [10,ipar [5]],ipar [10],ipar []],
  ipar [ipar [ipar [ipar [0,5],ipar [10,0,1,4,5],ipar [1,5,10],ipar [1,1]]],ipar [ipar [ipar [0,0],ipar [1,9,4,3],ipar [4],ipar [],ipar [3,4,2,10]]]]),
(ipar [ipar [ipar [6],3,ipar [1,3],ipar [ipar [7],ipar [7,5,7],ipar []]],ipar [ipar [ipar [9,9,2,7,4],ipar [],ipar []],10,ipar [10],7,7],ipar [10,ipar [1,6,2]],ipar [ipar [7,8,10,ipar [1,9],1]],ipar [ipar [8,10,6,6,ipar [10,6]],3,4,ipar [ipar [8]],ipar [ipar [1,0],ipar [],ipar [4,5,8],8,2]]],
  ipar [ipar [ipar [],3],ipar [6,ipar [],8],ipar []]),
(ipar [ipar [ipar [5]],ipar [ipar [0,3,ipar [],1],ipar [ipar [1,2],7,8,ipar [],ipar [7,1,3]],7,ipar [ipar [8,7,5,4],8,4,ipar [4,5,1,5,2]],4]],
  ipar [ipar [8,ipar [ipar [8]],ipar [],6,ipar [2,ipar [8,0,4,10],ipar [10,0,5],ipar []]],ipar [ipar [6,1,2,ipar [6,2],ipar [5,1,6,0]]],ipar [3,ipar [8],ipar [],1,ipar [ipar [2,4,2,7,8],0,ipar [2,10,6,0]]],ipar [9,3],ipar [2,ipar [10,ipar [0,10],0],ipar [ipar [3,7,3,3,4],ipar [],4,ipar [],10],3,ipar [ipar [0,9,3],9]]]),
(ipar [ipar [ipar [4],ipar []]],
  ipar [ipar [4,ipar [8],ipar [ipar [5,6,8,6,2],ipar [],ipar []],ipar [],4]]),
(ipar [ipar [7,6,9,3,ipar [ipar [5,3,1],3]],ipar [3,ipar [5]],ipar [1,ipar [ipar [5,1]]]],
  ipar [ipar [],ipar [ipar [ipar [7,8,3],0,4,ipar [9,6,9,10,0],ipar [3,3,8,0]],5,3],ipar [ipar [],10,7],ipar [ipar [4,0,ipar [10,8,4,0],2,3],ipar [ipar [5,10],6]]]),
(ipar [ipar [],ipar [ipar [1],7,0,9]],
  ipar [ipar [ipar [ipar [9,10]],10,6,ipar [ipar [0,9],0,2],ipar []],ipar [10],ipar [ipar [ipar [5,4,10,10],ipar [10,10,6,3,6]],ipar [ipar [1,9,6],ipar [6,8,9]],8],ipar [],ipar [8,2,ipar [2,ipar [1,1,9,4],9],ipar [4,1],ipar []]]),
(ipar [ipar [1,3],ipar [6,ipar [9,ipar [9,5],3,1,8],0,ipar [6,1,9,ipar [3,5,10,10,10]]],ipar [3,4,6,ipar [],ipar [ipar [3],3]],ipar [ipar [ipar [2],4,6],ipar [ipar [7],ipar [],ipar [10,10,9,5]],ipar [ipar [4],ipar [10,5,0]]],ipar [ipar [ipar [],ipar [9,7,8,2,8]],ipar [],6,ipar [ipar [],9,ipar [2,4]]]],
  ipar [ipar [],ipar [ipar [ipar [9]]],ipar [ipar [8,ipar [],6,ipar [7,9]],6,ipar [ipar [6,3,5],5,ipar [6,3,2,4,10],ipar [6],ipar [2,5,6,5,2]]]]),
(ipar [ipar [ipar [],ipar [ipar [7,5,5,5],8],0],ipar [2,0],ipar [],ipar [ipar [ipar [1,4,8,3]]]],
  ipar [ipar [ipar [ipar [3,2,2,7,0],ipar [3]],ipar [ipar [8,7]]],ipar [ipar [3,7,ipar [9,5,2,9,7],0,7],ipar [6,9,7,ipar [2,4,5,7]],4],ipar [],ipar [ipar [ipar [2,10,2],2,ipar [3,6,6],ipar []],ipar [1],2],ipar [ipar [ipar [7],ipar [8,5,3,1],ipar [5,7],6],ipar []]]),
(ipar [ipar [ipar [ipar [1,8,3],ipar [4,3],ipar [6,5,8,6,7]],ipar [ipar [6,4,6,2,4],3],8]],
  ipar [ipar [1,ipar [9,ipar [],ipar [3,8],0],5,6,ipar [ipar [],ipar [4,9],ipar [4,9,2]]],ipar [2,ipar [ipar [4]],ipar [5,6]],ipar [3]]),
(ipar [ipar [7],ipar [ipar [],7,3,ipar [7,ipar [7,5,0],ipar [7,0],ipar [6,6,5],ipar [0,9,8,1]],ipar [ipar [10,7,5,3],ipar [2,7],2]]],
  ipar [ipar [ipar [10,ipar [],ipar [0,7,8,3]],ipar [ipar [],ipar [9,4,6,9],ipar [7,2,4,1],ipar [7,8]]],ipar [ipar [ipar [10,4,1,0],ipar [4],ipar [],9,10],4,5,ipar [ipar [10,7,7]]]]),
(ipar [ipar [10,ipar [9]]],
  ipar [ipar [],ipar [ipar [6,3]]]),
(ipar [ipar [0,ipar [ipar [5,1,5],ipar [8,3,6,0],ipar [10,8,5],ipar [1,6,10,0]],ipar [ipar [4,3,3],ipar [10],5,ipar [4,9,6,6,3],ipar [8,10,5]],5,1],ipar [9,2,ipar [ipar [6,4],0,10],5,ipar [ipar [7,8,0,3,2],1]],ipar [],ipar [ipar [7,1,2,3,10],ipar [2,0,ipar [1,9]],ipar [],ipar [5,7,8],4],ipar [ipar [4],ipar [3]]],
  ipar [ipar [ipar [ipar [3,1]],4,8]]),
(ipar [ipar [9,ipar [ipar [6,1,6,6],2]]],
  ipar [ipar [3,9],ipar [ipar [3,ipar [0,4],3],ipar [8],1,8],ipar [ipar [5,9,ipar [2,5,8,7],ipar [4,0,3,8,0],0],ipar [4,1,ipar [5,6,2,2,5],ipar []],ipar [1,4],5],ipar [ipar [],0,3]]),
(ipar [8,6,3,8,1],
  ipar [8,6,3,8]),
(ipar [ipar [10,ipar [5,ipar [6,10,9,2,8],ipar [4,5,1,8]],ipar [7]],ipar [5,1],ipar [ipar [ipar [3],ipar [0,1,0],0],10,6,ipar [ipar [1,3,4,10,2],ipar [0,3,2]],10]],
  ipar [ipar [9,10,ipar [ipar [1,5,1],1,9,4,7],ipar [ipar [10],ipar [8,5,10,0,5]],ipar [ipar [9,6,2,9,8],7,ipar []]],ipar [ipar []]]),
(ipar [ipar [ipar [0],ipar [7,ipar [1,1,7],2,ipar [10,8,3,2,3],0],6],ipar [10,ipar [5,ipar [0,9,2,3,0],ipar [],ipar []],8],ipar [ipar [],ipar [],ipar [8]]],
  ipar [ipar [ipar [ipar [3,3],ipar [],ipar [0,2,5,7,5],2]]]),
(ipar [ipar [ipar [5,6,7],ipar [6,ipar [8,9,3,4,6],9,9],5,9,4],ipar [4],ipar [ipar [],7,10,1],ipar [10,ipar [3,8]]],
  ipar [ipar [],ipar [ipar [ipar [4,10,7,1,6],3,ipar [1,7],5]],ipar [7,10,ipar [ipar [7,0]]],ipar [ipar [ipar [0,5],10,10],4]]),
(ipar [ipar [],ipar [ipar [],3,ipar []],ipar []],
  ipar [ipar [4,1,ipar [3,5,1]]]),
(ipar [ipar [7,5,ipar [ipar [4],ipar [9,5,1,3,0],0,3,ipar [5,8,2,2,0]],2],ipar [ipar [10,1],ipar [ipar []],ipar [ipar [2,2],ipar [6,3,8],ipar [5,5,7,10],ipar [0,2,7,0],ipar [2,1,8]],ipar []],ipar [0,ipar [ipar [7,9,5,0]],2,5,0],ipar []],
  ipar [ipar [2,ipar [1],7],ipar [5]]),
(ipar [ipar [5,7,ipar [9,ipar [],ipar [8],10,1]]],
  ipar [ipar [ipar [5],ipar [0,10,ipar [2,10,6,0,8]]],ipar [0,6,10,9]]) ]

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

/-- `part1 pinp` takes as input the pairs of packets and returns the solution to part 1. -/
def part1 (pinp : Array (HList × HList)) : Nat := Id.run do
  let mut con := 0
  for i in [0:pinp.size] do
    let comp := anc pinp[i]!.1 pinp[i]!.2
    if comp then con := con + (i + 1)
  return con

#assert part1 pinp == 6101

/-!
#  Question 2
-/

/-- `part2 pinp` takes as input the pairs of packets and returns the solution to part 2. -/
def part2 (pinp : Array (HList × HList)) : Nat :=
  let (a1, a2) := pinp.unzip
  let m1 := fromList [fromList [2]]
  let m2 := fromList [fromList [6]]
  let soList := (a1 ++ a2 ++ #[m1, m2]).qsort anc
  let s1 := (soList.takeWhile (! · == m1)).size
  let s2 := (soList.takeWhile (! · == m2)).size
  (s1 + 1) * (s2 + 1)

#assert part2 pinp == 21909

end AoC2022_Day13
