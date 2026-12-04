import Advents.Utils
--import AoC.MyLems

set_option profiler true

namespace Day13

def input : System.FilePath := ("Advents"/"AoC2022"/"day13" : System.FilePath).withExtension "input"

def draw (L : List (Nat × Char)) : IO Unit :=
do
  let (ns, cs) := L.unzip
  IO.println f!"string: {String.ofList cs}"
  IO.println f!"# pars: {String.ofList (ns.map (fun n => (Nat.toDigits 10 n)[0]!))}"

inductive HList
  | fromNat : Nat → HList
  | fromList : List HList → HList
  deriving BEq, Inhabited

open HList

partial def preS : HList → String
  | fromNat na => toString na
  | fromList l => toString (l.map preS)

instance : ToString HList where
  toString := preS

instance (n : Nat) : OfNat HList n where
  ofNat := fromNat n

instance [h : Coe α HList]: Coe (List α) HList where
  coe := fun l => fromList (l.map h.coe)

instance : Coe (List Nat) HList where
  coe := fun l => fromList (l.map fromNat)

def HList.length : HList → Nat
  | fromNat _ => 0
  | fromList l => l.length

def introIparAux : List Char → String
  | []      => ""
  | '['::cs => "fromList [" ++ introIparAux cs
  | c::cs   => String.ofList [c] ++ introIparAux cs

def introIpar (str : String) : String :=
introIparAux str.toList

def pro : String := "[[[4],[[9,9,4,10,8],[2,2,4,8,5],10,[4,4,10,7,2]],5,7,7]]"

def getNat : List Char → Nat × List Char
  | ms => ((String.ofList (ms.takeWhile Char.isDigit)).toNat?.getD 0, ms.dropWhile Char.isDigit)

#eval getNat "123,45".toList
#eval getNat ",45".toList

def countParens : Nat → List Char → List (Nat × Char)
  | _, []      => []
  | n, '['::cs => (n + 1, '[') :: countParens (n + 1) cs
  | n, ']'::cs => (n, ']') :: countParens (n - 1) cs
  | n, c::cs   => (n, c) :: countParens n cs

def getParens (L : List Char) : List Char × List Char :=
if ! L[0]! == '[' then ([], L) else
let cL := countParens 0 L
((cL.takeWhile (fun x => 1 ≤ x.1)).map Prod.snd, (cL.dropWhile (fun x => 1 ≤ x.1)).map Prod.snd)

#eval let (c1, c2) := getParens "[1,[2],[],3,],".toList; [c1,c2].map (String.ofList · : List Char → String)

#eval [fromNat 3, fromNat 5]

instance : HAppend HList HList HList where
  hAppend
   | fromNat n,  fromNat m  => fromList [fromNat n, fromNat m]
   | fromList L, fromNat m  => fromList [fromList L, fromNat m]
   | fromNat m,  fromList L => fromList [fromNat m, fromList L]
   | fromList L, fromList M => fromList (L ++ M)


partial def read : List Char → HList
  | [] => fromList []
--  | ['[', ']'] => fromList []
  | L@('['::_) => let (par, rest) := getParens L
    let parsedPar := (String.splitOn (String.ofList (par.drop 1).dropLast) ",").map (read ∘ String.toList)
    dbg_trace parsedPar
    let joinedPar := match parsedPar with
      | [] => fromList []
      | c::cs => cs.foldl (fun x y => x ++ y) c
    --(parsedPar).foldl (· ++ ·) (fromList [])
--    dbg_trace rest
--    dbg_trace par
--    dbg_trace parsedPar
    if rest == [] then
--    fromList []
    joinedPar else joinedPar ++ read (rest.drop 1)
  | L => --fromList []
          let (n, rest) := getNat L; --dbg_trace n
          if rest == [] then fromNat n else fromNat n ++ read (rest.drop 1)


#eval fromList [1, 3] ++ fromList [2] ++ fromList [3]
#eval read "[1,2,3,4,1,[5],6]".toList
#eval read "[[1,2,3],[4],1,5,6]".toList

#eval fromList [fromList [fromNat 1,fromNat 2,fromNat 3], fromList [fromNat 4], fromNat 1,fromNat 5,fromNat 6]

/-
def getPar : List Char → List Char × List Char
  |

#eval do
  let inp := (← IO.FS.readFile input)
  let pair := (String.splitOn inp "\n\n").map (fun y => String.splitOn y "\n")
  dbg_trace pair[0]!
  IO.println "def pinp := #["
  for p in pair.dropLast do
    IO.println f!"({introIpar (p[0]!)},\n  {introIpar p[1]!}),"
  IO.println f!"({introIpar (pair.getLast![0]!)},\n  {introIpar pair.getLast![1]!}) ]"

#eval do
  let inp := (← IO.FS.readFile input).toList
  let
  --dbg_trace inp

#exit
-/





-- The pasted data uses `ipar`, an older name of `fromList`.
def ipar : List HList → HList := fromList

set_option maxRecDepth 10000

def pinp := #[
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

#eval digNat [1,1,3,1,1] [1,1,5,1,1]                                      -- 1 true
#eval digNat [[1],[2,3,4]] (fromList [[1],4])                             -- 2 true
#eval digNat [9]  [[8,7,6]]                                               -- 3 false
#eval digNat (fromList [[4,4],4,4]) (fromList [[4,4],4,4,4])              -- 4 true
#eval digNat [7,7,7,7] [7,7,7]                                            -- 5 false
#eval digNat (fromList []) [3]                                            -- 6 true
#eval digNat (fromList [fromList [fromList []]]) (fromList [fromList []]) -- 7 false

partial def anc (l r : HList) : Bool :=
let (l1, r1) := digNat l r
match l1, r1 with
  | [], _ => true
  | _, [] => false
  | x::xs, y::ys => x < y || (x == y && anc xs ys)

#eval anc [1,1,3,1,1] [1,1,5,1,1]                                      -- 1 true
#eval anc [[1],[2,3,4]] (fromList [[1],4])                             -- 2 true
#eval anc [9]  [[8,7,6]]                                               -- 3 false
#eval anc (fromList [[4,4],4,4]) (fromList [[4,4],4,4,4])              -- 4 true
#eval anc [7,7,7,7] [7,7,7]                                            -- 5 false
#eval anc (fromList []) [3]                                            -- 6 true
#eval anc (fromList [fromList [fromList []]]) (fromList [fromList []]) -- 7 false

#eval -- 6101
  Id.run do
  let mut con := 0
  for i in [0:pinp.size] do
    let comp := anc pinp[i]!.1 pinp[i]!.2
    if comp then con := con + (i + 1) else continue
    if comp == anc pinp[i]!.2 pinp[i]!.1 then dbg_trace pinp[i]! else continue
  return con


#eval --  21909
  let (a1, a2) := pinp.unzip
  let m1 := fromList [fromList [2]]
  let m2 := fromList [fromList [6]]
  let soList := Array.qsort (a1 ++ a2 ++ [m1, m2]) anc
  let s1 := (soList.takeWhile (! · == m1)).size
  let s2 := (soList.takeWhile (! · == m2)).size
  (s1 + 1) * (s2 + 1)

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##

end Day13
