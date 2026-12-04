import Advents.Utils

/-!
Copied from `AoC/MyLems.lean`: `topElts` and the two helpers that it uses.
-/
namespace List

def findMax : List Nat → Nat
  | (a::as) => let A := as.findMax; max a A
  | _       => 0

def remove : Nat → List Nat → List Nat
  | _, []    => []
  | a, b::bs => if a = b then bs else b::bs.remove a

def topElts : Nat → List Nat → List Nat
  | _, []  => []
  | 0, _   => []
  | n+1, l => let L := l.findMax; L::(l.remove L).topElts n

end List

set_option profiler true

namespace Day11

def input : System.FilePath := ("Advents"/"AoC2022"/"day11" : System.FilePath).withExtension "input"

def newSplit (sep : String) (S : List String) : List String :=
(S.map fun s => s.splitOn sep).flatten

def newSplits : List String → List String → List String
  | [],    w => w
  | s::ss, w => newSplits ss (newSplit s w)

def sq (x : Nat) : Nat := x ^ 2

#eval 2 * 3 * 5 * 7 * 11 * 13 * 17 * 19
def modul := 9699690

/--
* `some true` means `+`
* `some false` means `*`
* `none` means `· ^ 2`
-/
def pm (M : String) : (List Nat) × Option Bool :=
let ini := (newSplits [", ", " "] (M.splitOn "\n"))
(((ini.map fun s => if s.isNat then some s.toNat! else none).filter (· ≠ none)).map Option.get!,
  if (ini.filter (· = "old")).length == 2 then none else some (M.splitOn.filter (· = "*")).isEmpty)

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

def monUpdate (L : List (List Nat)) (mv : Nat × Nat) : List (List Nat) :=
L.take mv.1 ++ [L[mv.1]! ++ [mv.2]] ++ L.drop (mv.1 + 1)

def monRec (L : List (List Nat)) : List (Nat × Nat) → List (List Nat)
  | []      => L
  | m::ms => monRec (monUpdate L m) ms

def oneMonkey (j : Nat) (fns : List (Nat → Nat × Nat)) (D : List (List Nat)) : List (List Nat) :=
let mvs := D[j]!.map fns[j]!
monRec (D.take j ++ [[]] ++ D.drop (j + 1)) mvs

def oneRound' (fns : List (Nat → Nat × Nat)) (D : List (List Nat)) : List (List Nat) :=
Id.run do
  let mut tally := []
  let mut new := D.take (D.length - 1)
  for i in [0:D.length - 1] do
    tally := tally ++ [new[i]!.length]
    new := oneMonkey i fns new
  return new ++ [D.getLast!.zipWith (· + ·) tally]

def manyRounds' (fns : List (Nat → Nat × Nat)) : List (List Nat) → Nat → List (List Nat)
  | D, 0     => D
  | D, n + 1 => manyRounds' fns (oneRound' fns D) n

def part (n : Nat) : IO Nat := do
  let inp := ← IO.FS.readFile input
  let (rds, fufu) := match n with
    | 1 => (20, pmFun1)
    | 2 => (10000, pmFun2)
    | _ => panic "There were only two parts!"
  let (obMo, fuMo) := (((inp.splitOn "\n\n").map pm).map fufu).unzip
  let mob := (manyRounds' fuMo (obMo ++ [[0,0,0,0,0,0,0,0]]) rds).getLast!
  let fin1 := mob.topElts 2
  return fin1.prod

#eval part 1 -- 69918
#eval part 2 -- 19573408701

end Day11
