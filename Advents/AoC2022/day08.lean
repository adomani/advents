import Advents.Utils

/--
`List.transpose` is in a Batteries module that this repository does not build: this version
uses `Array.transpose` from `Advents.Utils`, and so needs an `Inhabited` instance.
-/
def List.transpose [Inhabited α] (l : List (List α)) : List (List α) :=
  (l.map List.toArray).toArray.transpose.toList.map Array.toList

set_option profiler true

namespace Day08

def input : System.FilePath := ("Advents"/"AoC2022"/"day08" : System.FilePath).withExtension "input"

def pairVisible (l m : List Nat) : (List Bool) × (List Nat) :=
((l.zip m).map (fun x => if x.1 < x.2 then (true, x.2) else (false, x.1))).unzip

def scanAux : List Nat → List (List Nat) → List (List Bool)
  | _,  []    => []
  | ms, a::bs => let (bools, maxs) := pairVisible ms a
               [bools] ++ scanAux maxs bs

def scan1 (sq : List (List Nat)) : List (List Bool) :=
[(List.replicate sq[0]!.length 0).map (fun _ => true)] ++ scanAux sq[0]! (sq.drop 1)

def rotate [Inhabited α] (sq : List (List α)) : List (List α) := sq.reverse.transpose

def rotate' [Inhabited α] (sq : List (List α)) : List (List α) := sq.transpose.reverse

def scans (sq : List (List Nat)) :
    (List (List Bool)) × (List (List Bool)) × (List (List Bool)) × (List (List Bool)) :=
( scan1 sq, rotate' (scan1 (rotate sq)), rotate' (rotate' (scan1 (rotate (rotate sq)))), rotate (scan1 (rotate' sq)) )

local instance : Add Bool where
  add := or

local instance [Add α] : Add (List α) where
  add := List.zipWith (·+·)

local instance [HMul α α α] : HMul (List α) (List α) (List α) where
  hMul := List.zipWith (·*·)

def seesUntil (n : Nat ) : List Nat → Nat
  | []    => 0
  | [_]   => 1
  | a::as => if a < n then seesUntil n as + 1 else 1

def sees1 : List Nat → List Nat
  | [] => []
  | a::as => seesUntil a as :: sees1 as

def sees (sq : List (List Nat)) :
    (List (List Nat)) × (List (List Nat)) × (List (List Nat)) × (List (List Nat)) :=
( sq.map sees1, rotate' ((rotate sq).map sees1),
  rotate' (rotate' ((rotate (rotate sq)).map sees1)), rotate ((rotate' sq).map sees1) )

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  match n with
    | 1 => let (s1,s2,s3,s4) := scans (inp.map fun li => li.toList.map fun c => ("".push c).toNat!)
           return ((s1 + s2 + s3 + s4).flatten.filter id).length
    | 2 => let (t1,t2,t3,t4) :=  sees (inp.map fun li => li.toList.map fun c => ("".push c).toNat!)
           return (t1 * t2 * t3 * t4).flatten.max?.get!
    | _ => panic "There were only two parts!"

#eval part 1 -- 1546
#eval part 2 -- 519064

end Day08
