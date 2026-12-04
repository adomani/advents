import Advents.Utils

set_option profiler true

namespace Day03

def input : System.FilePath := ("Advents"/"AoC2022"/"day03" : System.FilePath).withExtension "input"

def List.halves [BEq α] (L : List α) : List α × List α :=
(L.take (L.length / 2), L.drop (L.length / 2))

def reps (L M : List Char) : List Char :=
(L.map fun a => M.filter (a = ·)).flatten.eraseDups

def findRep (L : Array String) : List Char :=
(L.map fun M => let (l, r) := List.halves M.toList; reps l r).toList.flatten

--#eval 'a'.toNat - 96
--#eval 'z'.toNat
--#eval 'A'.toNat - 38
--#eval 'Z'.toNat

def CharWeights (c : Char) : Nat := let cNat := c.toNat
if cNat ≤ 90 then cNat - 38 else cNat - 96

def getCommon : List String → List Char
  | a::b::c::cs => reps (reps a.toList b.toList) c.toList ++ getCommon cs
  | _ => []

--#eval ["a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z"].map
--  (fun st => CharWeights st.toList[0]!) = (List.iota 26).reverse
--#eval ["A","B","C","D","E","F","G","H","I","J","K","L","M","N","O","P","Q","R","S","T","U","V","W","X","Y","Z"].map
-- (fun st => CharWeights st.toList[0]!) = (List.iota 26).reverse.map (.+26)

def part : Nat → IO Nat
  | 1 => return ((findRep (← IO.FS.lines input)).map CharWeights).sum
  | 2 => return ((getCommon (← IO.FS.lines input).toList).map CharWeights).sum
  | _ => panic "There were only two parts!"

#eval part 1 -- 7967
#eval part 2 -- 2716

end Day03
