set_option profiler true

namespace Day04

def input : System.FilePath := ("Advents"/"AoC2022"/"day04" : System.FilePath).withExtension "input"

def contained (I : List Nat) : Bool :=
(I[0]! ≤ I[2]! && I[3]! ≤ I[1]!) || (I[2]! ≤ I[0]! && I[1]! ≤ I[3]!)

def overlap (I : List Nat) : Bool :=
I[2]! ≤ I[1]! && I[0]! ≤ I[3]!

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  let spl := ((inp.map fun li => (li.splitOn "-").map
    fun se => se.splitOn ",").map List.flatten).map fun x => x.map String.toNat!
  match n with
    | 1 => return ((spl.map contained).filter id).length
    | 2 => return ((spl.map overlap).filter id).length
    | _ => panic "There were only two parts!"

#eval part 1 -- 509
#eval part 2 -- 870

end Day04
