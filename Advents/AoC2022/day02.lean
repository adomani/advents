import Advents.Utils

set_option profiler true

namespace Day02

def input : System.FilePath := ("Advents"/"AoC2022"/"day02" : System.FilePath).withExtension "input"

def toNat : String → Nat
  | "A" => 1
  | "B" => 2
  | "C" => 3
  | "X" => 1
  | "Y" => 2
  | "Z" => 3
  | _   => 10

def rpssum1 : List Nat → Nat
  | [a, b] => b + 3 * ((b + 4 - a) % 3)
  | _      => panic "there should be two entries"

def rpssum2 : List Nat → Nat
  | [a, 1] => rpssum1 [a, ((a + 1) % 3) + 1]
  | [a, 2] => rpssum1 [a, a]
  | [a, 3] => rpssum1 [a, a % 3 + 1]
  | _      => panic "there should be two entries"

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  match n with
    | 1 => return (inp.map fun li => rpssum1 (li.splitOn.map toNat)).sum
    | 2 => return (inp.map fun li => rpssum2 (li.splitOn.map toNat)).sum
    | _ => panic "There were only two parts!"

#eval part 1 -- 13924
#eval part 2 -- 13448

end Day02
