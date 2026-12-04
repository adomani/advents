import Advents.Utils

set_option profiler true

namespace Day10

def input : System.FilePath := ("Advents"/"AoC2022"/"day10" : System.FilePath).withExtension "input"

instance [OfNat α 0] [Add α] : Add (List α) where
  add := fun l m =>
    if l.length < m.length then
      (l ++ List.replicate (m.length - l.length) 0).zipWith (· + ·) m
    else
      l.zipWith (· + ·) (m ++ List.replicate (l.length - m.length) 0)

def toData : List String → List Int
  | [] => []
  | "noop"::is => [0] ++ toData is
  | st::is => let ins := st.splitOn; let dat := [0, 0] ++ (toData is)
            [(0 : Int), 0, ins[1]!.toInt!] + dat

def spriteC (dat : List Int) (n : Nat) : Int :=
(dat.take n).sum + 1

instance : HMul Int Nat Int where
  hMul := fun z n => z * Int.ofNat n

def part (n : Nat) : IO Int := do
  let dat := toData (← IO.FS.lines input).toList
  let inds := (List.range' 1 6).reverse.map fun i =>  20 + 40 * (6 - i)
  match n with
    | 1 => return ((inds.map (spriteC dat)).zipWith (· * ·) inds).sum
    | 2 => let spriteP :=(List.range' 1 dat.length).map (spriteC dat)
           for i in [0:6] do
             let curSpr := spriteP.drop (i * 40)
             let vis? := (List.range' 1 39).map
               fun pos => ((pos - 1 - (curSpr[(pos - 1)]!)).natAbs ≤ 1 : Bool)
             let row := vis?.map fun px => if px then '#' else ' '
             IO.println (row.foldl String.push "")
           return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- 13920
#eval part 2 -- 0
/-
####  ##  #    #  # ###  #    ####   ##
#    #  # #    #  # #  # #    #       #
###  #    #    #### ###  #    ###     #
#    # ## #    #  # #  # #    #       #
#    #  # #    #  # #  # #    #    #  #
####  ### #### #  # ###  #### #     ##
-/

end Day10
