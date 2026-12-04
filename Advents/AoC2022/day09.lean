set_option profiler true

namespace Day09

def input : System.FilePath := ("Advents"/"AoC2022"/"day09" : System.FilePath).withExtension "input"

instance [Add α] : Add (List α) where
  add := List.zipWith (· + ·)

instance [Sub α] : Sub (List α) where
  sub := List.zipWith (· - ·)

def tr (n : Int) : Int := if n < 0 then -1 else min n 1

def step : String → List Int
  | "R" => [ 1,  0]
  | "L" => [-1,  0]
  | "U" => [ 0,  1]
  | "D" => [ 0, -1]
  | _   => []

def tailApproach (t h : List Int) : List Int :=
let d   := h - t
let trd := d.map tr
if trd ≠ d then t + trd else t

def firstTrace : List Int → List String → List (List Int)
  | st, []    => [st]
  | st, m::ms => let st' := st + step m; st' :: firstTrace st' ms

def follower : List Int → List (List Int) → List (List Int)
  | st, []    => [st]
  | st, m::ms => let st' := tailApproach st m; [st'] ++ follower st' ms

def bound := 6000

def part (n : Int) : IO Int := do
  let inp := (← IO.FS.lines input).toList
  let moves :=(inp.map
  ( fun m => let pair := String.splitOn m " "; List.replicate pair[1]!.toNat! pair[0]!)).flatten

  let moves1 := moves.take bound
  let moves2 := moves.drop bound

  let pathH  := firstTrace [0,0] moves1; let fin0 := pathH.getLast!
  let pathF1 := follower [0,0] pathH;    let fin1 := pathF1.getLast!
  let pathF2 := follower [0,0] pathF1;   let fin2 := pathF2.getLast!
  let pathF3 := follower [0,0] pathF2;   let fin3 := pathF3.getLast!
  let pathF4 := follower [0,0] pathF3;   let fin4 := pathF4.getLast!
  let pathF5 := follower [0,0] pathF4;   let fin5 := pathF5.getLast!
  let pathF6 := follower [0,0] pathF5;   let fin6 := pathF6.getLast!
  let pathF7 := follower [0,0] pathF6;   let fin7 := pathF7.getLast!
  let pathF8 := follower [0,0] pathF7;   let fin8 := pathF8.getLast!
  let pathF9 := follower [0,0] pathF8;   let fin9 := pathF9.getLast!


  let spathH  := firstTrace fin0 moves2
  let spathF1 := follower fin1 spathH
  let spathF2 := follower fin2 spathF1
  let spathF3 := follower fin3 spathF2
  let spathF4 := follower fin4 spathF3
  let spathF5 := follower fin5 spathF4
  let spathF6 := follower fin6 spathF5
  let spathF7 := follower fin7 spathF6
  let spathF8 := follower fin8 spathF7
  let spathF9 := follower fin9 spathF8

  match n with
    | 1 => return (pathF1.eraseDups ++ spathF1.eraseDups).eraseDups.length
    | 2 => return (pathF9.eraseDups ++ spathF9.eraseDups).eraseDups.length
    | _ => panic "There were only two parts!"

#eval part 1 -- 6026
#eval part 2 -- 2273

end Day09
