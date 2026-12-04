import Advents.Utils
import Std.Data.TreeSet

/-- Copied from `AoC/MyLems.lean`. -/
def nonNegMod (z : Int) (n : Nat) : Nat :=
((n + (z % n)) % n).natAbs

/-- Copied from `AoC/dirs.lean`. -/
inductive mo | U | L | R | D | S deriving BEq, Inhabited

/-- `List.transpose` is in a Batteries module that this repository does not build:
this stand-in goes through `Array.transpose` of `Advents.Utils`. -/
def List.transpose [Inhabited α] (l : List (List α)) : List (List α) :=
(l.map List.toArray).toArray.transpose.toList.map Array.toList

def List.posOf [BEq α] : Nat → List α → List α → List Nat
  | _, _,        [] => []
  | _, [],        _ => []
  | n, c::cs, a::as => if a == c then n :: (List.posOf (n+1) cs as) else (List.posOf (n+1) (c::cs) as)

#eval List.posOf 0 [1,1,2,3] [4,5,1,4,2,1,2,1,3]
#eval List.posOf 0 [1,2] [4,5,1,4,1,3]

def List.poss [BEq α] (c : α) (L : List α) : List Nat :=
List.posOf 0 (List.replicate L.length c) L

example : [4,5,1,4,2,1,2,1,3].poss 1 = [2, 5, 7] := by rfl
example : [4,5,1,4,2,1,2,1,3].poss 2 = [4, 6] := by rfl

def String.posChar (L : String) (c : Char) : List Nat :=
List.poss c L.toList

def List.posChar (L : List String) (c : Char) : List (List Nat) :=
L.map <| (String.posChar · c)

#eval ["ab<cd>", "a<cd><<<d<><"].posChar '<'
#eval ["ab<cd>", "a<cd><<<d<><"].posChar '>'
#check List.transpose
#eval (([] : List Nat)[0]!)
def List.transpose1 [Inhabited α] (L : List (List α)) : List (List α) :=
let Lth := (L.map List.length).max?.get!
(List.range' 1 Lth).reverse.map <| fun j =>
Id.run do
  let mut col := []
  for i in [0:L.length] do
    col := col ++ [L[i]![Lth - j]!]
  return col

#eval do
  IO.println [[1,2,3,4], [5,6,7,8]]
  IO.println [[1,2,3,4], [5,6,7,8]].transpose

def List.transposeString (L : List String) : List String :=
let Lth := (L.map String.length).max?.get!
(List.range' 1 Lth).reverse.map <| fun j =>
Id.run do
  let mut col := ""
  for i in [0:L.length] do
    col := col.push (String.Pos.Raw.get L[i]! ⟨Lth - j⟩)
  return col

def List.transposeHalf [Inhabited α] (L : List (List (List α))) : List (List (List α)) :=
L.take (L.length / 2) ++ ((L.drop (L.length / 2)).map List.transpose)

#eval do
  IO.println ["1234", "5678"]
  IO.println ["1234", "5678"].transposeString

def List.replaceAtOne [Inhabited α] (f : α → α) (L : List α) (n : Nat) : List α :=
if L.length < n then L else
(L.take (n - 1)) ++ [f L[n]!] ++ L.drop n

def List.replaceAt [Inhabited α] (f : α → α) (L : List α) : List Nat → List α
  | []    => L
  | n::ns => (L.replaceAtOne f n).replaceAt f ns

set_option profiler true

namespace Day24

def draw (L : List String) (padc : Char := ' ') : IO Unit := do
  let lth := (L.map (String.length)).max?.get!
  let decs : String :=
    .ofList ((List.range' 1 lth).reverse.map fun i => if ((lth - i) % 10) == 0 then (Nat.toDigits 10 (lth - i)).take 1 else [' ']).flatten
  let seq : String :=
    .ofList ((List.range' 1 lth).reverse.map (fun i => (Nat.toDigits 10 (lth - i)).getLast!))
  let sep : String := "|" ++ decs ++ "|\n" ++ "|" ++ seq ++ "|"
  IO.println sep
  for li in [0:L.length] do
    let l := L[li]!
    let pad : String := .ofList (List.replicate (lth - l.length) padc)
    let ls := (Nat.toDigits 10 li).foldl String.push ""
    let toPrint := ("|" ++ l ++ pad ++ "|")
       ++ ls
    IO.println toPrint
  IO.println ("+".pushn '-' lth ++ "+")
  IO.println sep

def rowToString (n : Nat) (row : List (mo × (Int × Int))) : String :=
Id.run do
let mut str := ""
for i in [0:n] do
  let sr := row.find? (fun x => Prod.snd (Prod.snd x) == Int.ofNat i)
  let newc := match sr with
    | some (d, _) =>
      match d with
        | mo.R => '>'
        | mo.L => '<'
        | mo.U => '^'
        | mo.D => 'v'
        | mo.S => '#'
    | _ => ' '
  str := str.push newc
return str

def arrow (L : List (List (mo × (Int × Int)))) : List String :=
let lrows := (L.map List.length).max?.get!
L.map (rowToString (lrows + 1))

def input : System.FilePath := ("Advents"/"AoC2022"/"day24" : System.FilePath).withExtension "input"
def maze : IO (List String) := return (← IO.FS.lines input).toList
#eval do draw (← maze)
#eval return ((← maze).map String.length).eraseDups

def innerMaze : IO (List String) := do
  let mz := ← maze
  return (mz.dropLast.drop 1).map fun l => ((l.dropEnd 1).drop 1).copy

#eval do draw (← innerMaze)

def mtest := [ "#.#####", "#.....#", "#>....#", "#.....#", "#...v.#", "#.....#", "#####.#" ]

def test := [ "#.######",
              "#>>.<^<#",
              "#.<..<<#",
              "#>v.><>#",
              "#<^v^^>#",
              "######.#"]

open mo

/--  The order is `<`, `>`, `^`, `v`. -/
def readInput (L : List String) : List (List (List Nat)) :=
(['<', '>'].map L.posChar ++ (['^', 'v'].map L.transposeString.posChar))

#eval (readInput ["vab<cd>     vv^ ", "a<cv><<<^<><"])
#eval (readInput ["vab<cd>     vv^ ", "a<cv><<<^<><"]).flatten.flatten.length == 16

#eval ["vab<cd>     vv^ ", "a<cv><<<^<><"].map <| fun L =>
  (['<', '>'].map L.posChar).flatten

def maskOne (L : List String) (c : Char) (d : Char := '.') : List (List Char) :=
L.map fun l => l.toList.map fun x => if x == c then c else d

#eval do
  let S := ['<', '>', '^', 'v'].map (fun x => ((maskOne mtest x).map String.ofList))
  for s in S do draw s; println! ""

def maskInput (L : List String) : List (List (List Char)) :=
['<', '>', '^', 'v'].map (fun x => (maskOne L x))

#eval do
  for s in maskInput mtest do
    draw (s.map String.ofList); println! ""

#eval do
  for s in maskInput (← maze) do
    draw (s.map String.ofList); println! ""

#eval do
  for s in maskInput (← innerMaze) do
    draw (s.map String.ofList); println! ""

def maskInner (L : List String) : List (List (List Char)) :=
maskInput ((L.dropLast.drop 1).map fun l => ((l.dropEnd 1).drop 1).copy)

#eval do
  for s in maskInner mtest do
    draw (s.map String.ofList); println! ""

def maskInner' (L : List String) : List (List (List Char)) :=
(maskInner L).transposeHalf

#eval do
  for s in maskInner' ["pad", "#<>^v#", "pad"] do
    draw (s.map String.ofList); println! ""

def _root_.List.shGet [Inhabited α] (L : List α) (sh : Int) (pos : Nat) : α :=
L[nonNegMod (sh + pos) L.length]!

def _root_.List.blizAt (time : Int) (pos : Nat × Nat) : List (List (List Char)) → List Char
  | [left, right, up, down] =>
    [ left[pos.1]!.shGet ( time) pos.2,
     right[pos.1]!.shGet (-time) pos.2,
        up[pos.2]!.shGet ( time) pos.1,
      down[pos.2]!.shGet (-time) pos.1]
  | _ => unreachable!

#eval do
  for s in (maskInner' mtest) do
    draw (s.map String.ofList)
  return (maskInner' mtest).blizAt (-2) (1,3)

#eval do  let col := 0; let sh := 3
          dbg_trace String.ofList ((maskInner' (← maze)).blizAt sh (0,col))
          draw (← maze)

def _root_.List.blizAt? (time : Int) (pos : Nat × Nat) (L : List (List (List Char))) : Bool :=
((L.blizAt time pos).find? (! · == '.')).isSome

#eval do  let col := 0; let sh := 2
          dbg_trace String.ofList ((maskInner' (← maze)).blizAt sh (0,col))
          dbg_trace ((maskInner' (← maze)).blizAt? sh (0,col))
          draw (← maze)

instance : HAdd (Nat × Nat) mo (Nat × Nat) where hAdd
  | pos, S => pos
  | pos, U => (pos.1-1, pos.2)
  | pos, D => (pos.1+1, pos.2)
  | pos, L => (pos.1,   pos.2-1)
  | pos, R => (pos.1,   pos.2+1)

#eval [S, U, D, L, R].map ((0,0) + ·)
#eval [S, U, D, L, R].map ((1,1) + ·)

#eval do  let inPos := (0,0)
          let mz := ← maze
          let pa := maskInner' mz
          for min in [0:100] do
            if ! pa.blizAt? min inPos then dbg_trace min
#eval do draw (← maze)

#eval 0

#eval do  let bd := 17; let test? := true
          let inPos := (0,0)
          let mzr ← maze
          let (mz, fin, min0) := if test? then (test, (3,5), 1) else (mzr, (34,99), 2)
          let pa := maskInner' mz
--          draw mz
          let _ := @lexOrd
          let mut q := (Std.TreeSet.empty.insert (min0, inPos) : Std.TreeSet _ compare)
          let mut mi := min0
          while ! q.isEmpty && mi ≤ bd do
            dbg_trace f!"min: {mi}, possible positions: {q.toList.length}"
            mi := mi + 1
            for qi@(_, pos) in q do
              if pos == fin then dbg_trace f!"fine! {qi} → {(qi.1 + 1, "end")}"; q := q.filter (fun _ => false); break
              let cands := [S, U, D, L, R].filter (fun d : mo => ! pa.blizAt? mi (pos + d))
              let nPos := (cands.map (pos + · : mo → Nat × Nat)).eraseDups
              for np in nPos do
                q := q.insert (mi, np)
              q := q.erase qi

#eval do  let bd := 17; let test? := true
          let ini := (0,0); let fin := if test? then (3,5) else (34,99)
          let mzr ← maze
          let (mz, min0) := if test? then (test, 1) else (mzr, 2)
          let pa := maskInner' mz
--          draw mz
          let _ := @lexOrd
          let mut q := (Std.TreeSet.empty.insert (min0, ini) : Std.TreeSet _ compare)
          let mut mi := min0
          while ! q.isEmpty && mi ≤ bd do
            dbg_trace f!"min: {mi}, possible positions: {q.toList.length}"
            mi := mi + 1
            for qi@(_, pos) in q do
              if pos == fin then
                dbg_trace f!"fine! {qi} → {(qi.1 + 1, "end")}"
                q := q.filter (fun _ => false)
                break
              let cands := [S, U, D, L, R].filter (fun d : mo => ! pa.blizAt? mi (pos + d))
              let nPos := (cands.map (pos + · : mo → Nat × Nat)).eraseDups
              for np in nPos do
                q := q.insert (mi, np)
              q := q.erase qi
#eval 0
def fromTo (mz : List String) (ini fin : Nat × Nat) (min0 : Nat) (bd : Nat := 250) : Nat :=
let pa := maskInner' mz
let _ := @lexOrd
Id.run do
let mut q := (Std.TreeSet.empty.insert (min0, ini) : Std.TreeSet _ compare)
let mut mi := min0
let mut final := 0
while ! q.isEmpty && mi ≤ min0 + bd do
  dbg_trace f!"min: {mi}, possible positions: {q.toList.length}"
  mi := mi + 1
  for qi@(_, pos) in q do
    if pos == fin then
      dbg_trace f!"fine! {qi} → {(qi.1 + 1, "end")}"
      q := q.filter (fun _ => false)
      final := qi.1 + 1
      break
    let cands := [S, U, D, L, R].filter (fun d : mo => ! pa.blizAt? mi (pos + d))
    let nPos := (cands.map (pos + · : mo → Nat × Nat)).eraseDups
    for np in nPos do
      q := q.insert (mi, np)
    q := q.erase qi
return final

--#eval do  let bd := 1; let test? := false
--          let ini := (0,0); let fin := if test? then (3,5) else (34,99)
--          let (mz, min0) := if test? then (test, 1) else (← maze, 2)
--          return fromTo mz ini fin min0 240

#eval 0

def nextFree (mz : List String) (pos : Nat × Nat) (time : Nat) : Nat :=
let pa := maskInner' mz
Id.run do
let mut min := time + 1
while pa.blizAt? min pos do
  min := min + 1
return min

#eval 0

#eval do  let test? := true;
          let ini := (0,0); let fin := if test? then (3,5) else (34,99)
          let mzr ← maze
          let (mz, min0) := if test? then (test, 1) else (mzr, 2)
          let mfin := 477 --fromTo mz ini fin min0 240
          let mut first := nextFree mz ini mfin
          let mut newt := 0
          let mut con := 0
          while newt == 0 && con ≤ 0 do
            dbg_trace f!"trying first = {first}"
            newt := fromTo mz ini fin first 300
            first := nextFree mz ini first
            con := con + 1

/-
#eval do  let test? := false;
          let ini := (0,0); let fin := if test? then (3,5) else (34,99)
          let (mz, min0) := if test? then (test, 1) else (← maze, 2)
          let mfin := 477 --fromTo mz ini fin min0 240
          let mut first := nextFree mz ini mfin
          let mut newt := 0
          let mut con := 0
          while newt == 0 && con ≤ 0 do
            dbg_trace f!"trying first = {first}"
            newt := fromTo mz ini fin first 300
            first := nextFree mz ini first
            con := con + 1

d24.lean:306:29
Expected type
⊢ IO PUnit
Messages (2)
d24.lean:306:0
interpretation of _eval._boxed took 654s
d24.lean:306:0
trying first = 479
min: 479, possible positions: 1
min: 480, possible positions: 1
min: 481, possible positions: 2
min: 482, possible positions: 4
min: 483, possible positions: 6
min: 484, possible positions: 7
min: 485, possible positions: 8
min: 486, possible positions: 12
min: 487, possible positions: 11
min: 488, possible positions: 15
min: 489, possible positions: 14
min: 490, possible positions: 9
min: 491, possible positions: 10
min: 492, possible positions: 11
min: 493, possible positions: 11
min: 494, possible positions: 15
min: 495, possible positions: 17
min: 496, possible positions: 19
min: 497, possible positions: 18
min: 498, possible positions: 20
min: 499, possible positions: 27
min: 500, possible positions: 21
min: 501, possible positions: 20
min: 502, possible positions: 20
min: 503, possible positions: 20
min: 504, possible positions: 26
min: 505, possible positions: 32
min: 506, possible positions: 34
min: 507, possible positions: 41
min: 508, possible positions: 39
min: 509, possible positions: 44
min: 510, possible positions: 47
min: 511, possible positions: 43
min: 512, possible positions: 39
min: 513, possible positions: 36
min: 514, possible positions: 38
min: 515, possible positions: 36
min: 516, possible positions: 43
min: 517, possible positions: 47
min: 518, possible positions: 54
min: 519, possible positions: 67
min: 520, possible positions: 58
min: 521, possible positions: 67
min: 522, possible positions: 77
min: 523, possible positions: 73
min: 524, possible positions: 74
min: 525, possible positions: 83
min: 526, possible positions: 91
min: 527, possible positions: 107
min: 528, possible positions: 105
min: 529, possible positions: 124
min: 530, possible positions: 117
min: 531, possible positions: 133
min: 532, possible positions: 142
min: 533, possible positions: 148
min: 534, possible positions: 153
min: 535, possible positions: 148
min: 536, possible positions: 154
min: 537, possible positions: 163
min: 538, possible positions: 157
min: 539, possible positions: 178
min: 540, possible positions: 188
min: 541, possible positions: 189
min: 542, possible positions: 203
min: 543, possible positions: 209
min: 544, possible positions: 214
min: 545, possible positions: 215
min: 546, possible positions: 220
min: 547, possible positions: 231
min: 548, possible positions: 227
min: 549, possible positions: 236
min: 550, possible positions: 227
min: 551, possible positions: 261
min: 552, possible positions: 273
min: 553, possible positions: 281
min: 554, possible positions: 280
min: 555, possible positions: 281
min: 556, possible positions: 302
min: 557, possible positions: 309
min: 558, possible positions: 301
min: 559, possible positions: 313
min: 560, possible positions: 312
min: 561, possible positions: 325
min: 562, possible positions: 328
min: 563, possible positions: 340
min: 564, possible positions: 343
min: 565, possible positions: 358
min: 566, possible positions: 379
min: 567, possible positions: 357
min: 568, possible positions: 365
min: 569, possible positions: 350
min: 570, possible positions: 341
min: 571, possible positions: 360
min: 572, possible positions: 354
min: 573, possible positions: 357
min: 574, possible positions: 361
min: 575, possible positions: 363
min: 576, possible positions: 362
min: 577, possible positions: 360
min: 578, possible positions: 373
min: 579, possible positions: 366
min: 580, possible positions: 395
min: 581, possible positions: 385
min: 582, possible positions: 390
min: 583, possible positions: 404
min: 584, possible positions: 400
min: 585, possible positions: 401
min: 586, possible positions: 406
min: 587, possible positions: 398
min: 588, possible positions: 397
min: 589, possible positions: 399
min: 590, possible positions: 386
min: 591, possible positions: 394
min: 592, possible positions: 395
min: 593, possible positions: 426
min: 594, possible positions: 443
min: 595, possible positions: 413
min: 596, possible positions: 462
min: 597, possible positions: 443
min: 598, possible positions: 441
min: 599, possible positions: 444
min: 600, possible positions: 397
min: 601, possible positions: 446
min: 602, possible positions: 468
min: 603, possible positions: 475
min: 604, possible positions: 459
min: 605, possible positions: 484
min: 606, possible positions: 486
min: 607, possible positions: 509
min: 608, possible positions: 501
min: 609, possible positions: 526
min: 610, possible positions: 506
min: 611, possible positions: 519
min: 612, possible positions: 533
min: 613, possible positions: 532
min: 614, possible positions: 552
min: 615, possible positions: 570
min: 616, possible positions: 574
min: 617, possible positions: 556
min: 618, possible positions: 553
min: 619, possible positions: 574
min: 620, possible positions: 592
min: 621, possible positions: 621
min: 622, possible positions: 621
min: 623, possible positions: 636
min: 624, possible positions: 638
min: 625, possible positions: 622
min: 626, possible positions: 626
min: 627, possible positions: 641
min: 628, possible positions: 655
min: 629, possible positions: 665
min: 630, possible positions: 620
min: 631, possible positions: 675
min: 632, possible positions: 699
min: 633, possible positions: 691
min: 634, possible positions: 681
min: 635, possible positions: 674
min: 636, possible positions: 704
min: 637, possible positions: 703
min: 638, possible positions: 719
min: 639, possible positions: 711
min: 640, possible positions: 726
min: 641, possible positions: 689
min: 642, possible positions: 688
min: 643, possible positions: 687
min: 644, possible positions: 699
min: 645, possible positions: 707
min: 646, possible positions: 737
min: 647, possible positions: 731
min: 648, possible positions: 723
min: 649, possible positions: 714
min: 650, possible positions: 676
min: 651, possible positions: 706
min: 652, possible positions: 723
min: 653, possible positions: 725
min: 654, possible positions: 720
min: 655, possible positions: 733
min: 656, possible positions: 737
min: 657, possible positions: 766
min: 658, possible positions: 782
min: 659, possible positions: 789
min: 660, possible positions: 769
min: 661, possible positions: 791
min: 662, possible positions: 785
min: 663, possible positions: 791
min: 664, possible positions: 804
min: 665, possible positions: 751
min: 666, possible positions: 825
min: 667, possible positions: 813
min: 668, possible positions: 835
min: 669, possible positions: 824
min: 670, possible positions: 820
min: 671, possible positions: 813
min: 672, possible positions: 860
min: 673, possible positions: 895
min: 674, possible positions: 905
min: 675, possible positions: 926
min: 676, possible positions: 894
min: 677, possible positions: 891
min: 678, possible positions: 896
min: 679, possible positions: 896
min: 680, possible positions: 903
min: 681, possible positions: 931
min: 682, possible positions: 926
min: 683, possible positions: 951
min: 684, possible positions: 993
min: 685, possible positions: 972
min: 686, possible positions: 973
min: 687, possible positions: 953
min: 688, possible positions: 951
min: 689, possible positions: 972
min: 690, possible positions: 951
min: 691, possible positions: 976
min: 692, possible positions: 982
min: 693, possible positions: 1004
min: 694, possible positions: 1002
min: 695, possible positions: 1034
min: 696, possible positions: 1029
min: 697, possible positions: 1035
min: 698, possible positions: 1034
min: 699, possible positions: 1016
min: 700, possible positions: 284
min: 701, possible positions: 509
min: 702, possible positions: 637
min: 703, possible positions: 738
min: 704, possible positions: 808
min: 705, possible positions: 862
min: 706, possible positions: 890
min: 707, possible positions: 944
min: 708, possible positions: 975
min: 709, possible positions: 997
min: 710, possible positions: 1018
min: 711, possible positions: 1056
min: 712, possible positions: 1014
min: 713, possible positions: 1034
min: 714, possible positions: 1071
min: 715, possible positions: 1055
min: 716, possible positions: 1080
fine! (716, (34, 99)) → (717, end)
All Messages (41)

#eval do  let test? := false;
          let ini := (0,0); let fin := if test? then (3,5) else (34,99)
          let (mz, min0) := if test? then (test, 1) else (← maze, 2)
          let mfin := 240 --fromTo mz ini fin min0 240
          let mut first := nextFree mz fin mfin
          let mut newt := 0
          let mut con := 0
          while newt == 0 && con ≤ 0 do
            dbg_trace f!"trying first = {first}"
            newt := fromTo mz fin ini first 3
            first := nextFree mz fin first
            con := con + 1

d24.lean:306:29
Expected type
⊢ IO PUnit
Messages (2)
d24.lean:306:0
interpretation of _eval._boxed took 930s
d24.lean:306:0
trying first = 241
min: 241, possible positions: 1
min: 242, possible positions: 2
min: 243, possible positions: 2
min: 244, possible positions: 3
min: 245, possible positions: 6
min: 246, possible positions: 8
min: 247, possible positions: 9
min: 248, possible positions: 9
min: 249, possible positions: 13
min: 250, possible positions: 8
min: 251, possible positions: 11
min: 252, possible positions: 11
min: 253, possible positions: 10
min: 254, possible positions: 8
min: 255, possible positions: 10
min: 256, possible positions: 15
min: 257, possible positions: 16
min: 258, possible positions: 20
min: 259, possible positions: 25
min: 260, possible positions: 28
min: 261, possible positions: 33
min: 262, possible positions: 32
min: 263, possible positions: 37
min: 264, possible positions: 42
min: 265, possible positions: 53
min: 266, possible positions: 53
min: 267, possible positions: 50
min: 268, possible positions: 50
min: 269, possible positions: 59
min: 270, possible positions: 61
min: 271, possible positions: 75
min: 272, possible positions: 75
min: 273, possible positions: 81
min: 274, possible positions: 81
min: 275, possible positions: 86
min: 276, possible positions: 91
min: 277, possible positions: 104
min: 278, possible positions: 122
min: 279, possible positions: 136
min: 280, possible positions: 134
min: 281, possible positions: 141
min: 282, possible positions: 141
min: 283, possible positions: 151
min: 284, possible positions: 148
min: 285, possible positions: 157
min: 286, possible positions: 157
min: 287, possible positions: 147
min: 288, possible positions: 160
min: 289, possible positions: 152
min: 290, possible positions: 157
min: 291, possible positions: 152
min: 292, possible positions: 157
min: 293, possible positions: 171
min: 294, possible positions: 173
min: 295, possible positions: 182
min: 296, possible positions: 176
min: 297, possible positions: 194
min: 298, possible positions: 194
min: 299, possible positions: 203
min: 300, possible positions: 174
min: 301, possible positions: 184
min: 302, possible positions: 192
min: 303, possible positions: 205
min: 304, possible positions: 214
min: 305, possible positions: 215
min: 306, possible positions: 232
min: 307, possible positions: 257
min: 308, possible positions: 251
min: 309, possible positions: 255
min: 310, possible positions: 270
min: 311, possible positions: 281
min: 312, possible positions: 283
min: 313, possible positions: 288
min: 314, possible positions: 293
min: 315, possible positions: 273
min: 316, possible positions: 292
min: 317, possible positions: 296
min: 318, possible positions: 305
min: 319, possible positions: 322
min: 320, possible positions: 297
min: 321, possible positions: 300
min: 322, possible positions: 298
min: 323, possible positions: 294
min: 324, possible positions: 314
min: 325, possible positions: 336
min: 326, possible positions: 347
min: 327, possible positions: 327
min: 328, possible positions: 345
min: 329, possible positions: 346
min: 330, possible positions: 352
min: 331, possible positions: 347
min: 332, possible positions: 337
min: 333, possible positions: 357
min: 334, possible positions: 371
min: 335, possible positions: 398
min: 336, possible positions: 397
min: 337, possible positions: 377
min: 338, possible positions: 393
min: 339, possible positions: 406
min: 340, possible positions: 404
min: 341, possible positions: 420
min: 342, possible positions: 418
min: 343, possible positions: 424
min: 344, possible positions: 444
min: 345, possible positions: 447
min: 346, possible positions: 475
min: 347, possible positions: 445
min: 348, possible positions: 461
min: 349, possible positions: 471
min: 350, possible positions: 370
min: 351, possible positions: 427
min: 352, possible positions: 463
min: 353, possible positions: 462
min: 354, possible positions: 478
min: 355, possible positions: 463
min: 356, possible positions: 480
min: 357, possible positions: 467
min: 358, possible positions: 454
min: 359, possible positions: 487
min: 360, possible positions: 490
min: 361, possible positions: 509
min: 362, possible positions: 514
min: 363, possible positions: 515
min: 364, possible positions: 540
min: 365, possible positions: 544
min: 366, possible positions: 533
min: 367, possible positions: 537
min: 368, possible positions: 545
min: 369, possible positions: 557
min: 370, possible positions: 561
min: 371, possible positions: 561
min: 372, possible positions: 555
min: 373, possible positions: 525
min: 374, possible positions: 528
min: 375, possible positions: 544
min: 376, possible positions: 541
min: 377, possible positions: 558
min: 378, possible positions: 584
min: 379, possible positions: 573
min: 380, possible positions: 603
min: 381, possible positions: 601
min: 382, possible positions: 637
min: 383, possible positions: 643
min: 384, possible positions: 616
min: 385, possible positions: 583
min: 386, possible positions: 617
min: 387, possible positions: 613
min: 388, possible positions: 621
min: 389, possible positions: 627
min: 390, possible positions: 641
min: 391, possible positions: 642
min: 392, possible positions: 646
min: 393, possible positions: 655
min: 394, possible positions: 656
min: 395, possible positions: 683
min: 396, possible positions: 671
min: 397, possible positions: 662
min: 398, possible positions: 694
min: 399, possible positions: 668
min: 400, possible positions: 650
min: 401, possible positions: 687
min: 402, possible positions: 715
min: 403, possible positions: 709
min: 404, possible positions: 728
min: 405, possible positions: 776
min: 406, possible positions: 747
min: 407, possible positions: 734
min: 408, possible positions: 770
min: 409, possible positions: 741
min: 410, possible positions: 756
min: 411, possible positions: 762
min: 412, possible positions: 771
min: 413, possible positions: 775
min: 414, possible positions: 777
min: 415, possible positions: 771
min: 416, possible positions: 765
min: 417, possible positions: 764
min: 418, possible positions: 800
min: 419, possible positions: 802
min: 420, possible positions: 721
min: 421, possible positions: 731
min: 422, possible positions: 788
min: 423, possible positions: 800
min: 424, possible positions: 830
min: 425, possible positions: 826
min: 426, possible positions: 817
min: 427, possible positions: 849
min: 428, possible positions: 822
min: 429, possible positions: 814
min: 430, possible positions: 826
min: 431, possible positions: 835
min: 432, possible positions: 864
min: 433, possible positions: 885
min: 434, possible positions: 927
min: 435, possible positions: 922
min: 436, possible positions: 915
min: 437, possible positions: 864
min: 438, possible positions: 907
min: 439, possible positions: 939
min: 440, possible positions: 938
min: 441, possible positions: 949
min: 442, possible positions: 915
min: 443, possible positions: 936
min: 444, possible positions: 947
min: 445, possible positions: 998
min: 446, possible positions: 984
min: 447, possible positions: 970
min: 448, possible positions: 948
min: 449, possible positions: 946
min: 450, possible positions: 907
min: 451, possible positions: 950
min: 452, possible positions: 977
min: 453, possible positions: 996
min: 454, possible positions: 1003
min: 455, possible positions: 921
min: 456, possible positions: 958
min: 457, possible positions: 993
min: 458, possible positions: 989
min: 459, possible positions: 1002
min: 460, possible positions: 1036
min: 461, possible positions: 1045
min: 462, possible positions: 1067
min: 463, possible positions: 1030
min: 464, possible positions: 1056
min: 465, possible positions: 1063
min: 466, possible positions: 1070
min: 467, possible positions: 1093
min: 468, possible positions: 1081
min: 469, possible positions: 1081
min: 470, possible positions: 1063
min: 471, possible positions: 1089
min: 472, possible positions: 1064
min: 473, possible positions: 1080
min: 474, possible positions: 1073
min: 475, possible positions: 1084
min: 476, possible positions: 1067
fine! (476, (0, 0)) → (477, end)
All Messages (41)
-/

#eval 0
#exit
#eval do  let test? := true;
          let ini := (0,0); let fin := if test? then (3,5) else (34,99)
          let (mz, min0) := if test? then (test, 1) else (← maze, 2)
          let mfin := 41 --fromTo mz ini fin min0 240
          let first := nextFree mz fin mfin
          let mut newt := 0
          let mut sec := 0
          while newt == 0 do
            newt := fromTo mz ini fin (first + sec) 30
            sec := sec + 1

#eval 0
#eval return nextFree (← maze) (0,0) 70000000

#eval nextFree test (3,5) 18

#exit
#eval do  let bd := 17; let test? := true
          let inPos := (0,0)
          let (mz, fin, min0) := if test? then (test, (3,5), 1) else (← maze, (34,99), 2)
--          let mz := ← maze; let fin := (34,99); let min0 := 2
--          let (mz, fin, min0) := (test, (3,5), 1)
--          let mz := test; let fin := (3,5); let min0 := 1
          let pa := maskInner' mz
--          draw mz
          let _ := @lexOrd
          let mut q := Std.RBSet.single (cmp := compare) (min0, inPos)
          let mut mi := min0
          while ! q.isEmpty && mi ≤ bd do
            dbg_trace f!"min: {mi}, possible positions: {q.toList.length}"
            mi := mi + 1
            for qi@(_, pos) in q do
              if pos == fin then dbg_trace f!"fine! {qi} → {(qi.1 + 1, "end")}"; q := q.filter (fun _ => false); break
              let cands := [S, U, D, L, R].filter (fun d => ! pa.blizAt? mi (pos + d))
              let nPos := (cands.map (pos + ·)).eraseDups
              for np in nPos do
                q := q.insert (mi, np)
              q := q.erase (compare qi)

#eval 0
#exit
#eval do  let inPos := (0,0)
--          let mz := ← maze; let fin := (34,99); let min0 := 2
          let mz := test; let fin := (3,5); let min0 := 1
          let pa := maskInner' mz
          draw mz
          let _ := @lexOrd
--          let inPos := (0,0)
--          let min0 := 0
          let mut q := Std.RBSet.single (cmp := compare) (min0, inPos)
          for i in [0:25] do
            for qi@(min, pos) in q do
              if pos == fin then dbg_trace f!"fine! {qi}"; q := q.filter (fun _ => false); break
              let cands := [S, U, D, L, R].filter (fun d => ! pa.blizAt? (min + 1) (pos + d))
              --dbg_trace cands
              let nPos := (cands.map (pos + ·)).eraseDups
              --dbg_trace nPos
              for np in nPos do
                q := q.insert (min + 1, np)
              q := q.erase (compare qi)
--            q := q.filter (Prod.fst · == i)
            dbg_trace q.toList.length


#eval 0

#exit
def linatToString (S : String) (row : List Nat) (c : Char := '@') : String :=
⟨S.toList.replaceAt (fun _ => c) row⟩

#eval linatToString "..........." [2,5,200] 't'

def shiftZ (siz : Nat) (sh : Int) (N : List Nat) : List Nat :=
N.map <| fun n => (nonNegMod (Int.ofNat n + sh - 1) (siz - 1)) + 1

example : ([-2, -1, 0, 1, 2].map <| fun sh => shiftZ 4 sh [1,3,5]) =
  [[2, 1, 3], [3, 2, 1], [1, 3, 2], [2, 1, 3], [3, 2, 1]] := by rfl

-- def shiftR (siz : Nat) (N : List Nat) : List Nat :=
-- N.map <| fun n => (n % (siz - 1)) + 1

-- def shiftL (siz : Nat) (N : List Nat) : List Nat :=
-- N.map <| fun n => ((n + siz - 3) % (siz - 1) + 1)

def drawLines1 (lth : Nat) (dat : List (List Nat)) : List String :=
let baseRow := String.push ⟨'#' :: List.replicate lth '.'⟩ '#'
dat.map <| linatToString baseRow

def drawLines (lth : Nat) (dat : List (List Nat)) : List String :=
let baseRow : String := ⟨List.replicate lth '.'⟩
["#." ++ ⟨List.replicate lth '#'⟩] ++
(((dat.drop 1).dropLast).map <| fun x => ("#" ++ linatToString baseRow x).push '#') ++
[⟨List.replicate lth '#'⟩ ++ ".#"]

def astest := [ "#.#####", "#..v..#", "#>....#", "#...^.#", "#..v..#", "#..<..#", "#####.#" ]

#eval [[0], [0], [0,0], [], [0,0,3], [], []].transpose
#eval draw (drawLines 5 [[0], [0], [0,0], [], [0,0,0,0,0,3,0], [], []].transpose)
#eval draw (drawLines 5 [[0], [0], [0,0], [], [], [3], []])

#eval ([[], [], [], [0,1]] : (List (List Nat))).transpose

/--  Converts data in the form of the output of `readInput` back into `draw`able format.-/
def redraw (dat : List (List (List Nat))) : IO Unit := do
  let part := dat.map <| drawLines (dat[1]!.length - 2)
  let mut n := 0
  for i in part do
    if n ≤ 1 then draw i else draw i.transposeString; n := n + 1

-- TODO: make the redrawing print the correct symbol and merge the outputs.
-- TODO: produce the recursion to find the path.

#eval do
  let tot := astest
  draw tot
  let parsed := readInput tot
--  IO.println parsed
--  let predraw := [parsed[0]!] ++ [parsed[1]!] ++ [parsed[2]!.transpose] ++ [parsed[3]!.transpose]
--  IO.println predraw[2]!
--  let part := predraw.map <| drawLines (tot[1].length - 2)
  let part := parsed.map <| drawLines (tot[1].length - 2)
  let f : Nat → Char | 0 => '<' | 1 => '>' | 2 => '^' | 3 => 'v' | _ => ' '
  let mut n := 0
  for i in part do
    if n ≤ 1 then draw i (f n) else draw i.transposeString (f n); n := n + 1


def drawLines (dat : List (List (List Nat))) : IO Unit := do
  let baseRow := '#' :: List.replicate (dat[0]!.length - 2) '.' ++ ['#']



--def readRows (L : List String) : (List Nat, List Nat) :=


example : shiftZ 4  1 [1,2,3] = [2, 3, 1] := by rfl
example : shiftZ 10 (-1) [1,2,3,4,5,6,7,8,9] = [9, 1, 2, 3, 4, 5, 6, 7, 8] := by rfl

def addOne (L : List (List (List Nat))) : List (List (List Nat)) :=
  [L[0]!.map <| shiftZ L[0]!.length (-1),
   L[1]!.map <| shiftZ L[1]!.length 1,
   L[2]!.map <| shiftZ L[2]!.length (-1),
   L[3]!.map <| shiftZ L[3]!.length 1]

#eval do
  let finp := (readInput mtest)
  IO.println f!"{finp}\n{addOne finp}"
--  IO.println f!"{addOne finp}"



#eval do
  let finp := (readInput (← maze))
  IO.println f!"{finp}[0]!.zip (addOne finp)"
  IO.println f!"{addOne finp}"

--l.toList.map <| fun c => if c == '<' then

def parseRow (i : Nat) (mi : String) : List (mo × (Int × Int)) :=
let mip :=
  Id.run do
  let mut row := []
  for j in [0:mi.length] do
    row := row ++ match mi.get! ⟨j⟩ with
      | '>' => [(R, (i, j))]
      | '<' => [(L, (i, j))]
      | '^' => [(U, (i, j))]
      | 'v' => [(D, (i, j))]
      | '#' => [(S, (i, j))]
      | '.' => []
      | _   => unreachable!
  return row
mip

def parseInp (L : List String) : List (List (mo × (Int × Int))) :=
L.map <| fun c => parseRow (L.pos c) c

#eval do
  return parseInp (← maze)

#eval do
  let pi := parseInp (← maze)
  return draw (arrow pi)

def mint : IO (List (List (mo × (Int × Int)))) := return parseInp (← maze)
#eval mint

def mv : mo → Int × Int
  | U => (-1,  0)
  | D => ( 1,  0)
  | L => ( 0, -1)
  | R => ( 0,  1)
  | S => ( 0,  0)

def addOne1 (bds : Nat × Nat) (p : mo × (Int × Int)) : mo × (Int × Int) :=
let (d, pos) := p
if d == S then p else
let (r, c) := bds
let cand := mv d + pos
(d, if cand.1 == 0   then (r-2,    cand.2) else
    if cand.1 == r-1 then (1,      cand.2) else
    if cand.2 == 0   then (cand.1,    c-1) else
    if cand.2 == c-0 then (cand.1,      1) else
  cand)

#eval return ((← maze).length, (← maze)[0]!.length)

def add (bds : Nat × Nat) (p : mo × (Int × Int)) : Nat → mo × (Int × Int)
  | 0     => p
  | n + 1 => add bds (addOne bds p) n

instance : HAdd (mo × (Int × Int)) Nat (mo × (Int × Int)) where
  hAdd := add (37, 102)


#eval do
  let mz := parseInp mtest
  dbg_trace mz
  dbg_trace ""
  dbg_trace mz.map <| List.map <| addOne (mz.length,mz[0].length)
  draw mtest
  draw <| arrow <| mz.map <| List.map <| addOne (mz.length,mz[0].length)


#eval return draw <| ← maze
#eval do
  let mz := ← mint
  return draw (arrow (mz.map (fun r : List _ => r.map (· + 2))))

#exit
def mint : IO (List (List (mo × (Int × Int)))) := do
  let mz := ← maze
  return List.join <| mz.map (fun l : String =>
      (List.iota l.length).map (fun n =>
          let c := (l.get! ⟨n⟩)
          let lpos := mz.pos l
          match c with
            | '>' => [(R, (lpos, l.length - n))]
            | '<' => [(L, (lpos, l.length - n))]
            | '^' => [(U, (lpos, l.length - n))]
            | 'v' => [(D, (lpos, l.length - n))]
            | _   => [])
    )

#eval return  (← mint)
#exit
def mint : IO (List (List (mo × (Int × Int)))) := do
  let mz := ← maze
  return (mz.map (fun l : String => l.toList.map
    (fun c => if c == '>' then [(S, (Int.ofNat 0, Int.ofNat 0))]
    else if c =='<' then [(U, (Int.ofNat 0,Int.ofNat 0))]
    else [(S,(0,0))])
     )).join

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##

end Day24
