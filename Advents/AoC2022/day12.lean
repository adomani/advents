import Advents.Utils
/-
I have not been able to get Lean to check that the given path is the shortest.
I simply verified that there are paths with the given lengths.  :-(
-/

set_option profiler true

namespace Day12

def input : System.FilePath := ("Advents"/"AoC2022"/"day12" : System.FilePath).withExtension "input"

def drawPath (linp : List (List Char)) (length? : Bool) (pth : List (Int × Int)) : (List String) :=
Id.run do
  let mut rows : List String := []
  let il := linp[0]!.length
  for i in [0:linp.length] do
    let mut row : List Char := []
    for j in [0:il] do
      let ind := pth.findIdx (· = (Int.ofNat i, Int.ofNat j))
      row := row ++
        if (Int.ofNat i, Int.ofNat j) ∈ pth
        then
          if length? then [Char.ofNat (48 + (ind % 10))] else [' ']
        else
          [linp[i]![j]!]
    rows := rows ++ [(row.foldl String.push "") ++ " " ++ toString i]
  return rows

/--  The lowercase alphabet, preceded by `S` and followed by `E`:
```
#eval alph
--['S', 'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w',
-- 'x', 'y', 'z', 'E']

```
-/
def alph := [Char.ofNat 83] ++ (List.range' 1 26).map
  (fun x => Char.ofNat (x + 96)) ++ [Char.ofNat 69]

/-- `printRowNos H` prints the list of strings `H` padded on the left and right with
the row numbers.  The padding assumes that `H` has up to `99` rows. -/
def printRowNos (H : List String) : IO Unit :=
let rN := (List.range' 1 10).map
  (fun l => String.push "0" (Nat.toDigits 10 (l-1))[0]!) ++
    (List.range' 1 (H.length - 10)).map
      (fun l => (Nat.toDigits 10 (l + 9)).foldl String.push "")
IO.println f!"{(H.zipWith (fun h n => n ++ " " ++ h ++ " " ++ n) rN)}"

/--  `clearEx H k` prints the list of characters `H`, except that it replaces everything that is not in
`k` with a `·`. -/
def clearEx (H : List (List Char)) (k : List Char) : IO Unit :=
let rep (x : Char) : Char := if x ∈ k then x else '·'
printRowNos ((H.map (fun l => l.map rep)).map (List.foldl String.push ""))

/--  The sign function on the integers. -/
def sign (z : Int) : Int := if z < 0 then (-1) else min 1 z

/--  The sign function applied to each one of the two coordinates of a pair of integers. -/
def sn (z : Int × Int) : Int × Int := (sign z.1, sign z.2)

instance : Add (Int × Int) where
  add := fun x y => (x.1 + y.1, x.2 + y.2)

instance : Sub (Int × Int) where
  sub := fun x y => (x.1 - y.1, x.2 - y.2)

/--  The Type consisting of the 4 possible directions:
* `U` -- up;
* `D` -- down;
* `L` -- left;
* `R` -- right.
-/
inductive dirs | U | L | R | D deriving BEq, Inhabited

open dirs

def mv : dirs → Int × Int
  | U => ( 0,  1)
  | D => ( 0, -1)
  | L => (-1,  0)
  | R => ( 1,  0)

def toDir : Int × Int → dirs
  | ( 0,  1) => U
  | ( 0, -1) => D
  | (-1,  0) => L
  | ( 1,  0) => R
  | _        => unreachable!

/--  The natural number encoding the character appearing in position `p` of the list `linp`. -/
def toLet (linp : List (List Char)) (p : Int × Int) : Nat :=
linp[(p.1.natAbs)]![(p.2.natAbs)]!.toNat

/-- `mv? linp p x` is `true` if from `p` you can move in the direction `x` for the background `linp`.  -/
def mv? (linp : List (List Char)) (p : Int × Int) (x : dirs) : Bool :=
toLet linp (p + mv x) ≤ toLet linp p + 1

/-- `MV? linp p x` is similar to `mv?` but stricter: it only allows you to move "without backtracking.  -/
def MV? (linp : List (List Char)) (p : Int × Int) (x : dirs) : Bool :=
mv? linp p x && toLet linp p ≤ toLet linp (p + mv x)

partial def findPath (linp : List (List Char)) : (Int × Int) → (Int × Int) → List (Int × Int)
  | s, t   => let dir := sn (t - s)
    match dir with
      | ( 0,  0) => [s]
      | ( 1,  0) => if MV? linp s R then [s] ++ findPath linp (s + mv R) t else []
      | (-1,  0) => if MV? linp s L then [s] ++ findPath linp (s + mv L) t else []
      | ( 0,  1) => if MV? linp s U then [s] ++ findPath linp (s + mv U) t else []
      | ( 0, -1) => if MV? linp s D then [s] ++ findPath linp (s + mv D) t else []
      | ( a,  b) =>
        if MV? linp s (toDir (a, 0)) then [s] ++ findPath linp (s + (a, 0)) t else
        if MV? linp s (toDir (0, b)) then [s] ++ findPath linp (s + (0, b)) t else []

def totPath (linp : List (List Char)) : List (Int × Int) → List (Int × Int)
  | []       => []
  | [a]      => [a]
  | m::n::ms => findPath linp m n ++ totPath linp (n::ms)

def obviousLength (linp : List (List Char)) (stops : List (Int × Int)) : IO Nat :=
do
  let pt := (totPath linp stops).eraseDups
  let mut bls : List Bool := []
  for i in [0:pt.length-1] do
    bls := bls ++ [mv? linp pt[i]! (toDir (pt[i+1]!-pt[i]!))]
  if false ∈ bls then return 0 else
    let graph := drawPath linp false pt
    for l in graph do
      IO.println f!"{l}"
  return pt.length + 1

def commonStoppingPts : List (Int × Int) :=
[ (26, 17), (24, 20), (15, 30), ( 1, 43), (20, 60), -- up to here from above
  (33, 36), (16, 32), ( 7, 47), (20, 57), (31, 48), (31, 47), -- decrease!
  (31, 42), (17, 35), (10, 47), (18, 55), (28, 39), (18, 38), -- `x`
  (13, 45), (19, 52), (25, 42), (21, 44), (20, 44) ]

def part1Shortest : List (Int × Int) := [(20, 1)] ++ commonStoppingPts

def part2Shortest : List (Int × Int) := [(26, 1)] ++ commonStoppingPts

/-  The consecutive level sets. -/
#eval do
  let inp := (← IO.FS.lines input).toList
  for x in [0:27] do
    IO.println s!"Level sets '{alph[x]!}' and '{alph[x+1]!}':\n"
    clearEx (inp.map String.toList) [alph[x]!, alph[x+1]!]
    IO.println "\n\n"

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  match n with
    | 1 => obviousLength (inp.map String.toList) part1Shortest
    | 2 => obviousLength (inp.map String.toList) part2Shortest
    | _ => panic "There were only two parts!"

#eval part 1 -- 383
/-
abaaaaacaaaacccccccccaaaaaaccccccccccccccccccccccccccccccccccaaaaaa 0
abaaaaacaaaaccccaaaaaaaaaaccccccc             cccccccccccccccaaaaaa 1
abaaacccaaaaccccaaaaaaaaaaacccaac cccccccccaa ccccccccccccccccaaaaa 2
abaaaacccaacccccaaaaaaaaaaaaaaaaa cccccccccca ccccccccccccccccccaaa 3
abacaacccccccccccaaaaaaaaaaaaaaaa cccccccccaa   ccccccccccccccccaaa 4
abcccacccccccccccaaaaaaaccaaaaaaa cccccccccclll   ccacccccccccccaac 5
abccccccccccccccccaaaaaccccccc    cccccccclllllll  cccccccccccccccc 6
abaaacccccccccccccaaaaaccccccc ccccccccaa       ll  cccccccaacccccc 7
abaaacccccccccccacccaaaccccccc cccccccca  klppp  ll  ddaaacaacccccc 8
abaaacccaaacccccaacaaacccccccc cccccccc  kkppppp  ll  dddaaaacccccc 9
abaacccaaaacccccaaaaaccccccccc ccccccc  kk      p  mm   dddaaaacccc 10
abaaaccaaaaccccccaaaaaacaaaccc cccccc  kk  puuu  p  mmm   ddaaacccc 11
abaaacccaaaccccaaaaaaaacaaaacc cccc   kk  puuuuu  q  mmmm   ddacccc 12
abcccccccccccccaaaaaaaacaaaacc cc   kkk  pp    uu qq    mmm  ddcccc 13
abccccccccccccccccaaccccaaaccc j  jk    oo  ux  u  qqqq   mm decccc 14
abacaaccccccccccccaa           j jj  oooo  uxxx  v    qqq mm eecccc 15
abaaaacccccccacccacc cccccccccjj jo ot    uuxxxy vvvv   q mm eecccc 16
abaaaaacccccaaacaaac cccccccccjj oo ot uuuuuxxyy     vv q nn eecccc 17
abaaaaaccaaaaaaaaaac ccccccaccjj oo tt txxxxxxyyyyyy vv q nn eecccc 18
abaaaccccaaaaaaaaaac cccccaaccjj oo tt xxxxxxxyyyyyy vq q nn eecccc 19
S caaccccaaaaaaaaaac ccaaaaacajj nn tt xxxxE zzyyyyv vr q nn eccccc 20
a cccccccaaaaaaaaaaa ccaaaaaaaaj  n  t  xx   yyyyvv  r  n ne eccccc 21
a cccccccaaaaaaaaaaa ccccaaaaccjj nn  t tt xyyyyywv r  nn ee cccccc 22
a cccccccccaaaaaacca cccaaaaaccci  nn   tx yyyyyyyw r nn  e  cccccc 23
a ccccccccccccaaa    cccaacaaaccci  nn  tx yywwyyyw r nn ff ccccccc 24
a ccccccccccccaaa ccccccaccaaacccii nn  tw          r rn ff ccccccc 25
a                 cccccccccccccccii nn  twwwwsswwwwwr rn ff ccccccc 26
abaaaccaaccccccccccccccccccccccccci nn  tswwwssswwwwr ro ff acccccc 27
abaaccaaaaaacccccccccccccccccaaacci nn                oo ff acccccc 28
abaccccaaaaacccccccaaacccccccaaaaci nn ssssssmmssssrrroo f  acccccc 29
abaacaaaaaaacccccccaaaaccccccaaaaci  n   ssmmmmmoosrooo  f aaaacccc 30
abaaaaaaaaaaaccccccaaaaccccccaaaccii mmm                ff aaaacccc 31
abcaaaaaaaaaaccccccaaaacccccccccccci hmmmmmmmhggoooooooff  aaaccccc 32
abcccccaaacaccccccccaaccccccccccccch                      aaacccccc 33
abaccccaacccccccccccaaaccccccccccccchhhhhhhhhhgggggggggggcaaacccccc 34
abaaaccccaccccccccccaaaacccaacccccccchhhhhhhaaaaaggggggcccccccccccc 35
abaaaccccaaacaaaccccaaaacaaaacccccccccccccccaaaacccccccccccccccaaac 36
abaacccccaaaaaaaccccaaaaaaaaacccccccccccccccaaacccccccccccccccccaaa 37
abaaaccccaaaaaaccccaaaaaaaaccccccccccccccccccaacccccccccccccccccaaa 38
abccccccaaaaaaaaaaaaaaaaaaacccccccccccccccccaaccccccccccccccccaaaaa 39
abcccccaaaaaaaaaaaaaaaaaaaaacccccccccccccccccccccccccccccccccaaaaaa 40
-/
#eval part 2 -- 377
/-
abaaaaacaaaacccccccccaaaaaaccccccccccccccccccccccccccccccccccaaaaaa 0
abaaaaacaaaaccccaaaaaaaaaaccccccc             cccccccccccccccaaaaaa 1
abaaacccaaaaccccaaaaaaaaaaacccaac cccccccccaa ccccccccccccccccaaaaa 2
abaaaacccaacccccaaaaaaaaaaaaaaaaa cccccccccca ccccccccccccccccccaaa 3
abacaacccccccccccaaaaaaaaaaaaaaaa cccccccccaa   ccccccccccccccccaaa 4
abcccacccccccccccaaaaaaaccaaaaaaa cccccccccclll   ccacccccccccccaac 5
abccccccccccccccccaaaaaccccccc    cccccccclllllll  cccccccccccccccc 6
abaaacccccccccccccaaaaaccccccc ccccccccaa       ll  cccccccaacccccc 7
abaaacccccccccccacccaaaccccccc cccccccca  klppp  ll  ddaaacaacccccc 8
abaaacccaaacccccaacaaacccccccc cccccccc  kkppppp  ll  dddaaaacccccc 9
abaacccaaaacccccaaaaaccccccccc ccccccc  kk      p  mm   dddaaaacccc 10
abaaaccaaaaccccccaaaaaacaaaccc cccccc  kk  puuu  p  mmm   ddaaacccc 11
abaaacccaaaccccaaaaaaaacaaaacc cccc   kk  puuuuu  q  mmmm   ddacccc 12
abcccccccccccccaaaaaaaacaaaacc cc   kkk  pp    uu qq    mmm  ddcccc 13
abccccccccccccccccaaccccaaaccc j  jk    oo  ux  u  qqqq   mm decccc 14
abacaaccccccccccccaa           j jj  oooo  uxxx  v    qqq mm eecccc 15
abaaaacccccccacccacc cccccccccjj jo ot    uuxxxy vvvv   q mm eecccc 16
abaaaaacccccaaacaaac cccccccccjj oo ot uuuuuxxyy     vv q nn eecccc 17
abaaaaaccaaaaaaaaaac ccccccaccjj oo tt txxxxxxyyyyyy vv q nn eecccc 18
abaaaccccaaaaaaaaaac cccccaaccjj oo tt xxxxxxxyyyyyy vq q nn eecccc 19
Sbcaaccccaaaaaaaaaac ccaaaaacajj nn tt xxxxE zzyyyyv vr q nn eccccc 20
abcccccccaaaaaaaaaaa ccaaaaaaaaj  n  t  xx   yyyyvv  r  n ne eccccc 21
abcccccccaaaaaaaaaaa ccccaaaaccjj nn  t tt xyyyyywv r  nn ee cccccc 22
abcccccccccaaaaaacca cccaaaaaccci  nn   tx yyyyyyyw r nn  e  cccccc 23
abccccccccccccaaa    cccaacaaaccci  nn  tx yywwyyyw r nn ff ccccccc 24
abccccccccccccaaa ccccccaccaaacccii nn  tw          r rn ff ccccccc 25
a                 cccccccccccccccii nn  twwwwsswwwwwr rn ff ccccccc 26
abaaaccaaccccccccccccccccccccccccci nn  tswwwssswwwwr ro ff acccccc 27
abaaccaaaaaacccccccccccccccccaaacci nn                oo ff acccccc 28
abaccccaaaaacccccccaaacccccccaaaaci nn ssssssmmssssrrroo f  acccccc 29
abaacaaaaaaacccccccaaaaccccccaaaaci  n   ssmmmmmoosrooo  f aaaacccc 30
abaaaaaaaaaaaccccccaaaaccccccaaaccii mmm                ff aaaacccc 31
abcaaaaaaaaaaccccccaaaacccccccccccci hmmmmmmmhggoooooooff  aaaccccc 32
abcccccaaacaccccccccaaccccccccccccch                      aaacccccc 33
abaccccaacccccccccccaaaccccccccccccchhhhhhhhhhgggggggggggcaaacccccc 34
abaaaccccaccccccccccaaaacccaacccccccchhhhhhhaaaaaggggggcccccccccccc 35
abaaaccccaaacaaaccccaaaacaaaacccccccccccccccaaaacccccccccccccccaaac 36
abaacccccaaaaaaaccccaaaaaaaaacccccccccccccccaaacccccccccccccccccaaa 37
abaaaccccaaaaaaccccaaaaaaaaccccccccccccccccccaacccccccccccccccccaaa 38
abccccccaaaaaaaaaaaaaaaaaaacccccccccccccccccaaccccccccccccccccaaaaa 39
abcccccaaaaaaaaaaaaaaaaaaaaacccccccccccccccccccccccccccccccccaaaaaa 40
-/

end Day12
