set_option profiler true

namespace Day18

def input   : System.FilePath := "/home/damiano/Advent_of_Code_2022/AoC/ind18"
def clinput : System.FilePath := "/home/damiano/Advent_of_Code_2022/AoC/day18clinp"

def V : Type := Int × Int × Int deriving ToString, Inhabited, BEq, DecidableEq

def toV : List Int → V
  | x::y::z::_ => (x,y,z)
  | _    => (-1000,0,0)

def cubes : IO (Array V) :=
return (← IO.FS.lines input).map (fun x => toV ((String.splitOn x ",").map String.toInt!))

def outCubes : IO (Array V) :=
return (← IO.FS.lines clinput).map (fun x => toV ((String.splitOn x ",").map String.toInt!))

def dist (c d : V) : Nat := (c.1 - d.1).natAbs + (c.2.1 - d.2.1).natAbs + (c.2.2 - d.2.2).natAbs

def adj? (c d : V) : Bool := dist c d == 1

def part1 : IO Nat :=
do
  let inp := (← cubes)
  let mut co := 0
  for i in [0:inp.size] do
    let vi := inp.get! i
    for j in [i+1:inp.size] do
      let vj := inp.get! j
      co := co + if adj? vi vj then 1 else 0
  return 6 * inp.size - 2 * co

-- #eval part1 --  4400

#eval do
  let inp := (← cubes)
  return (inp.map (fun c : V => max (max c.1 c.2.1) c.2.2)).toList.maximum?

def draw (l : Array (Int × Int)) (c : Char := '#') : IO Unit :=
do
  IO.println (⟨((List.iota 22).reverse).map (fun l => (Nat.toDigits 10 ((l - 1) % 10))[0]! )⟩ : String)
  for y in [0:22] do
    let sly := l.filter (Prod.snd · == Int.ofNat y)
    let row : String :=  ⟨(List.iota 22).reverse.map (fun i => if (Int.ofNat (i - 1), Int.ofNat y) ∈ sly.toList then c else '·') ++ [' '] ++ Nat.toDigits 10 y⟩
    IO.println f!"{row}"

def printSlice (xc : Int) (s : Array V) (c : Char := '#') : IO Unit :=
let xslice := s.filter (Prod.fst · == xc)
draw (xslice.map Prod.snd) c

def drawMany (CL : Array (Char × Array ((Int × Int)))) : IO Unit :=
do
  IO.println (⟨((List.iota 22).reverse).map (fun l => (Nat.toDigits 10 ((l - 1) % 10))[0]! )⟩ : String)
  for y in [0:22] do
    let mut row := List.replicate 22 '·'
    for cl in CL do
      let (c, ls) := cl
      let sly := ls.filter (Prod.snd · == Int.ofNat y)
      row := (List.iota 22).reverse.map (fun i =>
        if (row[i-1]! == '·') && (Int.ofNat (i - 1), Int.ofNat y) ∈ sly.toList
        then c
        else row[i-1]!)
    row := row ++ [' '] ++ Nat.toDigits 10 y
    IO.println f!"{(⟨row⟩ : String)}"

def printManyAux (xc : Int) (s : Array (Char × Array V)) : IO Unit :=
let xslice := s.map (fun x => (Prod.fst x, x.2.filter (Prod.fst · == xc)))
drawMany (xslice.map (fun x => (Prod.fst x, x.2.map Prod.snd)))

def printMany (s : Array (Char × Array V)) : IO Unit :=
do for i in [0:22] do
  IO.println f!"x-coord = {i} ↓"
  printManyAux (Int.ofNat i) s

def printSliceInput (xc : Int) : IO Unit :=
do
  let inp := (← cubes)
  printSlice xc inp

instance : Add V where
  add := fun x y => (x.1 + y.1, x.2.1 + y.2.1, x.2.2 + y.2.2)

def growOne (S T : Array V) : Array V :=
Id.run do
  let mut fin : Array V := #[]
  for s in S do
    for dir in ([(0,0,1), (0,0,-1), (0,1,0), (0,-1,0), (1,0,0), (-1,0,0)] : List V) do
      if ((S ++ T).find? (· == s + dir)).isSome then continue else fin := fin.push (s + dir)
  return S ++ fin

def grow (S T : Array V) : Nat → Array V
  | 0     => S
  | n + 1 => grow (growOne S T) T n

#eval do
  let r := 81
  let inp := (← cubes)
  let sph := Id.run do
             let mut tmp := (#[] : Array V)
             for i in [0:22] do
               for j in [0:22] do
                 for k in [0:22] do
                   if (Int.ofNat i - 10)^2 + (Int.ofNat j - 10)^2 + (Int.ofNat k - 10)^2 ≤ r then
                     tmp := tmp.push (Int.ofNat i, Int.ofNat j, Int.ofNat k) else continue
             return tmp
  printMany #[('#', inp), ('1',sph)]

instance : HMul Nat V V where hMul | n, v => (n * v.1, n * v.2.1, n * v.2.2)

def scanOne (S : Array V) (s d : V) : Array V :=
Id.run do
  let mut row := #[]
  for x in [0:22] do
    let sx := s + x * d
    if (S.find? (. == sx)).isSome then break
    else row := row.push sx
  return row

def scanLine (S : Array V) (s d1 d2 : V) : Array V :=
Id.run do
  let mut row := #[]
  for x in [0:22] do
    row := row ++ scanOne S (s + x * d2) d1
  return row

def scanPlane (S : Array V) (s d1 d2 d3 : V) : Array V :=
Id.run do
  let mut row := #[]
  for x in [0:22] do
    row := row ++ scanLine S (s + x * d3) d1 d2
  return row

def expOne (S : Array V) (excl : Array V) : Array V :=
Id.run do
  let mut new := #[]
  for x in [0:22] do
    for y in [0:22] do
      for z in [0:22] do
        let pt : V := (Int.ofNat x, Int.ofNat y, Int.ofNat z)
        if (excl.find? (· == pt)).isNone && (S.find? (· == pt)).isNone &&
         (([(0,0,1), (0,0,-1), (0,1,0), (0,-1,0), (1,0,0), (-1,0,0)] : List V).map
         (fun d => (S.find? (· == pt + d)).isSome)).or then new := new.push pt else continue
  return new

def part2 : IO Nat :=
do
  let out := ← outCubes
  let inCubes :=
    Id.run do
      let mut new := #[]
      for x in [0:22] do
        for y in [0:22] do
          for z in [0:22] do
            let pt : V := (Int.ofNat x, Int.ofNat y, Int.ofNat z)
            if (out.find? (· == pt)).isNone then new := new.push pt else continue
      return new
  let inc := inCubes.size
  let mut co := 0
  for i in [0:inc] do
    let vi := inCubes.get! i
    for j in [i+1:inc] do
      let vj := inCubes.get! j
      co := co + if adj? vi vj then 1 else 0
  return 6 * inc - 2 * co

-- #eval part2  -- 2522

#exit
-- how I found the data for `day18clinp`
#eval do
  let inp := (← cubes)
  let one := scanPlane inp (0,0,0) (0,1,0) (0,0,1) (1,0,0)
  let two := scanPlane (inp ++ one) (0,21,21) (0,-1,0) (0,0,-1) (1,0,0)
  let three := expOne (one ++ two) inp
  let four := expOne (one ++ two ++ three) inp
  let five := expOne (one ++ two ++ three ++ four) inp
  dbg_trace five.size
  dbg_trace (one ++ two ++ three ++ four ++ five)
  printMany #[('#', inp), ('1', one), ('2', two), ('3', three), ('4', four)]

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##

end Day18
