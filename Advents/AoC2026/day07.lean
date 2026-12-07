import Advents.Utils
open Std

namespace AoC2026_Day07

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day07" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

def toStarts (dat : Array String) : HashMap String String :=
  dat.foldl (init := ∅) fun tot x =>
    let sa := (x.split " is ").toStringArray
    tot.insert sa[0]! sa[1]!

def getDirectReplacements (dat : Array String) : HashMap String String :=
  dat.foldl (init := ∅) fun tot x =>
    let sa := (x.split " is ").toStringArray
    if sa[1]!.startsWith "at " then
      tot.insert sa[0]! (sa[1]!.drop 3).toString
    else
      tot

partial def parses (starts : HashMap String String) (t : String) : pos := Id.run do
  let some s := starts[t]? | return (0, 0)
  match (s.split ' ').toStringArray with
    | #["at", loc] =>
      let x::y::[] := loc.getInts | return default
      return (x, y)
    | #[diff, "from", B] =>
      let x::y::[] := diff.getInts | return default
      return (parses starts B + (x, y))
    | #["between", B, "and", C] =>
      let (B1, B2) := parses starts B
      let (C1, C2) := parses starts C
      return ((B1 + C1) / 2, (B2 + C2) / 2)
    | _ => dbg_trace "no match"; return default

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : pos :=
  parses (toStarts dat) "SHOVEL"

#assert part1 atest == (10185, 13797)

solve 1 (19379, 10762)

/-!
#  Question 2
-/

def toAt? (s : String × String × String) : Option (String × pos) := Id.run do
  let (A, B, C) := s
  let Ai := A.getInts
  let Bi := B.getInts
  let Ci := C.getInts
  if (Ai ++ Bi ++ Ci).length != 4 then
    return none
  if Ai.isEmpty then
    let b1::b2::[] := Bi | return none
    let c1::c2::[] := Ci | return none
    return some (A, ((b1 + c1) / 2, (b2 + c2) / 2))
  else
    let a1::a2::[] := Ai | return none
    if Bi.isEmpty then
      let c1::c2::[] := Ci | return none
      return some (B, (2 * a1 - c1, 2 * a2 - c2))
    else if Ci.isEmpty then
      let b1::b2::[] := Bi | return none
      return some (C, (2 * a1 - b1, 2 * a2 - b2))
    else
    return none

def mkAtFromBetween (dat : Array String) :
    HashMap String pos × Array (String × pos × String) × Array (String × String × String) :=
  dat.foldl (init := default) fun (ats, froms, betweens) x =>
    let sa := (String.split x " is ").toStringArray
    let start := sa[0]!
    let s := sa[1]!
    match (s.split ' ').toStringArray with
      | #["at", loc] => Id.run do
        let x::y::[] := loc.getInts | return default
        (ats.insert start (x, y), froms, betweens)
      | #[diff, "from", B] => Id.run do
        let x::y::[] := diff.getInts | return default
        (ats, froms.push (start, ((x, y), B)), betweens)
      | #["between", B, "and", C] =>
        (ats, froms, betweens.push (start, B, C))
      | _ => dbg_trace "no match"; default

def reduceAts (ats : HashMap String pos) (froms : Array (String × pos × String))
    (betweens : Array (String × String × String)) :
    Array (String × pos × String) × Array (String × String × String) := Id.run do
  let mut ats := ats
  let mut froms := froms
  let mut betweens := betweens
  while !ats.isEmpty do
    let mut newAts : HashMap String pos := ∅
    let mut newFroms : Array (String × pos × String) := froms
    for (n2, v2, B) in froms do
      if let some v := ats[n2]? then
        newAts := newAts.insert B (v - v2)
        newFroms := newFroms.erase (n2, v2, B)
      else if let some v := ats[B]? then
        newAts := newAts.insert n2 (v + v2)
        newFroms := newFroms.erase (n2, v2, B)
    let mut newBetweens : Array (String × String × String) := #[]
    for (A, B, C) in betweens do
      let newA := if let some v := ats[A]? then s!"{v}" else A
      let newB := if let some v := ats[B]? then s!"{v}" else B
      let newC := if let some v := ats[C]? then s!"{v}" else C
      if let some (n, v) := toAt? (newA, newB, newC) then
        newAts := newAts.insert n v
      else
        newBetweens := newBetweens.push (newA, newB, newC)
    ats := newAts
    froms := newFroms
    betweens := newBetweens
    --dbg_trace "(ats, froms, betweens) = ({ats.size}, {froms.size}, {betweens.size})"
    --if ats.contains "SHOVEL" then
    --  dbg_trace "SHOVEL: {ats["SHOVEL"]!}"
    --if ats.contains "NBG" then
    --  dbg_trace "NBG: {ats["NBG"]!}"
  return (froms, betweens)

def getNames (ats : HashMap String pos) (froms : Array (String × pos × String))
    (betweens : Array (String × String × String)) : HashSet String :=
  let names := ats.fold (init := ∅) fun tot n _ => tot.insert n
  let names : HashSet String := froms.foldl (init := names) fun tot (n, _, m) =>
    let ns := #[n, m].filterMap fun x => if x.getInts.isEmpty then some x else none
    tot ∪ .ofArray ns
  let names := betweens.foldl (init := names) fun tot (n, m, o) =>
    let ns := #[n, m, o].filterMap fun x => if x.getInts.isEmpty then some x else none
    tot ∪ .ofArray ns
  names

def mkMatrix (names : HashMap String Nat) (ats : HashMap String pos)
    (froms : Array (String × pos × String)) (betweens : Array (String × String × String)) (c : Bool) :
    Array (Array Rat) := Id.run do
  let coordinate (p : pos) := if c then p.1 else p.2
  let ns := names.size
  let mut mat := Array.replicate (ats.size + froms.size + betweens.size) (Array.replicate (ns + 1) (0 : Rat))
  let mut con := 0
  for (s, p) in ats do
    mat := mat.modify con fun row => Id.run do
      let some pos := names[s]? | panic! s!"Non-existing name {s} in row {con}"
      (row.modify pos (· + 1)).modify ns (· + coordinate p)
    con := con + 1
  for (s1, p, s2) in froms do
    mat := mat.modify con fun row => Id.run do
      let some pos1 := names[s1]? | panic! s!"Non-existing name {s1} in row {con}"
      let some pos2 := names[s2]? | panic! s!"Non-existing name {s2} in row {con}"
      ((row.modify pos1 (· + 1)).modify pos2 (· - 1)).modify ns (· + coordinate p)
    con := con + 1
  for (s1, s2, s3) in betweens do
    mat := mat.modify con fun row => Id.run do
      let some pos1 := names[s1]? | panic! s!"Non-existing name {s1} in row {con}"
      let some pos2 := names[s2]? | panic! s!"Non-existing name {s2} in row {con}"
      let some pos3 := names[s3]? | panic! s!"Non-existing name {s3} in row {con}"
      ((row.modify pos1 (· + 2)).modify pos2 (· - 1)).modify pos3 (· - 1)
    con := con + 1
  return mat

local instance : Sub (Array Rat) where
  sub a b := a.zipWith (· - ·) b

local instance : HMul Rat (Array Rat) (Array Rat) where
  hMul a r := r.map (a * ·)

def rowReduceIdx (mat : Array (Array Rat)) (ignoreAbove i : Nat) :
    Option (Array (Array Rat)) := Id.run do
  let mut mat := mat
  let mut firstNonzero := ignoreAbove
  let mut val := 0
  for j in [ignoreAbove:mat.size] do
    val := mat[j]![i]!
    if val != 0 then
      firstNonzero := j
      break
  if val == 0 then
    return none
  --dbg_trace "j = {firstNonzero} with ignoreAbove = {ignoreAbove}"
  -- the normalised row
  let row := mat[firstNonzero]!.map (· / val)
  mat := (mat.eraseIdx! firstNonzero).map fun r => if r[i]! == 0 then r else r - r[i]! * row
  mat := mat.insertIdx! firstNonzero row
  return some mat

def rowReduce (mat : Array (Array Rat)) : Array (Array Rat) := Id.run do
  let mut mat := mat
  let mut currRow := 0
  while _ : currRow < mat.size do
    let row := mat[currRow]
    let mut idx? : Option Nat := none
    for i in [:row.size] do
      if row[i]? != some 0 then
        idx? := some i
        break
    if let some idx := idx? then
      mat := (rowReduceIdx mat currRow idx).get!
    currRow := currRow + 1
  return mat

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

--end AoC2026_Day07

#eval do
  let tgt := "X"
  let mut ans : Array Rat := #[]
  for first? in [true, false] do
    let dat := atest
    let dat ← IO.FS.lines input
    let (ats, froms, betweens) := mkAtFromBetween dat
    let names := getNames ats froms betweens
    let names : HashMap String Nat := names.fold (init := ∅) fun tot n => tot.insert n tot.size
    let mat := mkMatrix names ats froms betweens first?
    let mat := rowReduce mat
    let tgtIdx := names[tgt]!
    let rightRows := mat.filterMap fun r => if r[tgtIdx]? != some 0 then Array.back? r else none
    ans := ans ++ rightRows
  let res : pos := (ans[0]!.num, ans[1]!.num)
  dbg_trace res
    --dbg_trace (tgtIdx, rightRows)
  --dbg_trace mat[tgtIdx]!.filter (· != 0)
  --dbg_trace s!"{(currRow)}\n" ++ "\n".intercalate (mat.map (s!"{·}")).toList ++ "\n"
-- 19232,10693
#exit -- 19883,10885
-- 17818,10125
  let m := rowReduceIdx mat 0 4
  if let some m := m then
    dbg_trace ("m\n" ++ "\n".intercalate (m.map (s!"{·}")).toList ++ "\n")
  else
    dbg_trace "The matrix m is none!"
  --dbg_trace m
  dbg_trace "(ats, froms, betweens) = ({ats.size}, {froms.size}, {betweens.size})"
  --let (froms, betweens) := reduceAts ats froms betweens
  --let ats : HashMap String pos := ∅
  let names := getNames ats froms betweens
  dbg_trace ("\n".intercalate (mat.map (s!"{·}")).toList)
#exit
--/-
  dbg_trace "names = {names.size}: {"\n".intercalate (names.toList.map (s!"{·}"))}"
  let mut start := "X"
  let mut layer : HashMap String Nat := {(start, 0)}
  let mut pastLayer : HashMap String Nat := {(start, 0)}
  for i in [1:10] do
    dbg_trace "Step {i}"
    for (n, _, m) in froms do
      if !layer.contains n then
        layer := layer.insert n i
      if !layer.contains m then
        layer := layer.insert m i
    --for (n, m, o) in betweens do
    --  layer := ((layer.insert (n, i)).insert (m, i)).insert (o, i)
    dbg_trace "layer = {layer.size}: {"\n".intercalate (layer.toList.map (s!"{·}"))}"
--/
  dbg_trace "{"\n".intercalate (betweens.map (s!"{·}")).toList}"
  dbg_trace "{"\n".intercalate (froms.map (s!"{·}")).toList}"

#exit
  let repls := getDirectReplacements dat
  let replAts : HashSet String := repls.fold (init := .ofArray dat) fun tot n v =>
    tot.fold (init := ∅) fun tot2 x => tot2.insert (String.replace x n v)

  dbg_trace "{replAts.size}:\n{"\n".intercalate replAts.toList}"
  dbg_trace "{repls.size}: {repls.toArray}"
#exit
  for d in dat do

    continue
  let starts := toStarts dat
  --let starts := (((starts.erase "X").erase "GWSP").erase "NGNWH")
  --dbg_trace parses starts "A"
  dbg_trace parses starts "X"
  --dbg_trace parses starts "NBG"


example (x z y : Nat) (hy : y = 1) (h2 : y = z - 0) (h : 2 * x = z + y) : x = 1 := by
  grind





#exit
  let mut f (_ : String ) : pos := (0, 0)
  let dat := atest
  for s in dat do
--  let s := "A is at 10606,13707"
    f := parse s f
  dbg_trace f "SHOVEL"
  --dbg_trace f "B"
  --let s := "B is +17,-161 from A"
  --f := parse s f
  dbg_trace f "A"
  dbg_trace f "B"
  dbg_trace f "C"

partial def parse (dat : Array String) : String → pos := Id.run do
  let mut f : String → pos := fun _ => (0, 0)
  for d in dat do
    match d.split ' ' with
    | _ => default
  return f
