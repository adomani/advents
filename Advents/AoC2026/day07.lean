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

def mkAtFromBetween (dat : Array String) :
    HashMap String pos × Array (String × pos × String) × Array (String × String × String) :=
  dat.foldl (init := default) fun (ats, froms, betweens) x =>
    let sa := (String.split x " is ").toStringArray
    let start := sa[0]!
    let s := sa[1]!
    match (s.split ' ').toStringArray with
      | #["at", loc] => Id.run do
        let x::y::[] := loc.getInts | return (ats, froms, betweens)
        (ats.insert start (x, y), froms, betweens)
      | #[diff, "from", B] => Id.run do
        let x::y::[] := diff.getInts | return (ats, froms, betweens)
        (ats, froms.push (start, ((x, y), B)), betweens)
      | #["between", B, "and", C] =>
        (ats, froms, betweens.push (start, B, C))
      | _ => dbg_trace "no match"; (ats, froms, betweens)

def getNames (ats : HashMap String pos) (froms : Array (String × pos × String))
    (betweens : Array (String × String × String)) : HashSet String :=
  let names := ats.fold (init := ∅) fun tot n _ => tot.insert n
  let names : HashSet String := froms.foldl (init := names) fun tot (n, _, m) =>
    tot ∪ .ofArray #[n, m]
  let names := betweens.foldl (init := names) fun tot (n, m, o) =>
    tot ∪ .ofArray #[n, m, o]
  names

def mkMatrix (names : HashMap String Nat) (ats : HashMap String pos)
    (froms : Array (String × pos × String)) (betweens : Array (String × String × String)) :
    Array (Array Rat) := Id.run do
  let ns := names.size
  let mut mat :=
    Array.replicate (ats.size + froms.size + betweens.size) (Array.replicate (ns + 2) (0 : Rat))
  let mut con := 0
  for (s, p) in ats do
    mat := mat.modify con fun row => Id.run do
      let some pos := names[s]? | panic! s!"Non-existing name {s} in row {con}"
      ((row.modify pos (· + 1)).modify ns (· + p.1)).modify (ns + 1) (· + p.2)
    con := con + 1
  for (s1, (p1, p2), s2) in froms do
    mat := mat.modify con fun row => Id.run do
      let some pos1 := names[s1]? | panic! s!"Non-existing name {s1} in row {con}"
      let some pos2 := names[s2]? | panic! s!"Non-existing name {s2} in row {con}"
      (((row.modify pos1 (· + 1)).modify pos2 (· - 1)).modify ns (· + p1)).modify (ns + 1) (· + p2)
    con := con + 1
  for (s1, s2, s3) in betweens do
    mat := mat.modify con fun row => Id.run do
      let some pos1 := names[s1]? | panic! s!"Non-existing name {s1} in row {con}"
      let some pos2 := names[s2]? | panic! s!"Non-existing name {s2} in row {con}"
      let some pos3 := names[s3]? | panic! s!"Non-existing name {s3} in row {con}"
      ((row.modify pos1 (· + 2)).modify pos2 (· - 1)).modify pos3 (· - 1)
    con := con + 1
  return mat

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
  -- the normalised row
  let row := mat[firstNonzero]!.map (· / val)
  -- We only `modify` the entries that really change, namely the ones where `row` is non-zero
  let nz := (Array.range row.size).filterMap fun (x : Nat) =>
    if row[x]! != 0 then some (x, row[x]!) else none
  mat := (mat.eraseIdx! firstNonzero).map fun r =>
    let c := r[i]!
    if c == 0 then r else
    nz.foldl (init := r) fun entry (idx, v) => entry.modify idx (· - c * v)
  mat := mat.insertIdx! firstNonzero row
  return some mat

def rowReduce (mat : Array (Array Rat)) : Array (Array Rat) := Id.run do
  let mut mat := mat
  let mut currRow := 0
  while _ : currRow < mat.size do
    let row := mat[currRow]
    let mut idx? : Option Nat := none
    for i in [:row.size - 2] do
      if row[i]? != some 0 then
        idx? := some i
        break
    if let some idx := idx? then
      mat := (rowReduceIdx mat currRow idx).get!
    currRow := currRow + 1
  return mat

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : pos := Id.run do
  let tgt := "X"
  let (ats, froms, betweens) := mkAtFromBetween dat
  let names := getNames ats froms betweens
  let names : HashMap String Nat := names.fold (init := ∅) fun tot n => tot.insert n tot.size
  let tgtIdx := names[tgt]!
  let mat := mkMatrix names ats froms betweens
  let mat := rowReduce mat
  let ans := mat.filterMap fun r => if r[tgtIdx]? != some 0 then
    some (r.drop (r.size - 2)) else none
  let res : pos := (ans[0]![0]!.num, ans[0]![1]!.num)
  return res

solve 2 (17818, 10125)

end AoC2026_Day07
