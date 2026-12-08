import Advents.Utils
open Std

namespace Day23

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2024"/"day23" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "kh-tc
qp-kh
de-cg
ka-co
yn-aq
qp-ub
cg-tb
vc-aq
tb-ka
wh-tc
yn-cg
kh-ub
ta-co
de-co
tc-td
tb-wq
wh-td
ta-ka
td-qp
aq-cg
wq-ub
ub-vc
de-ta
wq-aq
wq-vc
wh-yn
ka-de
kh-ta
co-tc
wh-qp
tb-vc
td-yn"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
Converts the input data into a `HashMap` recording for each vertex the `HashSet` of its neighbours.
-/
def inputToNeighs (dat : Array String) : HashMap String (HashSet String) :=
  dat.foldl (init := ∅) fun h s =>
    match (s.split '-').toStringList with
      | [a, b] => (h.alter a (·.getD ∅ |>.insert b)).alter b (·.getD ∅ |>.insert a)
      | _ => panic "wrong input!"

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let neighs := inputToNeighs dat
  let mut trs : HashSet (Array String) := ∅
  for (e, f) in neighs do
    if ! e.startsWith "t" then continue
    for g in f do
      for h in f do
        if g < h && g ∈ neighs.getD h ∅ then
          trs := trs.insert <| #[e, g, h].qsort (· < ·)
  trs.size

#assert part1 atest == 7

solve 1 1000

/-!
#  Question 2
-/

partial
def BK (h : HashMap String (HashSet String)) (cliques : Array (HashSet String))
    (R P X : HashSet String) (onlyMax? : Bool) :
    Array (HashSet String) := Id.run do
  if P.isEmpty && X.isEmpty then
    if onlyMax? then
      let large := cliques.filter (R.size < ·.size)
      if large.isEmpty then
        return #[R]
      else
        return large
    return cliques.push R
  let mut P := P
  let mut X := X
  let mut cliques := cliques
  -- find the pivot
  let mut sInt : HashSet String := ∅
  for v in P ∪ X do
    let cand := h[v]! ∩ P
    if sInt.size < cand.size then
      sInt := cand
  for v in P \ sInt do
    cliques := BK h cliques (R.insert v) (P ∩ h.getD v ∅) (X ∩ h.getD v ∅) onlyMax?
    P := P.erase v
    X := X.insert v
  return cliques

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : String :=
  let ns := inputToNeighs dat
  let verts : HashSet String := ns.fold (fun tot n _ => tot.insert n) ∅
  let cls := BK ns #[] ∅ verts ∅ true
  ",".intercalate cls[0]!.toArray.qsort.toList

#assert part2 atest == "co,de,ka,ta"

solve 2 "cf,ct,cv,cz,fi,lq,my,pa,sl,tt,vw,wz,yd"

end Day23
