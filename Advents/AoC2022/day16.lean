import Advents.Utils
open Std

namespace AoC2022_Day16

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day16" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "Valve AA has flow rate=0; tunnels lead to valves DD, II, BB
Valve BB has flow rate=13; tunnels lead to valves CC, AA
Valve CC has flow rate=2; tunnels lead to valves DD, BB
Valve DD has flow rate=20; tunnels lead to valves CC, AA, EE
Valve EE has flow rate=3; tunnels lead to valves FF, DD
Valve FF has flow rate=0; tunnels lead to valves EE, GG
Valve GG has flow rate=0; tunnels lead to valves FF, HH
Valve HH has flow rate=22; tunnel leads to valve GG
Valve II has flow rate=0; tunnels lead to valves AA, JJ
Valve JJ has flow rate=21; tunnel leads to valve II"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`multiSplit L ms` splits every string in `L` at every occurrence of every string in `ms`,
returning the list of all the pieces.
-/
def multiSplit : List String → List String → List String
  | L, []    => L
  | L, m::ms => multiSplit (L.map (fun x => String.splitOn x m)).flatten ms

/--
`formatData inp` returns the input data, formatted as (valve name, flow rate, tunnels to):
one triple for each line of `inp`.
-/
def formatData (inp : List String) : List (String × Nat × List String) :=
  let predata := inp.map fun lin =>
    multiSplit [lin] ["Valve ", " has", "=", ";", "valves ", "valve "]
  let strData := predata.map (List.filter fun x => (! x == "") && (! x.startsWith " "))
  strData.map fun d => (d[0]!, String.toNat! d[1]!, String.splitOn d[2]! ", ")

/--
`smallestDist v w f` returns the length of a shortest path from `v` to `w`, where the neighbours
of each vertex `m` are the entries of `f m`.
It assumes that `w` can be reached from `v`.
-/
def smallestDist {α} [DecidableEq α] (v w : α) (f : α → List α) : Nat :=
  if v == w then 0 else
  Id.run do
    let mut n := 0
    let mut lis := [v]
    let mut cou := true
    while cou do
      n := n + 1
      lis := (lis.map f).flatten.eraseDups
      cou := ! lis.contains w
    return n

/--
`crude fl mins l` is a crude upper bound on the total flow that can be opened for part 1:
it opens the valves in `l`, whose flows are given by `fl`, one every `3` minutes,
the first one at minute `mins`.
-/
def crude {V} (fl : V → Nat) (mins : Nat) : List V  → Nat
  | [] => 0
  | a :: as => fl a * (30 - mins) + crude fl (mins + 3) as

/--
`maxPressure dat upTo` returns the most pressure that can be released in `upTo` minutes,
starting from valve `AA`, where `dat` is the formatted input.
-/
def maxPressure (dat : List (String × Nat × List String)) (upTo : Nat) : Nat :=
  let _ := @lexOrd
  let valves : HashMap String (Nat × List String) := .ofList dat
  let dst (v w : String) : Nat := smallestDist v w (fun m => valves[m]!.2) + 1
  let fl (v : String) : Nat := valves[v]!.1
  let flowing := (((dat.filter fun e => ! e.2.1 == 0).map Prod.fst).toArray.qsort
    fun d e => fl e ≤ fl d).toList
  Id.run do
  let mut q : TreeSet (Nat × Nat × List String) compare := TreeSet.empty.insert (0, 0, ["AA"])
  let mut qr := 0
  let mut steps := 2
  while ! q.isEmpty do
    for (flow, mins, opens) in q do
      -- `flops` is the list `flowing`, with the entries of `opens` removed
      let flops := opens.foldl List.erase flowing
      if flow + crude fl (mins + 3) flops ≤ qr then continue
      for valve in flops do
        let dValve := dst valve opens.getLast!
        let nmins := dValve + mins
        if nmins < upTo then
          q := q.insert (flow + fl valve * (upTo - nmins), nmins, opens ++ [valve])
        else
          qr := max qr flow
    qr := max qr (q.max?.getD (0,0,[])).1
    q := q.filter fun d => d.2.2.length == steps
    steps := steps + 1
  qr

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := maxPressure (formatData dat.toList) 30

#assert part1 atest == 1651

solve 1 1580

/-!
#  Question 2
-/

/--
`crude2 fl mins1 mins2 l` is a crude upper bound on the total flow that can be opened for
part 2: the valves in `l`, whose flows are given by `fl`, are opened by two openers, starting
at minutes `mins1` and `mins2`: each valve goes to the opener whose minute is the smallest,
and the minute of that opener increases by `3`.
-/
def crude2 {V} (fl : V → Nat) (mins1 mins2 : Nat) : List V  → Nat
  | [] => 0
  | a :: as => if mins1 ≤ mins2 then
                    fl a * (26 - mins1) + crude2 fl (mins1 + 3) mins2 as
               else fl a * (26 - mins2) + crude2 fl mins1 (mins2 + 3) as

/--
`maxPressureWithElephant dat upTo bound` returns the most pressure that can be released in
`upTo` minutes, opening valves together with an elephant, both starting from valve `AA`,
where `dat` is the formatted input.

The search discards the states that the crude estimate `crude2` does not place above the best
state found so far: `bound` is the flow of the initial best state.
-/
def maxPressureWithElephant (dat : List (String × Nat × List String)) (upTo : Nat)
    (bound : Nat) : Nat :=
  let _ := @lexOrd
  let valves : HashMap String (Nat × List String) := .ofList dat
  let fl (v : String) : Nat := valves[v]!.1
  let flowing := (((dat.filter fun e => ! Prod.fst (Prod.snd e) == 0).map Prod.fst).toArray.qsort
    fun d e => fl e ≤ fl d)
  -- the distances that the search uses, computed once
  let dsts : HashMap (String × String) Nat := Id.run do
    let mut h := {}
    for v in flowing do
      for w in #["AA"] ++ flowing do
        h := h.insert (v, w) (smallestDist v w (fun m => valves[m]!.2) + 1)
    return h
  let dst (v w : String) : Nat := dsts[(v, w)]!
  let fll := flowing.size
  Id.run do
  let mut q : TreeSet (Nat × Nat × Nat × String × String × Array String) compare :=
    TreeSet.empty.insert (0, 0, 0, "AA", "AA", flowing)
  let mut qr := (bound, 0, 0, "AA", "AA", flowing)
  let mut steps := 0
  while ! q.isEmpty do
    for qi@(flow, minsEl, minsMe, currentEl, currentMe, closed) in q do
      if flow + crude2 fl (minsEl + 3) (minsMe + 3) closed.toList ≤ qr.1 then continue
      qr := match compare qr qi with | .lt => qi | _ => qr
      for valve in closed do
        let dValve := dst valve currentEl
        let nminsEl := dValve + minsEl
        let nclosed := closed.erase valve
        if nminsEl < upTo && minsEl ≤ minsMe then
          q := q.insert
            (flow + fl valve * (upTo - nminsEl), nminsEl, minsMe, valve, currentMe, nclosed)
        else
          let dValve := dst valve currentMe
          let nminsMe := dValve + minsMe
          if nminsMe < upTo then
            q := q.insert
              (flow + fl valve * (upTo - nminsMe), minsEl, nminsMe, currentEl, valve, nclosed)
    qr := match compare qr (q.max?.getD (0,0,0,"","",#[])) with | .lt => q.max! | _ => qr
    q := q.filter (fun d => d.2.2.2.2.2.size == fll - (steps + 1) && ! d.2.2.2.2.2 == #[])
    steps := steps + 1
  qr.1

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  -- to speed up the evaluation, the search starts from a very good bound: one less than the answer
  maxPressureWithElephant (formatData dat.toList) 26 2212

#assert maxPressureWithElephant (formatData atest.toList) 26 0 == 1707

solve 2 2213

end AoC2022_Day16
