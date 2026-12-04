import Advents.Utils

/-- Copied from `AoC/MyLems.lean`, with `join` renamed to `flatten`. -/
def List.multiSplit : List String → List String → List String
  | L, []    => L
  | L, m::ms => multiSplit (L.map (fun x => String.splitOn x m)).flatten ms

/-!
TODO:
* speed up part 2, especially since I am currently using a very sharp upper bound to get rid of possible cases.
* speed up part 1, currently it takes approximately 45 seconds.
-/

set_option profiler true

namespace Day16

def cmpListOrd [Ord α] : List α → List α → Ordering
  | [], [] => .eq
  | [], _ => .lt
  | _, [] => .gt
  | (a::as), (b::bs) =>
    match compare a b with
     | .eq => cmpListOrd as bs
     | o   => o

instance instArrayOrd [Ord α]: Ord (Array α) where
  compare := fun x y => cmpListOrd x.toList y.toList

instance instListOrd [Ord α]: Ord (List α) where
  compare := cmpListOrd

def input : System.FilePath := ("Advents"/"AoC2022"/"day16" : System.FilePath).withExtension "input"

/-- The example of the puzzle: it used to be the file `AoC/testd16`. -/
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

/--  Input data, formatted as (Valve name, flow rate, tunnels to) -/
def formatData (inp : List String) : List (String × Nat × List String) :=
let predata := inp.map fun lin => [lin].multiSplit ["Valve ", " has", "=", ";", "valves ", "valve "]
let strData := predata.map (List.filter fun x => (! x == "") && (! x.startsWith " "))
strData.map fun d => (d[0]!, String.toNat! d[1]!, String.splitOn d[2]! ", ")

def data : IO (List (String × Nat × List String)) :=
return formatData (← IO.FS.lines input).toList

def testdata : IO (List (String × Nat × List String)) :=
return formatData (test.splitOn "\n")

#eval data
#eval testdata

def smallestDist [DecidableEq α] (v w : α) (f : α → List α) : Nat :=
if v == w then 0 else
Id.run do
  let mut n := 0
  let mut lis := [v]
  let mut cou := true
  while cou do
    n := n + 1
    lis := (lis.map f).flatten.eraseDups
    cou := ! decide (w ∈ lis)
  return n

/--  A crude upper bound on the total flow that can be opened for part 1. -/
def crude (fl : V → Nat) (mins : Nat) : List V  → Nat
  | [] => 0
  | a :: as => fl a * (30 - mins) + crude fl (mins + 3) as

def part1 (dat: List (String × Nat × List String)) (upTo : Nat) : Nat :=
let _ := @lexOrd
let dst (v w : String) : Nat := smallestDist v w (fun m => dat[(dat.map Prod.fst).idxOf m]!.2.2) + 1
let fl (v : String) : Nat := dat[(dat.map Prod.fst).idxOf v]!.2.1
let flowing := (((dat.filter fun e => ! e.2.1 == 0).map Prod.fst).toArray.qsort fun d e => fl e ≤ fl d).toList
Id.run do
let mut q : Std.TreeSet (Nat × Nat × List String) compare := Std.TreeSet.empty.insert (0, 0, ["AA"])
let mut qr := 0
let mut steps := 2
while ! q.isEmpty do
  for (flow, mins, opens) in q do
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

#eval return part1 (← testdata) 30 -- 1651
--#eval return part1 (← data) 30 -- 1580, ~42s ~30s in Coventry

/--  A crude upper bound on the total flow that can be opened for part 2. -/
def crude2 (fl : V → Nat) (mins1 mins2 : Nat) : List V  → Nat
  | [] => 0
  | a :: as => if mins1 ≤ mins2 then
                    fl a * (26 - mins1) + crude2 fl (mins1 + 3) mins2 as
               else fl a * (26 - mins2) + crude2 fl mins1 (mins2 + 3) as

/--  Opening, together with the elephant. -/
def part2 (dat: List (String × Nat × List String)) (upTo : Nat) : Nat :=
let _ := @lexOrd
let dst (v w : String) : Nat := smallestDist v w (fun m => dat[(dat.map Prod.fst).idxOf m]!.2.2) + 1
let fl (v : String) : Nat := dat[(dat.map Prod.fst).idxOf v]!.2.1
let flowing := (((dat.filter fun e => ! Prod.fst (Prod.snd e) == 0).map Prod.fst).toArray.qsort fun d e => fl e ≤ fl d)
let fll := flowing.size
Id.run do
let mut q : Std.TreeSet (Nat × Nat × Nat × String × String × Array String) compare :=
  Std.TreeSet.empty.insert (0, 0, 0, "AA", "AA", flowing)
let mut qr := (2212, 0, 0, "AA", "AA", flowing) -- to speed up the evaluation, I use a very good bound
let mut cont := 0
let mut steps := 0
while ! q.isEmpty do
  for qi@(flow, minsEl, minsMe, currentEl, currentMe, closed) in q do
    if flow + crude2 fl (minsEl + 3) (minsMe + 3) closed.toList ≤ qr.1 then cont := cont + 1; continue
    qr := match compare qr qi with | .lt => qi | _ => qr
    for valve in closed do
      let dValve := dst valve currentEl
      let nminsEl := dValve + minsEl
      let nclosed := closed.erase valve
      if nminsEl < upTo && minsEl ≤ minsMe then
        q := q.insert (flow + fl valve * (upTo - nminsEl), nminsEl, minsMe, valve, currentMe, nclosed)
      else
        let dValve := dst valve currentMe
        let nminsMe := dValve + minsMe
        if nminsMe < upTo then
          q := q.insert (flow + fl valve * (upTo - nminsMe), minsEl, nminsMe, currentEl, valve, nclosed)
  qr :=  match compare qr (q.max?.getD (0,0,0,"","",#[])) with | .lt => q.max! | _ => qr
  q := q.filter (fun d => d.2.2.2.2.2.size == fll - (steps + 1) && ! d.2.2.2.2.2 == #[])
  steps := steps + 1
qr.1

--#eval return part2 (← data) 26 -- 2213, ~589s

#exit

def part (n : Nat) : IO Nat := do
  let inp := (← IO.FS.lines input).toList
  dbg_trace inp
  match n with
    | 1 => return 0
    | 2 => return 0
    | _ => panic "There were only two parts!"

#eval part 1 -- ##
#eval part 2 -- ##

end Day16
