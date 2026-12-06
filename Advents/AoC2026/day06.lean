import Advents.Utils
open Std

namespace AoC2026_Day06

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2026"/"day06" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

def toNeighs (dat : Array String) : HashMap Nat (Array Nat) := Id.run do
  let mut neighs := ∅
  for d in dat do
    let v::vs := d.getNats | continue
    for w in vs do
      neighs := neighs.alter v (·.getD #[] |>.push <| w)
      neighs := neighs.alter w (·.getD #[] |>.push <| v)
  return neighs

def consumeBoundary (h : HashMap Nat (Array Nat)) : HashMap Nat (Array Nat) :=
  let removed : HashSet Nat := h.fold (init := ∅) fun removed v _ => Id.run do
    let some vadj := h[v]? | removed
    if Array.size vadj ≤ 3 then
      removed.insert v
    else removed
  h.fold (init := ∅) fun tot n ns =>
    if n ∈ removed then
      tot.erase n
    else
      tot.insert n (Array.filter (· ∉ removed) ns)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let neighs := toNeighs dat
  let mut inner := neighs
  while 2 ≤ inner.size do
    inner := consumeBoundary inner
  inner.toArray[0]!.1

#assert part1 atest == 6

set_option trace.profiler true in solve 1 1591

/-!
#  Question 2
-/

/-- `test2` is the second test string for the problem. -/
def test2 := "\
to instead place the light with ID 1 at 11,20,
place the light with ID 2 at 10,22,
and place the light with ID 3 at 12,20"

/-- `atest2` is the second test string for the problem, split into rows. -/
def atest2 := test2.lines.toStringArray

/-- `input2` is the second input string for the problem. -/
def input2 := "\
The light with ID 1 goes at coordinates 47,30.
The light with ID 2 goes at coordinates 29,59.
The light with ID 3 goes at coordinates 56,35."

/-- `ainput2` is the second input string for the problem, split into rows. -/
def ainput2 := input2.lines.toStringArray

def parse2 (dat : Array String) : HashMap Nat pos :=
  dat.foldl (init := ∅) fun tot d =>
    if let [id, x, y] := d.getInts then
      tot.insert id.toNat (x, y)
    else tot

def toAdjAndNeighs (dat : Array String) : HashMap Nat Nat × HashMap Nat (Array Nat) := Id.run do
  let mut (mat, neighs) := (∅, ∅)
  for d in dat do
    let v::vs := d.getNats | continue
    for w in vs do
      mat := (mat.insert v w).insert w v
      neighs := neighs.alter v (·.getD #[] |>.push <| w)
      neighs := neighs.alter w (·.getD #[] |>.push <| v)
  return (mat, neighs)

#eval 41 * 41

def rot (d : pos) : pos := (d.2, -d.1)

def corners (h : HashMap Nat (Array Nat)) : Array Nat :=
  h.fold (init := #[]) fun tot n ns => if ns.size ≤ 2 then tot.push n else tot

def opps (p q : pos) : Array pos := Id.run do
  let vp := #[(1, 0), (-1, 0), (0, 1), (0, -1)].map (· + p)
  let vq := #[(1, 0), (-1, 0), (0, 1), (0, -1)].map (· + q)
  vp.filter (· ∈ vq)
  --
--
  --if 0 < (p.1 - q.1) then
  --  ((1, -1), (-1, 1))
  --else
  --
  --if 0 ≤ (p.1 - q.1) * (p.2 - q.2) then
  --  ((1, -1), (-1, 1))
  --else
  --  ((1, 1), (-1, -1))

def mkSquare (old : HashMap Nat pos) (h : HashMap Nat (Array Nat)) :
      HashMap Nat pos × HashMap Nat (Array Nat) := Id.run do
  let mut new := old
  let mut hnew := h
  let c := (corners h)[0]!
  dbg_trace "corners: {corners h}, start with {c}"
  let some ns := h[c]? | return default
  let #[a, o] := ns.erase c | return default
  dbg_trace "neighbours of the corner: {ns} with\na = {a} and o = {o}"
  let mut curr := a
  let mut past := c
  let mv : pos := (1, 2)
  let mut cdir : pos := (0, 1)
  new := new.insert c (0, 0)
  new := new.insert a mv
  hnew := hnew.erase c
  let mut con := 0
  while hnew[curr]?.isSome do
    if con % 5 == 0 then
      dbg_trace "Round {con}"
    con := con + 1
    let some ns := hnew[curr]? | dbg_trace "exit here"; continue
    let ns := ns.filter fun v => v != past && (hnew[v]?.getD #[]).size ≤ 3
    past := curr
    let some mvs := new[curr]? | continue
    hnew := hnew.erase curr
    curr := ns[0]!
    --dbg_trace "ns: {ns}"
    --dbg_trace "hope that {ns} has at least 1 entry\nmeanwhile {hnew[curr]?}"
    new := new.insert curr (mvs + cdir)
    if let some neighs := h[curr]? then
      if neighs.size == 2 then cdir := rot cdir
    --continue
  dbg_trace "Last Round: {con}"
  dbg_trace hnew[a]?
  let keys : HashSet Nat := hnew.fold (init := ∅) fun tot n _ => tot.insert n
  for _ in [:39] do
    let occupied : HashSet pos := new.fold (init := ∅) fun s _ p => s.insert p
    let twoIn : HashMap Nat pos := hnew.fold (init := ∅) fun tot n ns => Id.run do
      if n ∈ new then return tot
      let neighs := ns.filter (· ∈ new)
      if 2 ≤ neighs.size then
        let neighsPos := neighs.filterMap (new[·]?)
        -- cells adjacent to *every* placed neighbour (`opps q q` = the 4 neighbours of `q`)
        let cands := neighsPos.foldl (init := opps neighsPos[0]! neighsPos[1]!)
          fun c q => c.filter (opps q q).contains
        tot.insert n (cands.filter (· ∉ occupied))[0]!
      else tot
    if twoIn.isEmpty then break
    new := new ∪ twoIn
  return (new, hnew.fold (init := ∅) fun tot n ns => tot.insert n (ns.filter (· ∈ keys)))

#eval do
  let dat := atest
  let dat ← IO.FS.lines input
  let h := toNeighs dat
  let (x, y) := mkSquare ∅ h
  --dbg_trace x.toArray.qsort (·.2 < ·.2)
  dbg_trace ""
  --dbg_trace y.toArray
  let posToUnit : HashMap pos Nat := x.fold (init := ∅) fun tot n ns => tot.insert (ns) (n % 10)
  let mut attempt := x
  let Refl (ξ : HashMap Nat pos) : HashMap Nat pos :=
    ξ.fold (init := ∅) fun tot n (p, q) => tot.insert n (q, p)
  let Rot (ξ : HashMap Nat pos) : HashMap Nat pos :=
    ξ.fold (init := ∅) fun tot n p => tot.insert n (rot p)
  for j in [:2] do
    dbg_trace "{j}"
    attempt := Refl attempt
    for i in [:4] do
      dbg_trace "  {i}"
      let x : HashMap Nat pos :=
        attempt.fold (init := ∅) fun tot n p => tot.insert n (p + ((47,30) : pos) - attempt[1]!)
      if x[2]? == some (29,59) && x[3]? == some (56,35) then
        dbg_trace "Here we are: {x[2026]?}"
        break
      attempt := Rot attempt
--  dbg_trace "\
--{x[1]?} should be {(47,30)}
--{x[2]?} should be {(29,59)}
--{x[3]?} should be {(56,35)}"
--  dbg_trace x[2026]?
--  draw <| drawHash posToUnit 43 44


#eval do
  let dat := atest
  let dat ← IO.FS.lines input
  let h := toNeighs dat
  dbg_trace corners h

def getSquares (h : HashMap Nat (Array Nat)) (v : Nat) : Array Nat := Id.run do
  let some d1 := h[v]? | return #[]
  let mut d2 : Array Nat := #[]
  let mut threes : Array (Array Nat) := #[]
  for w in d1 do
    -- the neighbours of a neighbours of `v`
    let some w1 := h[w]? | continue
    -- we exclude `v` itself
    let w1 := w1.erase v
    threes := threes.push w1
  let mut twos : Array Nat := #[]
  let flat := threes.flatten.qsort
  for t in [:flat.size - 1] do
    let some a := flat[t]? | continue -- they both exist
    let some b := flat[t+1]? | continue -- they both exist
    if a == b then
      twos := twos.push a
    --continue
  let edges : Array (Array Nat) :=
    threes.foldl (init := #[]) fun ts n => ts.push (n.filter (· ∈ twos))
  dbg_trace "\nTwos: {twos}"
  dbg_trace "\nEdges: {edges}"
  let some e1 := edges[0]? | return #[]
  let #[a, b] := e1 | dbg_trace "exiting here"; return #[] -- maybe return `e1` instead?
  let mut (left, right) : HashSet Nat × HashSet Nat := ({a}, {b})
  for e in edges do
    if a ∈ e then
      right := right ∪ .ofArray (e.erase a)
    if b ∈ e then
      left := left ∪ .ofArray (e.erase b)
  --let withA := edges.filterMap fun x => if a ∈ x then none else some x
  --dbg_trace "withA: {withA}"
  --let withB := edges.filterMap fun x => if b ∈ x then none else some x
  --for x in withA do
  --  if let #[g] := x then
  --    right := right.insert g
  --for x in withB do
  --  if let #[g] := x then
  --    left := left.insert g
  --for t in edges do
  --  let t0 := t[0]!
  --  if t.size == 1 then
  --    left := left.insert t0
  --  else
  --    let t1 := t[1]!
  --    if t0 ∈ left then
  --      right := right.insert t1
  --    else if t0 ∈ right then
  --      left := left.insert t1
  --    else if t1 ∈ left then
  --      right := right.insert t0
  --    else if t1 ∈ right then
  --      left := left.insert t0
  --    else
  --      left := left.insert t0
  --      right := right.insert t1
  dbg_trace "left: {left.toArray}"
  dbg_trace "right: {right.toArray}"

  --let diags : Array (HashSet Nat):= edges.foldl (init := ∅) fun tot n => match n with
  --  | #[a, b] =>
  --    let withA := tot.filter (a ∈ ·)
  --    let withB := tot.filter (b ∈ ·)
  --    tot
  --  | _ => tot
  return #[]



def getDiags (h : HashMap Nat (Array Nat)) (v : Nat) : Array (HashSet Nat) := Id.run do
  let some d1 := h[v]? | return #[]
  let mut d2 : Array Nat := #[]
  let mut threes : Array (Array Nat) := #[]
  for w in d1 do
    -- the neighbours of a neighbours of `v`
    let some w1 := h[w]? | continue
    -- we exclude `v` itself
    let w1 := w1.erase v
    threes := threes.push w1
  let mut twos : Array Nat := #[]
  let flat := threes.flatten.qsort
  for t in [:flat.size - 1] do
    let some a := flat[t]? | continue -- they both exist
    let some b := flat[t+1]? | continue -- they both exist
    if a == b then
      twos := twos.push a
    --continue
  let edges : Array (Array Nat) :=
    threes.foldl (init := #[]) fun ts n => ts.push (n.filter (· ∈ twos))
  dbg_trace "\nTwos: {twos}"
  dbg_trace "\nEdges: {edges}"
  let some e1 := edges[0]? | return #[]
  let #[a, b] := e1 | dbg_trace "exiting here"; return #[.ofArray e1] -- maybe return `e1` instead?
  let mut (left, right) : HashSet Nat × HashSet Nat := ({a}, {b})
  for e in edges do
    if a ∈ e then
      right := right ∪ .ofArray (e.erase a)
    if b ∈ e then
      left := left ∪ .ofArray (e.erase b)
  dbg_trace "left: {left.toArray}"
  dbg_trace "right: {right.toArray}"
  #[left, right]


#eval do
  let dat := atest
  let dat ← IO.FS.lines input
  let (adj, neighs) := toAdjAndNeighs dat
  let mut inner := neighs
  dbg_trace "inner size: {inner.size}"
  while 2 ≤ inner.size do
    inner := consumeBoundary inner
    dbg_trace "inner size: {inner.size}"
  dbg_trace "inner: {inner.toArray}"

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := sorry
--def part2 (dat : String) : Nat :=

--#assert part2 atest == ???

--set_option trace.profiler true in solve 2

end AoC2026_Day06
