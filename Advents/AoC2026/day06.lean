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

/--
`toNeighs dat` maps each light in `dat` to the array of its neighbours.
A line `v-w₁,w₂,...` makes `v` a neighbour of each `wᵢ` and each `wᵢ` a neighbour of `v`.
-/
def toNeighs (dat : Array String) : HashMap Nat (Array Nat) := Id.run do
  let mut neighs := ∅
  for d in dat do
    let v::vs := d.getNats | continue
    for w in vs do
      neighs := neighs.alter v (·.getD #[] |>.push <| w)
      neighs := neighs.alter w (·.getD #[] |>.push <| v)
  return neighs

/--
`consumeBoundary h` removes from `h` the lights with at most `3` neighbours, together with all
the adjacencies that involve them.
When `h` is a square grid, these are the lights on its boundary.
-/
def consumeBoundary (h : HashMap Nat (Array Nat)) : HashMap Nat (Array Nat) :=
  let removed : HashSet Nat := h.fold (init := ∅) fun removed v vadj =>
    if vadj.size ≤ 3 then removed.insert v else removed
  h.fold (init := ∅) fun tot n ns =>
    if n ∈ removed then tot else tot.insert n (ns.filter (· ∉ removed))

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := Id.run do
  let neighs := toNeighs dat
  let mut inner := neighs
  while 2 ≤ inner.size do
    inner := consumeBoundary inner
  inner.toArray[0]!.1

#assert part1 atest == 6

solve 1 1591

/-!
#  Question 2
-/

/-- `test2` is the second test string for the problem. -/
def test2 := "to instead place the light with ID 1 at 11,20,
place the light with ID 2 at 10,22,
and place the light with ID 3 at 12,20"

/-- `atest2` is the second test string for the problem, split into rows. -/
def atest2 := test2.lines.toStringArray

/-- `input2` is the second input string for the problem. -/
def input2 := "The light with ID 1 goes at coordinates 47,30.
The light with ID 2 goes at coordinates 29,59.
The light with ID 3 goes at coordinates 56,35."

/-- `ainput2` is the second input string for the problem, split into rows. -/
def ainput2 := input2.lines.toStringArray

/--
`parse2 dat` maps the ID of each light in `dat` to the coordinates where it goes.
The lines that do not contain exactly three integers, the ID and the two coordinates, are skipped.
-/
def parse2 (dat : Array String) : HashMap Nat pos :=
  dat.foldl (init := ∅) fun tot d =>
    if let [id, x, y] := d.getInts then
      tot.insert id.toNat (x, y)
    else tot

/-- `rot d` rotates `d` by a quarter turn around the origin. -/
def rot (d : pos) : pos := (d.2, -d.1)

/-- `corners h` is the array of the lights of `h` with at most `2` neighbours. -/
def corners (h : HashMap Nat (Array Nat)) : Array Nat :=
  h.fold (init := #[]) fun tot n ns => if ns.size ≤ 2 then tot.push n else tot

/--
`opps p q` is the array of the cells that are adjacent to both `p` and `q`.
In particular, `opps p p` is the array of the four cells adjacent to `p`.
-/
def opps (p q : pos) : Array pos :=
  let vp := #[(1, 0), (-1, 0), (0, 1), (0, -1)].map (· + p)
  let vq := #[(1, 0), (-1, 0), (0, 1), (0, -1)].map (· + q)
  vp.filter (· ∈ vq)

/--
`mkSquare h` assigns integer coordinates to the lights of `h`, assuming that `h` is a square grid,
so that neighbouring lights end up in adjacent cells.

It first walks along the boundary, starting from a corner and turning at each corner.
Then it repeatedly places each light with at least two placed neighbours in the free cell that is
adjacent to all of them.
-/
def mkSquare (h : HashMap Nat (Array Nat)) : HashMap Nat pos := Id.run do
  let c := (corners h)[0]!
  let some #[a, _] := h[c]? | return ∅
  let mut cdir : pos := (0, 1)
  let mut new : HashMap Nat pos := {(c, (0, 0)), (a, cdir)}
  let mut hnew := h.erase c
  let mut past := c
  let mut curr := a
  -- walk along the boundary, until we get back to `c`
  while hnew.contains curr do
    let some ns := hnew[curr]? | break
    let some p := new[curr]? | break
    hnew := hnew.erase curr
    let next := (ns.filter fun v => v != past && (hnew[v]?.getD #[]).size ≤ 3)[0]!
    past := curr
    curr := next
    new := new.insert curr (p + cdir)
    if let some neighs := h[curr]? then
      if neighs.size == 2 then cdir := rot cdir
  -- place the remaining lights
  repeat
    let occupied : HashSet pos := new.fold (init := ∅) fun s _ p => s.insert p
    let newlyPlaced : HashMap Nat pos := hnew.fold (init := ∅) fun tot n ns => Id.run do
      if n ∈ new then return tot
      let neighsPos := ns.filterMap (new[·]?)
      if neighsPos.size < 2 then return tot
      -- the cells adjacent to *every* placed neighbour
      let cands := neighsPos.foldl (init := opps neighsPos[0]! neighsPos[1]!)
        fun c q => c.filter (opps q q).contains
      tot.insert n (cands.filter (· ∉ occupied))[0]!
    if newlyPlaced.isEmpty then break
    new := new ∪ newlyPlaced
  return new

/-- `mapPos f ξ` applies `f` to every position in `ξ`. -/
def mapPos (f : pos → pos) (ξ : HashMap Nat pos) : HashMap Nat pos :=
  ξ.fold (init := ∅) fun tot n p => tot.insert n (f p)

/-- `refl ξ` swaps the two coordinates of every position in `ξ`. -/
def refl (ξ : HashMap Nat pos) : HashMap Nat pos := mapPos (fun (p, q) => (q, p)) ξ

/-- `rotAll ξ` rotates every position in `ξ` by a quarter turn around the origin. -/
def rotAll (ξ : HashMap Nat pos) : HashMap Nat pos := mapPos rot ξ

/--
`orient grid anchors` moves all the positions in `grid` by one of the 8 rotations and reflections
of the square, followed by a translation, so that each light in `anchors` ends up at its position
in `anchors`.
It returns `none` if none of the 8 rotations and reflections works.
-/
def orient (grid anchors : HashMap Nat pos) : Option (HashMap Nat pos) := Id.run do
  let some (id, p) := anchors.toArray[0]? | return some grid
  let mut attempt := grid
  for _ in [:2] do
    attempt := refl attempt
    for _ in [:4] do
      let some q := attempt[id]? | return none
      let moved := mapPos (· + p - q) attempt
      if anchors.toArray.all fun (n, r) => moved[n]? == some r then
        return some moved
      attempt := rotAll attempt
  return none

/--
`part2 dat` takes as input the input of the problem and returns the solution to part 2.
It uses the positions in `ainput2` to orient the grid.
-/
def part2 (dat : Array String) : pos :=
  match orient (mkSquare (toNeighs dat)) (parse2 ainput2) with
  | some placed => placed[2026]!
  | none => panic! "The positions in `ainput2` do not fit the grid"

solve 2 (43, 53)

end AoC2026_Day06
