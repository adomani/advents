import Advents.Utils
open Std

namespace Day12

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2023"/"day12" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "???.### 1,1,3
.??..??...?##. 1,1,3
?#?#?#?#?#?#?#? 1,3,1,6
????.#...#... 4,1,1
????.######..#####. 1,6,5
?###???????? 3,2,1"

/-- `atest`is simply the splitting of `test` into its array of lines. -/
def atest := test.lines.toStringArray

/-- `String.ep s` takes as input a string `s` and "easy parses" it.
It breaks it at the (unique) space ` `, converts the LHS to a
list of characters and the RHS to a list of natural numbers. -/
def _root_.String.ep (s : String) : List Char × List Nat :=
  match (s.split ' ').toStringList with
    | [l, r] => (l.toList, r.getNats)
    | _ => dbg_trace "misparsed"; default

/-- `red` is the type representing the parsed input of the problem.
It consists of a pair `(cs, ns)`, where
* `cs` is a list of characters -- a succession of `#`, `?` and `.`;
* `ns` a list of natural numbers, representing consecutive groups of
  `#`s separated by `.`s.
-/
abbrev red := List Char × List Nat

/-- `fits n cs`: a group of `n` damaged springs can start at the head of `cs`. -/
def fits (n : Nat) (cs : List Char) : Bool :=
  n ≤ cs.length && (cs.take n).all (· != '.') && cs[n]? != some '#'

/--
`count cache cs ns` returns the number of ways of replacing each `?` in `cs` by `#` or `.`,
so that the lengths of the consecutive groups of `#`s are the entries of `ns`, in order.
It also returns `cache`, updated with the counts computed along the way.

The value of `cache` at `(cs.length, ns.length)` is the number of ways for `cs` and `ns`,
so that each such pair is computed only once.
The two lengths identify the pair, since every recursive call is on a suffix of `cs` and
a suffix of `ns`.
For this reason, a cache should only be shared by calls that start from the same row.
-/
partial def count (cache : HashMap (Nat × Nat) Nat) (cs : List Char) (ns : List Nat) :
    Nat × HashMap (Nat × Nat) Nat :=
  let key := (cs.length, ns.length)
  if let some v := cache[key]? then
    (v, cache)
  else
  let (v, cache) := match cs, ns with
    | cs, [] => if cs.contains '#' then (0, cache) else (1, cache)
    | [], _ :: _ => (0, cache)
    | '.' :: cs, ns => count cache cs ns
    | '#' :: cs, n :: ns =>
      if fits n ('#' :: cs) then count cache (('#' :: cs).drop (n + 1)) ns else (0, cache)
    | '?' :: cs, n :: ns =>
      let (v1, c1) := count cache cs (n :: ns)
      -- place the group here directly: recursing on `'#' :: cs` would not be on a suffix
      let (v2, c2) :=
        if fits n ('?' :: cs) then count c1 (('?' :: cs).drop (n + 1)) ns else (0, c1)
      (v1 + v2, c2)
    | _ :: _, _ :: _ => panic! "unexpected character"
  (v, cache.insert key v)

#assert (atest.map String.ep).map (fun (a, b) => (count ∅ a b).1) == #[1, 4, 1, 1, 4, 10]

/--
`unfold s n` repeats the pattern of `s` `n` times, separated by `?`,
and repeats its list of group lengths `n` times.
Part 1 uses `n = 1`, which returns `s` unchanged, and part 2 uses `n = 5`.
-/
def unfold (s : red) (n : Nat := 5) : red :=
  let (l, r) := s
  (List.intercalate ['?'] (List.replicate n l), (List.replicate n r).flatten)

#assert unfold (".# 1".ep) ==
  ".#?.#?.#?.#?.# 1,1,1,1,1".ep
#assert unfold ("???.### 1,1,3".ep) ==
  "???.###????.###????.###????.###????.### 1,1,3,1,1,3,1,1,3,1,1,3,1,1,3".ep

/--
`commonUnfolding dat n` unfolds each row of `dat` `n` times and returns the sum of the numbers
of arrangements of the unfolded rows.
Each row starts with an empty cache.
-/
def commonUnfolding (dat : Array String) (n : Nat) : Nat :=
  let ls := (dat.map String.ep).map fun r => let (a, b) := unfold r n; (count ∅ a b).1
  ls.sum

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat := commonUnfolding dat 1

#assert part1 atest == 21

solve 1 6935

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat := commonUnfolding dat 5

#assert part2 atest == 525152

set_option trace.profiler true in solve 2 3920437278260

end Day12
