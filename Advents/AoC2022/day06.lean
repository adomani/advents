import Advents.Utils

namespace AoC2022_Day06

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day06" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem: each line is a separate example. -/
def test := "mjqjpqmgbljsphdztnvjfqwrcgsmlb
bvwbjplbgvbhsrlpgdmjqwftvncz
nppdvjthqldpwncqszvftbrmjlhg
nznrnfrfntjfmvfwmzdfjlvtqnbhcprsg
zcfzfwzzqfrljwzlrfnpqdbhtmscgvjw"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/-- `notin a l` returns whether `a` is different from every entry of the list `l`. -/
def notin [DecidableRel (· ≠ · : α → α → Prop)] (a : α) : List α → Bool
  | [] => true
  | b::bs => a ≠ b && notin a bs

/-- `nodup l` returns whether the entries of the list `l` are pairwise distinct. -/
def nodup [DecidableRel (· ≠ · : α → α → Prop)] : List α → Bool
  | [] => true
  | a::as => notin a as && (nodup as)

#assert nodup [1, 2, 3] && !nodup [1, 2, 1]

/--
`prev4diffAux t l` returns `t` plus the number of entries of `l` up to the end of the first
`4` consecutive entries of `l` that are pairwise distinct.
-/
def prev4diffAux [DecidableRel (· ≠ · : α → α → Prop)] : Nat → List α → Nat
  | t, a::b::c::d::r =>
    if nodup [a,b,c,d]
    then t + 4
    else prev4diffAux (t + 1) (b::c::d::r)
  | _, _ => panic! "any 4 consecutive letters overlap"

/--
`prev4diff L` returns the number of entries of `L` up to the end of the first `4` consecutive
entries of `L` that are pairwise distinct.
-/
def prev4diff [DecidableRel (· ≠ · : α → α → Prop)] (L : List α) : Nat := prev4diffAux 0 L

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : String) : Nat := prev4diff dat.toList

#assert atest.map part1 == #[7, 5, 6, 10, 11]

solve 1 1598 file

/-!
#  Question 2
-/

/--
`prev14diffAux t l` returns `t` plus the number of entries of `l` up to the end of the first
`14` consecutive entries of `l` that are pairwise distinct.
-/
def prev14diffAux [DecidableRel (· ≠ · : α → α → Prop)] : Nat → List α → Nat
  | t, a::b::c::d::e::f::g::h::i::j::k::l::m::n::r =>
    if nodup [a,b,c,d,e,f,g,h,i,j,k,l,m,n]
    then t + 14
    else prev14diffAux (t + 1) (b::c::d::e::f::g::h::i::j::k::l::m::n::r)
  | _, _ => panic! "any 14 consecutive letters overlap"

/--
`prev14diff L` returns the number of entries of `L` up to the end of the first `14` consecutive
entries of `L` that are pairwise distinct.
-/
def prev14diff [DecidableRel (· ≠ · : α → α → Prop)] (L : List α) : Nat := prev14diffAux 0 L

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : String) : Nat := prev14diff dat.toList

#assert atest.map part2 == #[19, 23, 23, 29, 26]

solve 2 2414 file

end AoC2022_Day06
