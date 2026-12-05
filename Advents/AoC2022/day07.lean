import Advents.Utils

namespace AoC2022_Day07

open System in
/-- `input` is the location of the file with the data for the problem. -/
def input : FilePath := ("Advents"/"AoC2022"/"day07" : FilePath).withExtension "input"

/-!
#  Question 1
-/

/-- `test` is the test string for the problem. -/
def test := "$ cd /
$ ls
dir a
14848514 b.txt
8504156 c.dat
dir d
$ cd a
$ ls
dir e
29116 f
2557 g
62596 h.lst
$ cd e
$ ls
584 i
$ cd ..
$ cd ..
$ cd d
$ ls
4060174 j
8033020 d.log
5626152 d.ext
7214296 k"

/-- `atest` is the test string for the problem, split into rows. -/
def atest := test.lines.toStringArray

/--
`getListDandF path puts` extracts a list of pairs `(pathToADir, sizeOfFile)`, where
`pathToADir` is the path to a directory and `sizeOfFile` is the size of a file in that directory.
The inputs are
* `path`, the current path;
* `puts`, the list of remaining commands and outputs, each split at its spaces.
-/
def getListDandF : List String → List (List String) → List ((List String) × Nat)
  | _, []    => []
  | path, c::cs => if c[0]!.isNat then [(path, c[0]!.toNat!)] ++ getListDandF path cs else
    match c[1]! with
      | "cd" => match c[2]! with
        | "/"  => getListDandF [] cs
        | ".." => getListDandF path.dropLast cs
        | dir  => getListDandF (path ++ [dir]) cs
      | _ => getListDandF path cs

/--
`dirSize danf path` computes the size of the directory `path`, using the data in `danf`.
`danf` is the output of `getListDandF`.
-/
def dirSize (danf : List ((List String) × Nat)) (path : List String) : Nat :=
  (danf.filter fun pands => path.isPrefixOf pands.1).unzip.2.sum

/--
`subdirs maxdirs` returns all the initial segments of the lists in `maxdirs`, shortest first.

Use this to extract subdirectories, since there *are* directories that directly contain no file.
-/
def subdirs {α} (maxdirs : List (List α)) : List (List α) :=
  (maxdirs.map fun l => (List.range (l.length + 1)).map l.take).flatten

#assert subdirs [[1, 2, 3], [4]] == [[], [1], [1, 2], [1, 2, 3], [], [4]]

/-- `bound` is the largest size of a directory that counts towards the answer of part 1. -/
def bound   : Nat := 100000
/-- `totSize` is the total disk space. -/
def totSize : Nat := 70000000
/-- `wtdSize` is the unused space that is needed. -/
def wtdSize : Nat := 30000000

/--
`dirsAndFiles dat` returns the pair consisting of
* the output of `getListDandF` on the input `dat`;
* the list of all the directories, without repetitions.
-/
def dirsAndFiles (dat : Array String) : List ((List String) × Nat) × List (List String) :=
  let inp     := dat.toList.map (·.splitOn)
  let DandF   := getListDandF [] inp
  let Dirs    := (subdirs (DandF.map Prod.fst)).eraseDups
  (DandF, Dirs)

/-- `part1 dat` takes as input the input of the problem and returns the solution to part 1. -/
def part1 (dat : Array String) : Nat :=
  let (DandF, Dirs) := dirsAndFiles dat
  let smDirs  := Dirs.filter (fun dir => dirSize DandF dir ≤ bound)
  (smDirs.map (dirSize DandF)).sum

#assert part1 atest == 95437

solve 1 1297159

/-!
#  Question 2
-/

/-- `part2 dat` takes as input the input of the problem and returns the solution to part 2. -/
def part2 (dat : Array String) : Nat :=
  let (DandF, Dirs) := dirsAndFiles dat
  let bigDirs := Dirs.filter (fun dir => wtdSize + dirSize DandF [] - totSize ≤ dirSize DandF dir)
  (bigDirs.map (dirSize DandF)).min?.get!

#assert part2 atest == 24933642

solve 2 3866390

end AoC2022_Day07
