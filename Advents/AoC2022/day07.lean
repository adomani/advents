import Advents.Utils

set_option profiler true

namespace Day07

def input : System.FilePath := ("Advents"/"AoC2022"/"day07" : System.FilePath).withExtension "input"

/-- `getListDandF <path> <{in_and_out}puts>` extracts a list of pairs `(<path_to_a_dir>, <size_of_file>)`
where `<path_to_a_dir>` is the path to a directory and `<size_of_file>` is the size of a file in that directory.
The inputs are:
* `<path>` -- the current path;
* `<{in_and_out}puts>` -- the list of remaining commands and outputs.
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

/-- `dirSize <danf> <path>` computes the size of the directory `<path>`, using the data in `<danf>`.
`<danf>` is the output of `getListDandF`. -/
def dirSize (danf : List ((List String) × Nat)) (path : List String) : Nat :=
(danf.filter fun pands => path.isPrefixOf pands.1).unzip.2.sum

/--  Use this to extract subdirectories, since there _are_ directories that directly contain no file. -/
def subdirs (maxdirs : List (List α)) : List (List α) :=
(maxdirs.map fun l => (List.range (l.length + 1)).map l.take).flatten

def bound   : Nat := 100000
def totSize : Nat := 70000000
def wtdSize : Nat := 30000000

def part (n : Nat) : IO Nat := do
  let inp     := (← IO.FS.lines input).toList.map String.splitOn
  let DandF   := getListDandF [] inp
  let Dirs    := (subdirs (DandF.map Prod.fst)).eraseDups
  let smDirs  := Dirs.filter (fun dir => dirSize DandF dir ≤ bound)
  let bigDirs := Dirs.filter (fun dir => wtdSize + dirSize DandF [] - totSize ≤ dirSize DandF dir)
  match n with
    | 1 => return (smDirs.map (dirSize DandF)).sum
    | 2 => return (bigDirs.map (dirSize DandF)).min?.get!
    | _ => panic "There were only two parts!"

#eval part 1 -- 1297159
#eval part 2 -- 3866390

end Day07
