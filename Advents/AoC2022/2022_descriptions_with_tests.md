#  [Day 1](https://adventofcode.com/2022/day/1)

The input is a list of groups of natural numbers, separated by empty lines: the calories carried by each elf.

####  Test

<pre>
1000
2000
3000

4000

5000
6000

7000
8000
9000

10000
</pre>

### Description

#### Part 1

The total of a group is the sum of the natural numbers that it contains.
We should find the largest total of a single group.

#### Part 2

We should find the sum of the three largest totals.

[Solution in Lean](day01.lean)

---

#  [Day 2](https://adventofcode.com/2022/day/2)

The input is a list of rounds of rock-paper-scissors: the opponent's move (`A`, `B`, `C`) and a second letter (`X`, `Y`, `Z`).

####  Test

<pre>
A Y
B X
C Z
</pre>

### Description

#### Part 1

The second letter is our move: `A`/`X` is rock, `B`/`Y` is paper and `C`/`Z` is scissors.
The score of a round is the value of our move (1 for rock, 2 for paper, 3 for scissors)
plus the value of the outcome (0 for a loss, 3 for a draw, 6 for a win).
We should find the total score of all the rounds.

#### Part 2

The second letter is now the outcome that the round should have:
`X` means that we lose, `Y` that it is a draw and `Z` that we win.
Choosing our move accordingly and scoring as before, we should find the total score of all the rounds.

[Solution in Lean](day02.lean)

---

#  [Day 3](https://adventofcode.com/2022/day/3)

The input is a list of strings of letters: the items in each rucksack, one compartment in each half of the string.

####  Test

<pre>
vJrwpWtwJgWrhcsFMMfFFhFp
jqHRNqRjqzjGDLGLrsFMfFZSrLrFZsSL
PmmdzqPrVvPwwTWBwg
wMqvLMZHhHMvwLHjbvcjnnSBnvTQFn
ttgJtRGJQctTZtZT
CrZsJsPPZsGzwwsLwLmpwMDw
</pre>

### Description

#### Part 1

The priority of a letter is `1` to `26` for `a` to `z` and `27` to `52` for `A` to `Z`.
For each string, find the letter that appears in both of its halves.
We should find the sum of the priorities of these letters.

#### Part 2

The strings come in consecutive groups of three.
For each group, find the letter that appears in all three of its strings.
We should find the sum of the priorities of these letters.

[Solution in Lean](day03.lean)

---

#  [Day 4](https://adventofcode.com/2022/day/4)

The input is a list of pairs of intervals of natural numbers, written `a-b,c-d`: the sections assigned to two elves.

####  Test

<pre>
2-4,6-8
2-3,4-5
5-7,7-9
2-8,3-7
6-6,4-6
2-6,4-8
</pre>

### Description

#### Part 1

We should find the number of pairs in which one of the two intervals contains the other.

#### Part 2

We should find the number of pairs in which the two intervals overlap.

[Solution in Lean](day04.lean)

---

#  [Day 5](https://adventofcode.com/2022/day/5)

The input is a drawing of stacks of crates labelled by letters, followed by a list of moves `move n from f to t`.

####  Test

<pre>
    [D]
[N] [C]
[Z] [M] [P]
 1   2   3

move 1 from 2 to 1
move 3 from 1 to 3
move 2 from 2 to 1
move 1 from 1 to 2
</pre>

### Description

#### Part 1

Each move takes the top `n` crates of stack `f` and puts them on top of stack `t`, one at a time,
so that their order is reversed.
After performing all the moves, we should find the string made up of the letters of the crates
at the top of each stack.

#### Part 2

Each move now takes the top `n` crates of stack `f` and puts them on top of stack `t` all at once,
so that their order is preserved.
After performing all the moves, we should find the string made up of the letters of the crates
at the top of each stack.

[Solution in Lean](day05.lean)

---

#  [Day 6](https://adventofcode.com/2022/day/6)

The input is a single string of letters: a datastream.

####  Test

<pre>
mjqjpqmgbljsphdztnvjfqwrcgsmlb
bvwbjplbgvbhsrlpgdmjqwftvncz
nppdvjthqldpwncqszvftbrmjlhg
nznrnfrfntjfmvfwmzdfjlvtqnbhcprsg
zcfzfwzzqfrljwzlrfnpqdbhtmscgvjw
</pre>

### Description

#### Part 1

The start-of-packet marker is the first group of 4 consecutive characters that are all different.
We should find the number of characters from the start of the string up to the end of the first marker.

#### Part 2

The start-of-message marker is the first group of 14 consecutive characters that are all different.
We should find the number of characters from the start of the string up to the end of the first such marker.

[Solution in Lean](day06.lean)

---

#  [Day 7](https://adventofcode.com/2022/day/7)

The input is a terminal session of `cd` and `ls` commands, with their outputs, exploring a filesystem.

####  Test

<pre>
$ cd /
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
7214296 k
</pre>

### Description

#### Part 1

The size of a directory is the total size of the files that it contains, directly or in its subdirectories.
We should find the sum of the sizes of all the directories whose size is at most 100000.

#### Part 2

The disk has a total space of 70000000 and an update needs 30000000 of unused space.
We should find the size of the smallest directory that, if deleted, frees up enough space for the update.

[Solution in Lean](day07.lean)

---

#  [Day 8](https://adventofcode.com/2022/day/8)

The input is a rectangular grid of digits: the heights of the trees in a forest.

####  Test

<pre>
30373
25512
65332
33549
35390
</pre>

### Description

#### Part 1

A tree is visible from one of the four sides of the grid if all the trees between it and that side are strictly shorter than it.
We should find the number of trees that are visible from at least one side.

#### Part 2

Looking from a tree in one of the four directions, the viewing distance is the number of trees that it sees, stopping at the edge of the grid or at the first tree at least as tall as itself.
The scenic score of a tree is the product of its four viewing distances.
We should find the largest scenic score of a tree.

[Solution in Lean](day08.lean)

---

#  [Day 9](https://adventofcode.com/2022/day/9)

The input is a list of moves of the head of a rope: a direction among `R`, `L`, `U`, `D` and a number of steps.

####  Test

<pre>
R 4
U 4
L 3
D 1
R 4
D 1
L 5
R 2
</pre>

####  Test 2

<pre>
R 5
U 8
L 8
D 3
R 17
D 10
L 25
U 20
</pre>

### Description

#### Part 1

The head of the rope moves one step at a time, following the moves in the input.
The tail of the rope starts at the same position as the head and, whenever it is no longer touching the head (horizontally, vertically or diagonally adjacent, or overlapping), it moves one step towards it, also diagonally.
We should find the number of positions that the tail visits at least once.

#### Part 2

The rope now has ten knots: each knot follows the knot in front of it, as the tail followed the head in part 1.
We should find the number of positions that the last knot visits at least once.

[Solution in Lean](day09.lean)

---

#  [Day 12](https://adventofcode.com/2022/day/12)

The input is a rectangular grid of lowercase letters, the heights of a heightmap, with a start `S` (height `a`) and an end `E` (height `z`).

####  Test

<pre>
Sabqponm
abcryxxl
accszExk
acctuvwj
abdefghi
</pre>

### Description

#### Part 1

From each square, we can move one step up, down, left or right to a square whose height is at most one more than the current height: we can go down by any amount, but up by at most one.
We should find the fewest steps needed to move from `S` to `E`.

#### Part 2

We may now start from any square of height `a`.
We should find the fewest steps needed to reach `E` from a square of height `a`.

[Solution in Lean](day12.lean)

---

#  [Day 25](https://adventofcode.com/2022/day/25)

The input is a list of numbers written in SNAFU notation: balanced base 5 with digits `=`, `-`, `0`, `1`, `2`.

####  Test

<pre>
1=-0-2
12111
2=0=
21
2=01
111
20012
112
1=-1=
1-12
12
1=
122
</pre>

### Description

#### Part 1

Each line is a number in base `5`, whose digits `2`, `1`, `0`, `-`, `=` stand for `2`, `1`, `0`, `-1`, `-2`.
We should add up all the numbers and write the sum in the same notation.

#### Part 2

There is no second puzzle: the last star comes from having collected all the other stars.

[Solution in Lean](day25.lean)

---
