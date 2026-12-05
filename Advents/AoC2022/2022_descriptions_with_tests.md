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

#  [Day 10](https://adventofcode.com/2022/day/10)

The input is a list of CPU instructions: `noop` and `addx V`, for an integer `V`.

####  Test

<pre>
addx 15
addx -11
addx 6
addx -3
addx 5
addx -1
addx -8
addx 13
addx 4
noop
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx -35
addx 1
addx 24
addx -19
addx 1
addx 16
addx -11
noop
noop
addx 21
addx -15
noop
noop
addx -3
addx 9
addx 1
addx -3
addx 8
addx 1
addx 5
noop
noop
noop
noop
noop
addx -36
noop
addx 1
addx 7
noop
noop
noop
addx 2
addx 6
noop
noop
noop
noop
noop
addx 1
noop
noop
addx 7
addx 1
noop
addx -13
addx 13
addx 7
noop
addx 1
addx -33
noop
noop
noop
addx 2
noop
noop
noop
addx 8
noop
addx -1
addx 2
addx 1
noop
addx 17
addx -9
addx 1
addx 1
addx -3
addx 11
noop
noop
addx 1
noop
addx 1
noop
noop
addx -13
addx -19
addx 1
addx 3
addx 26
addx -30
addx 12
addx -1
addx 3
addx 1
noop
noop
noop
addx -9
addx 18
addx 1
addx 2
noop
noop
addx 9
noop
noop
noop
addx -1
addx 2
addx -37
addx 1
addx 3
noop
addx 15
addx -21
addx 22
addx -6
addx 1
noop
addx 2
addx 1
noop
addx -10
noop
noop
addx 20
addx 1
addx 2
addx 2
addx -6
addx -11
noop
noop
noop
</pre>

### Description

#### Part 1

The CPU has a single register `X`, starting at `1`.
`noop` takes one cycle and does nothing; `addx V` takes two cycles, after which `X` increases by `V`.
The signal strength during a cycle is the number of the cycle times the value of `X`.
We should find the sum of the signal strengths during the 20th, 60th, 100th, 140th, 180th and 220th cycles.

#### Part 2

`X` is the horizontal position of the middle of a sprite, 3 pixels wide.
A screen, 40 pixels wide and 6 high, draws one pixel per cycle, left to right and row by row, lighting the pixel if the sprite covers it.
We should find the eight capital letters that appear on the screen.

[Solution in Lean](day10.lean)

---

#  [Day 11](https://adventofcode.com/2022/day/11)

The input is a list of descriptions of monkeys: the worry levels of the items that each monkey holds, an operation, a divisibility test and the monkeys to which it throws its items.

####  Test

<pre>
Monkey 0:
  Starting items: 79, 98
  Operation: new = old * 19
  Test: divisible by 23
    If true: throw to monkey 2
    If false: throw to monkey 3

Monkey 1:
  Starting items: 54, 65, 75, 74
  Operation: new = old + 6
  Test: divisible by 19
    If true: throw to monkey 2
    If false: throw to monkey 0

Monkey 2:
  Starting items: 79, 60, 97
  Operation: new = old * old
  Test: divisible by 13
    If true: throw to monkey 1
    If false: throw to monkey 3

Monkey 3:
  Starting items: 74
  Operation: new = old + 3
  Test: divisible by 17
    If true: throw to monkey 0
    If false: throw to monkey 1
</pre>

### Description

#### Part 1

In each round, the monkeys take turns in order.
On its turn, a monkey inspects each of its items in order: it applies its operation to the worry level of the item, divides the result by `3`, rounding down, and throws the item to one of two monkeys, depending on whether the new worry level is divisible by its test number.
The monkey business is the product of the numbers of items inspected by the two most active monkeys.
We should find the monkey business after 20 rounds.

#### Part 2

The worry levels are no longer divided by `3` after each inspection.
We should find the monkey business after 10000 rounds.

[Solution in Lean](day11.lean)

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

#  [Day 13](https://adventofcode.com/2022/day/13)

The input is a list of pairs of packets, separated by empty lines: each packet is a list whose entries are natural numbers or, again, lists.

####  Test

<pre>
[1,1,3,1,1]
[1,1,5,1,1]

[[1],[2,3,4]]
[[1],4]

[9]
[[8,7,6]]

[[4,4],4,4]
[[4,4],4,4,4]

[7,7,7,7]
[7,7,7]

[]
[3]

[[[]]]
[[]]

[1,[2,[3,[4,[5,6,7]]]],8,9]
[1,[2,[3,[4,[5,6,0]]]],8,9]
</pre>

### Description

#### Part 1

Packets are compared entry by entry, from the left, until two entries differ:
two numbers are compared as numbers, two lists are compared in the same way, and a number compared with a list is first replaced by the list containing only that number.
If a list runs out of entries before the other, then it is the smaller one.
A pair is in the right order if its first packet is smaller than its second packet.
We should find the sum of the indices of the pairs in the right order, counting from `1`.

#### Part 2

We add the two divider packets `[[2]]` and `[[6]]` to all the packets of the input and sort them.
We should find the product of the positions of the two divider packets, counting from `1`.

[Solution in Lean](day13.lean)

---

#  [Day 14](https://adventofcode.com/2022/day/14)

The input is a list of paths of rock: each path is a sequence of points `x,y`, separated by ` -> `, and consecutive points are joined by a horizontal or vertical line of rock.

####  Test

<pre>
498,4 -> 498,6 -> 496,6
503,4 -> 502,4 -> 502,9 -> 494,9
</pre>

### Description

#### Part 1

The coordinate `x` grows to the right and `y` grows downwards.
Sand enters from the point `500,0`, one unit at a time.
Each unit falls one step down if it can, otherwise one step diagonally down and to the left, otherwise one step diagonally down and to the right; when none of these is possible, it comes to rest and the next unit enters.
Eventually, the sand starts falling below all the rock, into the abyss.
We should find the number of units of sand that come to rest before this happens.

#### Part 2

There is now an infinite horizontal floor two units below the lowest rock.
We should find the number of units of sand that come to rest before the source `500,0` is blocked.

[Solution in Lean](day14.lean)

---

#  [Day 16](https://adventofcode.com/2022/day/16)

The input is a network of valves: each valve has a flow rate and tunnels leading to other valves.

####  Test

<pre>
Valve AA has flow rate=0; tunnels lead to valves DD, II, BB
Valve BB has flow rate=13; tunnels lead to valves CC, AA
Valve CC has flow rate=2; tunnels lead to valves DD, BB
Valve DD has flow rate=20; tunnels lead to valves CC, AA, EE
Valve EE has flow rate=3; tunnels lead to valves FF, DD
Valve FF has flow rate=0; tunnels lead to valves EE, GG
Valve GG has flow rate=0; tunnels lead to valves FF, HH
Valve HH has flow rate=22; tunnel leads to valve GG
Valve II has flow rate=0; tunnels lead to valves AA, JJ
Valve JJ has flow rate=21; tunnel leads to valve II
</pre>

### Description

#### Part 1

Starting at valve `AA`, each minute we can either move through a tunnel to a neighbouring valve,
or open the valve where we are.
Once a valve is open, it releases pressure equal to its flow rate in each of the remaining
minutes.
We should find the most pressure that can be released in `30` minutes.

#### Part 2

Same as part 1, except that we only have `26` minutes, but an elephant, also starting at
valve `AA`, opens valves together with us.
We should find the most pressure that the two of us can release.

[Solution in Lean](day16.lean)

---

#  [Day 17](https://adventofcode.com/2022/day/17)

The input is a single line of `<` and `>`: the pattern of jets of hot gas pushing falling rocks.

####  Test

<pre>
>>><<><>><<<>><>>><<<>>><<<><<<>><>><<>>
</pre>

### Description

#### Part 1

Rocks of five shapes fall, one at a time and in a fixed cyclic order, in a chamber that is 7 units wide.
Each rock appears with its left edge two units away from the left wall and its bottom edge three units above the highest rock (or the floor).
It then alternates between being pushed one unit sideways by the next jet of the cyclic pattern, unless a wall or a rock is in the way, and falling one unit.
When it cannot fall, it comes to rest and the next rock appears.
We should find the height of the tower of rocks after 2022 rocks have come to rest.

#### Part 2

We should find the height of the tower after 1000000000000 rocks have come to rest.

[Solution in Lean](day17.lean)

---

#  [Day 18](https://adventofcode.com/2022/day/18)

The input is a list of points `x,y,z` with integer coordinates: the unit cubes that make up a droplet of lava.

####  Test

<pre>
2,2,2
1,2,2
3,2,2
2,1,2
2,3,2
2,2,1
2,2,3
2,2,4
2,2,6
1,2,5
3,2,5
2,1,5
2,3,5
</pre>

### Description

#### Part 1

The surface area of the droplet is the number of faces of its cubes that are not shared with another cube of the droplet.
We should find the surface area of the droplet.

#### Part 2

Some cubes of air are trapped inside the droplet: they cannot be reached from outside by moving up, down, left, right, forwards or backwards through cubes of air.
We should find the exterior surface area of the droplet: the number of faces of its cubes that can be reached from outside.

[Solution in Lean](day18.lean)

---

#  [Day 21](https://adventofcode.com/2022/day/21)

The input is a list of monkeys and their jobs: each monkey either yells a number, or yells the result of an arithmetic operation on the numbers yelled by two other monkeys.

####  Test

<pre>
root: pppw + sjmn
dbpl: 5
cczh: sllz + lgvd
zczc: 2
ptdq: humn - dvpt
dvpt: 3
lfqf: 4
humn: 5
ljgn: 2
sjmn: drzm * dbpl
sllz: 4
pppw: cczh / lfqf
lgvd: ljgn * ptdq
drzm: hmdt - zczc
hmdt: 32
</pre>

### Description

#### Part 1

The operations are addition, subtraction, multiplication and division, and a monkey with an operation waits for the two monkeys that it listens to before yelling.
We should find the number that the monkey named `root` yells.

#### Part 2

It turns out that `root` checks whether the two numbers that it receives are equal, and that the monkey named `humn` is actually us.
We should find the number that we should yell so that the two numbers received by `root` are equal.

[Solution in Lean](day21.lean)

---

#  [Day 22](https://adventofcode.com/2022/day/22)

The input is a map of open tiles `.` and walls `#`, followed by a path of numbers of steps and turns `L`/`R`.

####  Test

<pre>
        ...#
        .#..
        #...
        ....
...#.......#
........#...
..#....#....
..........#.
        ...#....
        .....#..
        .#......
        ......#.

10R5L5R10L4R5L5
</pre>

### Description

#### Part 1

Starting from the leftmost open tile of the top row of the map, facing right, we follow the path: a number means walking forward that many tiles, stopping early in front of a wall, and `L` or `R` means turning 90 degrees counterclockwise or clockwise.
Walking off an edge of the map wraps around to the opposite edge of the same row or column.
The password is 1000 times the final row, plus 4 times the final column, plus the final facing (0 for right, 1 for down, 2 for left, 3 for up), counting rows and columns from 1.
We should find the password.

#### Part 2

The map is the net of a cube, with faces of side 50 (4 in the example).
Walking off an edge of the map now continues on the adjacent face of the cube, with the corresponding change of direction.
We should find the password again.

[Solution in Lean](day22.lean)

---

#  [Day 24](https://adventofcode.com/2022/day/24)

The input is the map of a rectangular valley surrounded by walls, with an entrance in the top wall, an exit in the bottom wall and blizzards inside, each pointing in one of the four directions.

####  Test

<pre>
#.######
#>>.<^<#
#.<..<<#
#>v.><>#
#<^v^^>#
######.#
</pre>

### Description

#### Part 1

The expedition starts at the entrance of the valley and wants to reach the exit.
Every minute, each blizzard moves one step in its direction: when it reaches a wall, it reappears on the opposite side of the valley.
Blizzards pass through each other.
At the same time, the expedition moves one step up, down, left or right, or waits in place, but it can never share a position with a blizzard.
We should find the fewest number of minutes required to reach the exit.

#### Part 2

One of the elves forgot their snacks at the entrance: the expedition has to go from the entrance to the exit, back to the entrance and then to the exit again.
We should find the fewest number of minutes required for the three trips.

[Solution in Lean](day24.lean)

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
