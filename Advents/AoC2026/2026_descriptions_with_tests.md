#  [Day 1](https://adventofcode.com/2026/day/1)

The input is a list of IDs of gifts and we should tally their frequencies.

####  Test

<pre>
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
</pre>

### Description

#### Part 1

Find the 3 *most* common IDs and multiply them together.

#### Part 2

Find the 3 *least* common IDs and multiply them together.

[Solution in Lean](day01.lean)

---

#  [Day 2](https://adventofcode.com/2026/day/2)

The input is a sequence of colours and we should count the steps needed to cycle through them.

####  Test

<pre>
obbvb
</pre>

The colours are `roygbv`, arranged cyclically.

### Description

#### Part 1

Starting from `r`, we visit the colours in the order in which they appear in the input, always
moving forward along the cycle.
Report the total number of steps.

#### Part 2

For the second part, we can visit the colours of the input in any order and we should report the
largest number of steps that we can take.

[Solution in Lean](day02.lean)

---

#  [Day 3](https://adventofcode.com/2026/day/3)

The input is a grid of `#` and `.` and we should count the squares whose corners are all `#`.

####  Test

<pre>
#...#
.....
.....
.....
#...#
</pre>

####  Test 1

<pre>
#####
#####
#####
#####
#####
</pre>

####  Test 2

<pre>
.#...
....#
.....
#....
...#.
</pre>

####  Test 3

<pre>
#######
#######
#######
#######
#######
#######
#######
</pre>

####  Test 4

<pre>
#.###
.##.#
##.##
.#.#.
.##.#
</pre>

### Description

#### Part 1

Count the squares with sides parallel to the grid, whose four corners are `#`.

#### Part 2

Count all the squares whose four corners are `#`, including the tilted ones.

[Solution in Lean](day03.lean)

---

#  [Day 4](https://adventofcode.com/2026/day/4)

The input is a list of sequences of colours, some of them unknown, and we should find their periods.

####  Test

<pre>
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
</pre>

####  Test 1

<pre>
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
</pre>

The colours are `roygbv` and an unknown colour is shown as `?`: it can be replaced by any colour.

### Description

#### Part 1

For each sequence, find the shortest period that it can have, once its unknown colours are filled
in.
Report the sum of these shortest periods.

#### Part 2

Join all the sequences, in order, into a single one and report the shortest period that it can
have.

[Solution in Lean](day04.lean)

---

#  [Day 5](https://adventofcode.com/2026/day/5)

The input is a list of microwave buttons and we should add up the numbers that they can display.

####  Test

<pre>
[9] [*9] [/2] [1->9] [oct] [bksp]
</pre>

The screen starts at `0` and each button changes the displayed number `n`.

### Description

#### Part 1

Report the sum of the distinct numbers that the screen can show after at most three button presses.

#### Part 2

The screen shows at most four digits: a button that would make the number longer does nothing.
Report the sum of the distinct numbers that the screen can show after any number of button presses.

[Solution in Lean](day05.lean)

---

#  [Day 6](https://adventofcode.com/2026/day/6)

The input lists which lights are next to each other in a square grid and we should locate some.

####  Test

<pre>
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
</pre>

####  Test 2

<pre>
to instead place the light with ID 1 at 11,20,
place the light with ID 2 at 10,22,
and place the light with ID 3 at 12,20
</pre>

Each line `v-w,...` says that the light with ID `v` is next to each of the lights `w,...`.

### Description

#### Part 1

Find the ID of the light at the centre of the grid.

#### Part 2

Given the coordinates of the lights with IDs `1`, `2` and `3`, find the coordinates of the light
with ID `2026`.

[Solution in Lean](day06.lean)

---

#  [Day 7](https://adventofcode.com/2026/day/7)

The input describes the positions of named points and we should locate some of them.

####  Test

<pre>
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
</pre>

Each line places a name at given coordinates, at a given offset from another name, or halfway
between two other names.

### Description

#### Part 1

Find the position of `SHOVEL`.

#### Part 2

Find the position of `X`.
Some names are described by more than one line and others have no line of their own, so the
positions have to be worked out from all the lines together.

[Solution in Lean](day07.lean)

---

#  [Day 8](https://adventofcode.com/2026/day/8)

The input is a seed that grows by copying its own characters and we should read a password from it.

####  Test

<pre>
Seed: abcde
Password start: 60
Password length: 8
</pre>

Counting positions and steps from `0`, step `k` appends to the string the characters at positions
`k, k + 1,..., 2k`, in reverse order.

### Description

#### Part 1

Report the password: the `Password length` characters of the expanded string, starting at position
`Password start`, counting positions from `1`.

#### Part 2

Report the password that starts `100000000000000` positions further along the string.

[Solution in Lean](day08.lean)

---

#  [Day 9](https://adventofcode.com/2026/day/9)

The input is a board of traces, some of them damaged, and we should work out the damaged shapes.

####  Test

<pre>
...#..
......
F...F.
L..7..
......
...#..
</pre>

####  Test 1

<pre>
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
</pre>

Each trace connects two of the four neighbouring tiles, some are missing, some are damaged.

### Description

#### Part 1

Deduce the shapes of the damaged traces that are forced by their neighbours, for as long as
possible, and add up the times of all the traces whose shape is known.

#### Part 2

Fill in all the damaged traces, so that the traces form a single loop through every tile that is
not an obstruction, and add up the times of all the traces.

[Solution in Lean](day09.lean)

---
