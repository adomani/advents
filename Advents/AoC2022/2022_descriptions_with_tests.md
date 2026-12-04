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
