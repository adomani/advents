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
