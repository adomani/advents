### 2015–2020

* Not attempted: the solutions start with 2021.

### 2021

* Day 15, part 2 is slow (find quickest way through a maze -- takes approx 28s)
* Day 16, part 2 is missing (decoding packets from a hexadecimal transmission -- evaluate the
  expressions that the packets encode)
* Day 20, part 2 is slow (iterate 50 times the image enhancing algorithm -- the solution takes
  approx 15s)
* Day 21 is not on `master`: the branch `2021_day21` solves part 1, part 2 is missing (Dirac dice
  -- count the universes in which each player wins)
* Day 23 is not on `master`: the branch `2021_day23` solves part 1, part 2 is missing (amphipods
  moving into their rooms -- with rooms twice as deep)
* Day 24 is missing: the branch `2021_day24` has no solution yet (checking model numbers with the
  arithmetic logic unit -- find the largest and the smallest valid ones)
* Day 25, part 1 is slow (moving seacucumbers -- takes approximately 45s)

### 2022

* Day 9, part 1 takes about 3.5s: it removes the duplicate visited positions with `eraseDups` on a
  list, which is quadratic (moving the knots of a rope -- use a `HashSet`)
* Day 12 is not a search: it follows stopping points found by hand for the input, and does not
  prove that the path is the shortest (shortest climb up a heightmap -- implement a breadth-first
  search, so that it also works on the example)
* Day 15 is not ported yet: part 1 takes about 16s (scanning a row for the positions that no
  beacon can occupy, point by point)
* Day 16, part 2 starts its search from a hard-coded bound, one less than the answer
  (releasing pressure by opening valves with an elephant -- about 2 minutes without it: find a
  sharper estimate or better pruning); even with the bound, the two parts take about 6s together
  (2.4s and 3.8s)
* Day 17, part 2 fails on the example (index out of bounds): it looks for a period only among the
  numbers of rocks after which the jet pattern starts again exactly when a rock appears, and on the
  example this never happens (stacking rocks pushed by jets of gas -- detect the period from the
  state: the next rock, the position in the jet pattern and the top rows of the tower)
* Day 18, the two parts take about 6s together (1.8s and 4.2s): both count the faces shared by two
  cubes by comparing all pairs of cubes (the surface of a lava droplet -- look up the six
  neighbours of each cube in a `HashSet`)
* Day 19 is not ported yet: it takes minutes (choosing which robots to build from blueprints --
  part 1 approx 5m40s, part 2 well over 15 minutes)
* Day 20 is not ported yet: part 2 takes about 51s (mixing a circular list of numbers)
* Day 22, part 1 takes about 9s (and part 2 about 4s): every step recomputes the edges of its row
  or column, building whole columns out of a `List String` (walking on a map that wraps around --
  compute the edges once, or store the map as arrays)
* Day 23 is not ported yet: part 2 takes about 38s (spreading elves until none of them moves)
* Day 24 searches with hand-picked limits (250 and 300 minutes), and retries the start of a trip
  when the search dies out (crossing a valley full of blizzards -- let the expedition wait at the
  entrance, so that no limit and no retry are needed)
* Day 24, part 2 takes about 10s (and part 1 about 3s): every check for a blizzard looks up the
  masks of the blizzards in lists (crossing a valley full of blizzards -- compute the free
  positions of each minute once, or use arrays)

### 2023

* Day 14, part 2
* Day 16, part 2 takes about 7s (beams of light through mirrors and splitters, entering from every
  side)
* Day 21, part 2
* Day 23, part 2
* Day 25, use Lean

### 2024

* Day 6, part 2 is somewhat slow (moving guard in a maze, finding locations of obstacles to create loops, approx 5.5s)
* Day 7, part 2 is commented out as slow, but it now takes about 5s: it could be enabled (filling
  in binary operations, trying to achieve a fixed total)
* Day 9, part 2 is slow (defragmenting a file-system, takes approximately 8.5s)
* Day 12, part 1 and 2 are slow (connected components, perimeters and corners, approx 9s and 10s)
* Day 15, part 2 is slow (moving boxes around, approximately 28s)
* Day 16, part 1 and 2 are slow (Reindeer maze, approximately 9s and 13s)
* Day 18, part 2 has an off-by-1 error with a different input (historians and corrupted bytes --
  hex-like maze)
* Day 20, part 2 is slow (cheating programs through a maze -- Manhattan distance,
  approximately 10s -- try to implement by keeping track of the fact that shorter cheats are reused
  multiple times)
* Day 22, part 2 is slow (minimizing price windows to obtain bananas -- bitwise operations,
  approximately 34s -- try to streamline the generation of the bits for speed up?)

### 2025

* Day 8: both parts are slow, the first one is only sped up by a hard-coded answer (part 2 takes
  about 18s: its `solve 2` is commented out, and the answer is printed by hand).
* Day 9, part 2: missing -- finding rectangles in the interior of a region (work in progress on the
  branch `2025_day9`).
* Day 10: document part 1 (about 4.5s) and possibly speed it up, add missing part 2 on flipping
  booleans and increasing nats (work in progress on the branch `2025_day10_part2`).
* Day 12, part 1 is not checked on the example.

### 2026

* Day 9, part 2 never stops if a round fixes no connected component of damaged traces (completing
  a board of traces into a single loop -- on `F-..-7 / |F..7| / ||##|| / ||##|| / |L..J| /
  L-..-J`, which has two solutions, each component keeps both of its fillings: stop when a round
  makes no progress, and search through the combinations of the fillings that are left).
* Day 9, part 2 takes 4 to 5 minutes, so its `solve 2` is commented out (completing a board of
  traces into a single loop -- every round lists again all the fillings of each component that is
  still open, and checks each one by copying the whole grid and running `hasLoop` on all of it:
  follow only the loops through the tiles of the component, since a new loop has to pass through
  them, keep the fillings of each component from one round to the next, and test for `2 x 2` loops
  first, which account for about 2/3 of the fillings rejected in the first round; a separate
  script that follows only the loops through the component runs in about 16s).
* Day 9, small clean-ups (completing a board of traces into a single loop -- drop the
  `set_option trace.profiler true in` before `solve 1`; make `hasLoop` check that the walk gets
  back to `start` through one of its two openings, and look up tiles with `s[current]?`, so that a
  walk leaving the board or reaching a `#` stops without a `panic!`; make `fillIn` keep the field
  `empties`, with `{ s with filled, toCheck := next }`; remove `loopLength`, which is unused).
