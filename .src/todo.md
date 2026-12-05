### 2021

* Day 12, part 2 is a little slow (~10s, finding a path in a cave,
  allowing the repetition of one small cave)
* Day 15, part 2 is slow (find quickest way through a maze -- takes approx 85s)
* Day 20, part 2 is slow (iterate 50 times the image enhancing algorithm -- the test takes ~11s, the solution ~65s)
* Day 25, part 1 is slow (moving seacucumbers -- takes approximately 1m40s)

### 2022

* Day 9, part 1 takes about 4s: it removes the duplicate visited positions with `eraseDups` on a
  list, which is quadratic (moving the knots of a rope -- use a `HashSet`)
* Day 12 is not a search: it follows stopping points found by hand for the input, and does not
  prove that the path is the shortest (shortest climb up a heightmap -- implement a breadth-first
  search, so that it also works on the example)
* Day 15 is not ported yet: part 1 takes about 16s (scanning a row for the positions that no
  beacon can occupy, point by point)
* Day 16, part 2 starts its search from a hard-coded bound, one less than the answer
  (releasing pressure by opening valves with an elephant -- about 2 minutes without it: find a
  sharper estimate or better pruning)
* Day 17, part 2 fails on the example (index out of bounds): it looks for a period only among the
  numbers of rocks after which the jet pattern starts again exactly when a rock appears, and on the
  example this never happens (stacking rocks pushed by jets of gas -- detect the period from the
  state: the next rock, the position in the jet pattern and the top rows of the tower)
* Day 19 is not ported yet: it takes minutes (choosing which robots to build from blueprints --
  part 1 approx 5m40s, part 2 well over 15 minutes)
* Day 20 is not ported yet: part 2 takes about 51s (mixing a circular list of numbers)
* Day 22, part 1 takes about 11s: every step recomputes the edges of its row or column, building
  whole columns out of a `List String` (walking on a map that wraps around -- compute the edges
  once, or store the map as arrays)
* Day 23 is not ported yet: part 2 takes about 38s (spreading elves until none of them moves)
* Day 24 searches with hand-picked limits (250 and 300 minutes), and retries the start of a trip
  when the search dies out (crossing a valley full of blizzards -- let the expedition wait at the
  entrance, so that no limit and no retry are needed)

### 2023

* Day 14, part 2
* Day 16, speed up part 1
* Day 16, speed up a little part 2
* Day 17, solve
* Day 20, solve
* Day 21, part 2
* Day 23, part 2
* Day 24, fix part 2 example?
* Day 25, use Lean

### 2024

* Day 6, part 2 is somewhat slow (moving guard in a maze, finding locations of obstacles to create loops, approx 24s)
* Day 7, part 2 is slow (filling in binary operations, trying to achieve a fixed total -- approx 1m30)
* Day 9, part 2 is slow (defragmenting a file-system, takes approximately 1 minute)
* Day 12, part 1 and 2 are slow (connected components, perimeters and corners, approx 1m each answer)
* Day 15, part 2 is slow (moving boxes around, approximately 3 minutes to get each answer)
* Day 16, part 1 and 2 are slow (Reindeer maze, 20/25 seconds to get each answer)
* Day 18, part 2 has an off-by-1 error with a different input (historians and corrupted bytes --
  hex-like maze, 3-4s)
* Day 19, part 2 is slow (cheating programs through a maze -- Manhattan distance,
  approximately 1m -- try to implement by keeping track of the fact that shorter cheats are reused
  multiple times)
* Day 22, part 2 is slow (minimizing price windows to obtain bananas -- bitwise operations,
  approximately 3m -- try to streamline the generation of the bits for speed up?)

### 2025
* Day 8: both parts are slow, the first one is only sped up by a hard-coded answer.
* Day 9, part 2: missing -- finding rectangles in the interior of a region.
* Day 10: document part 1 and possibly speed it up, add missing part 2 on flipping booleans and increasing nats.
