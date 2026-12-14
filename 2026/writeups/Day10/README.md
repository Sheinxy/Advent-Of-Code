# Chapter 10: The harvesting robots

## Wait a minute... I've never been on Neptune.

Today's stop: a frozen lake where we can harvest time crystals. These time crystals are quite interesting: they do something,
and they can be used for other things! (Nobody knows what they do and what we can do with them...)

Fortunately: I don't have to harvest anything. Some robots are here just for that

Unfortunately: The elves need help operating them.

Even more unfortunate: they think I should be the one to help then, due to my previous experience with robots on Neptune (I've never been to outer space in my life)

Let's get to work!

## Part one

Our input is a complete map of each region managed by a group of robots. This is what it looks like:

```
###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################
```

In this example, we have two regions. In each region, we have multiple robots, which start at the position indicated by a '@'. The shelters they need to go to are represented
by a 'S'. '#' tiles represent walls, and '.' tiles walkable pathways. In each region, robots are strictly isolated from each other.

I'm going to represent a region as a list of starting positions, a set of walkable tiles, and a list of ending positions.

In order to get every region I simply split on empty lines, and then I index each region as a 2d grid:

```hs
type Region = ([(Int, Int)], Set (Int, Int), [(Int, Int)])

type Input = [Region]

type Output = Int

parseInput :: String -> Input
parseInput = map parseRegion . splitOn "\n\n"
  where
    parseRegion regionInput = (getCoordinatesOf '@' grid, fromList (getCoordinatesOfNot '#' grid), getCoordinatesOf 'S' grid)
      where
        rows = lines regionInput
        grid = index2D rows
        getCoordinatesOf c = map fst . filter ((== c) . snd)
        getCoordinatesOfNot c = map fst . filter ((/= c) . snd)
```

Now, finding the number of instructions required for a region is simply finding the length of each shortest path for each robot of a region, and summing them up.

Finding a shortest path can simply be done using a [breadth-first search](https://en.wikipedia.org/wiki/Breadth-first_search), which I do using the [search-algorithms library](https://hackage-content.haskell.org/package/search-algorithms-0.3.5/docs/Algorithm-Search.html#v:bfs)

A robot can move either horizontally or vertically (up, down, left or right) on any walkable tile.

```hs
computeRegion :: Region -> Int
computeRegion (starts, walkable, ends) = sum . map (length . fromJust . computeRobot) $ starts
  where
    computeRobot = bfs neighbours (`elem` ends)
      where
        neighbours (i, j) = filter (`member` walkable) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]

partOne :: Input -> Output
partOne = product . map computeRegion
```

[Well that was another easy adventure for Sheinxy!](https://www.youtube.com/watch?v=t4K-CY-duVA)

## Part two: that wasn't another easy adventure for Sheinxy

Alright so, due to some time crystal interference shenanigans, I need to move the robots in broadcast mode, meaning that all the robots move in the exact same direction at the exact same time (well, unless a wall is stopping them that is).

Sure, why not, after all this is just another BFS, it's just that a state is a list of three positions instead of one, nothing too crazy!

```hs
computeBroadcastedRegion :: Region -> Int
computeBroadcastedRegion (starts, walkable, ends) = length . fromJust $ bfs move isDone starts
  where
    moveFrom prev next = if next `member` walkable then next else prev
    moveRobot (i, j) = map (moveFrom (i, j)) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]
    move = transpose . map moveRobot
    isDone = and . zipWith (==) ends

partTwo :: Input -> Output
partTwo = product . map computeBroadcastedRegion
```

```
Day 10:
38849740800
    Part one: 10.64 ms
^Cuser interrupt
    Part two: 2516 s
Total:
    2516 s
c^C
```

Alright, that may be a bit too long... Let's make it a bit faster! :3c

First small "optimisation": I can parallelise the computations, I don't need to compute each region one by one. I can do that using [parMap](https://hackage-content.haskell.org/package/parallel-3.3.0.0/docs/Control-Parallel-Strategies.html#v:parMap)

```hs
partTwo :: Input -> Output
partTwo = product . parMap rseq computeBroadcastedRegion
```

The second tweak is simple: when trying to find the shortest path, instead of going level by level we could prioritize which next state we want to check based on what seems to get us closer to our ending position. Think of it this way:

Imagine we have the following maze:
```
######
#....#
#@####
#....#
####S#
```

With a classic BFS we'd go through all the top tiles as well as the bottom tiles. However, we kind of know that we want to prioritize going to the bottom tiles, as they
get us closer to the target position.

In order to do that, we can use an algorithm called [A* (A star)](https://en.wikipedia.org/wiki/A*_search_algorithm). It's a [best-first search](https://en.wikipedia.org/wiki/Best-first_search), which you can think of as a BFS but instead of going from one level to the next level we're going from one node to the next best node (based on a 
heuristical estimation; if we could know which node was the best we wouldn't need to do a search in the first place :p)

In our case, our heuristic needs to follow a simple rule for A\* to be a shortest-path algorithm: it should give a lower bound to the remaining length of the path. One such lower bound is the maximal shortest path between each robot's position and their shelter (basically, in the best case scenario moving the robot which is further from its shelter would also keep the other robots in their shelters). An example of such estimation:

```
#####
#@#.#
#.#@#
#S#S#
#####
```

Here, one robot is two steps away from the shelter, and one is one step away, so we're going to need at least two steps. Our estimation is therefore 2.

We can precompute the distance from each tile to the closest shelter in order to get that estimate:
- For each shelter we do a DFS that spans each tile connected to this shelter to its distance, filling a distance map.

```hs
distancePrecompute :: Set (Int, Int) -> (Int, Int) -> Map.Map (Int, Int) Int -> Map.Map (Int, Int) Int
distancePrecompute walkable s distances = go 0 s (Map.insert s 0 distances)
  where
    go depth n m = foldr (go (depth + 1)) m' neighs
      where
        neighs = filter (`Map.notMember` m) $ neighbours n
        m' = foldr (\k -> Map.insert k (depth + 1)) m neighs
    neighbours (i, j) = filter (`member` walkable) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]
```

Now, we can execute the A\* algorithm. I'm using the [search-algorithms library](https://hackage-content.haskell.org/package/search-algorithms-0.3.5/docs/Algorithm-Search.html#v:aStar) once again.

The transition cost function here is simply going to be 1, as going from 1 state to another is always one single instruction.

```hs
computeBroadcastedRegion :: Region -> Int
computeBroadcastedRegion (starts, walkable, ends) = fst . fromJust $ aStar move (\_ _ -> 1) heuristic isDone starts
  where
    distances = foldr (distancePrecompute walkable) Map.empty ends
    moveFrom prev next = if next `member` walkable then next else prev
    moveRobot (i, j) = map (moveFrom (i, j)) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]
    move = transpose . map moveRobot
    heuristic = maximum . map (distances Map.!)
    isDone = and . zipWith (==) ends
```

Here is a better run time:

```
cabal run AOC2026 10 one two d -- +RTS -N8
Day 10:
38849740800
    Part one: 9.544 ms
735112300
    Part two: 4.017 s
Total:
    4.030 s
```

## Epilogue

Yeah, 4s isn't great, but I'll be honest: I find it acceptable enough :3c
