# Chapter 09: The ice cream machine

## I scream

Today's stop: an ice cream parlor? What do the elves have to retrieve from this place? Nothing, they just want ice cream.

Now, there is one little thing you need to know about me: I don't like ice cream (well, I did tell you I didn't like cold weather, why would I want to feel cold weather directly inside my mouth!); So, obviously, this isn't the most interesting stop for me.

Well, at least it would be, if the ice cream machine wasn't broken. Guess who the elves called to fix it? Yours truly!

## Part one

It's easy to see why the machine is broken: itcs PCB is badly damaged. The board is quite simple to understand:
it's a grid with different kind of tiles.

The tiles are the following:
- '#' is an obstruction, a tile where the current cannot pass through
- '.' is a damaged tile. It is a tile that used to be one of the next types of tiles, but that is now broken.
- '\|' and '-' which are tiles where the current passed through respectively vertically or horizontally.
- 'F', '7', 'L', 'J' tiles, which are corner shaped traces: the current passes through following a turn.

```
...#..
......
F...F.
L..7..
......
...#..
```

Now, to parse this input I wanted to do something a bit funny: this is a 2D grid. I know I will probably have to read specific elements in that grid quite often.
I want to be able to read and write in a fast way (possibly O(1)). And I want to get out of my confort zone and do things I don't usually do in Haskell.

Time to introduce a new player: [IO Arrays](https://hackage.haskell.org/package/array-0.5.8.0/docs/Data-Array-IO.html)!

Yup, it only took 6 years but I'm finally using the IO monad for something else than SBV or running external processes. I'm going to write clunky "imperative" code and it's going to be fun I promise! :)


Parsing here is simple: we simply create an array, that is 2D-indexed, from the content of our input.
```hs
type Input = IOArray (Int, Int) Char

type Output = Int

parseInput :: String -> IO Input
parseInput s = newListArray ((0, 0), (height - 1, width - 1)) $ concat rows
  where
    rows = lines s
    (height, width) = (length rows, length $ head rows)
```

Now, the goal for this first part is to deduce the shapes of as many damaged traces as we can.

We can deduce such shape quite easily: each damage trace always connects to two of its neighbours. So there are two possibilities:
1. If there are two neighbours that we know we **can't** connect to, then we connect to the two other neighbours
2. If there are two neighbours that we know we **can** connect to, then we connect to these two neighbours.

Example 1:
```
F--
|..
|.#
```

In the above example, the middle trace cannot connect to the upper trace nor the left trace. Therefore, it has to be connected to the right and bottom ones, giving us the following shape:
```
F--
|F.
|.#
```

Example 2:
```
#|#
...
#|#
```

In the above example, the middle shape can be connected to the top and bottom trace. Because it has to be connected to exactly two traces, we know it cannot be connected to
the left and right ones, giving us the following shape:
```
#|#
.|.
#|#
```

Now first, I'm going to consider any position not in the grid as a '#', as this will make it simpler to work with:

```hs
getAt :: (Int, Int) -> Input -> IO Char
getAt (i, j) grid = do
  ((minI, minJ), (maxI, maxJ)) <- getBounds grid
  if between i minI maxI && between j minJ maxJ
    then
      readArray grid (i, j)
    else
      return '#'
```

Now, for a given tile, we need to check if it can be connected to its neighbours.

For example, it can be connected to the top tile if it is a 'F', a '7' or a '\|'. A '#', a 'L', a 'J' or a '-' would be a blocking one. A '.' is a special case: we don't know yet its shape, and therefore we can't deduce anything.

Because we have three different possibilities, I'm using a [trilean](https://en.wikipedia.org/wiki/Three-valued_logic) datatype:

```hs
data Trilean = Yes | No | Unknown deriving (Eq, Show)

connectedTo :: Char -> String -> Trilean
connectedTo '.' _ = Unknown
connectedTo c e
  | c `elem` e = Yes
  | otherwise = No

-- [top tile, bottom tile, left tile, right tile]
getConnectedDirections :: [Char] -> [Trilean]
getConnectedDirections = zipWith ($) [(`connectedTo` "F|7"), (`connectedTo` "L|J"), (`connectedTo` "F-L"), (`connectedTo` "J-7")]
```

Now, finding the shape of a given trace is just a question of looking at its neighbours and finding if we're in one of the two deductible cases:

```hs
getValue :: [Trilean] -> Char
getValue connections = case connections of
  [_, Yes, _, Yes] -> 'F'
  [No, _, No, _]   -> 'F'
  [_, Yes, Yes, _] -> '7'
  [No, _, _, No]   -> '7'
  [Yes, _, _, Yes] -> 'L'
  [_, No, No, _]   -> 'L'
  [Yes, _, Yes, _] -> 'J'
  [_, No, _, No]   -> 'J'
  [Yes, Yes, _, _] -> '\|'
  [_, _, No, No]   -> '\|'
  [_, _, Yes, Yes] -> '-'
  [No, No, _, _]   -> '-'
  _                -> '.'
  
getSimpleTrace :: Input -> (Int, Int) -> IO Char
getSimpleTrace grid (i, j) = do
  top <- getAt (i - 1, j) grid
  bottom <- getAt (i + 1, j) grid
  left <- getAt (i, j - 1) grid
  right <- getAt (i, j + 1) grid
  let connections = getConnectedDirections [top, bottom, left, right]
  return (getValue connections)
```

With that, we can simply fill the grid by iterating through each tile. If the tile is a '.' we see if we can deduce its shape, and if so we modify it.

Deducing one trace might make it so we can deduce one of its neighbours. I could go about that in a smart way (for example having some kind of queue of traces that need to be checked, where I add the '.' neighbours each type I find a shape). But I'm simply going to find a fixed point, aka a state where one pass doesn't change anything.

And to do that, I'm simply going to use an [IORef](https://hackage.haskell.org/package/base-4.21.0.0/docs/Data-IORef.html) as a "modified" flag for each pass (I wasn't kidding when I said I was simply going to do clunky imperative programming in Haskell today! :p Sorry if it's not the most elegant, but I kind of wanted to play around with IO monads for a while now).

```hs
fillGrid :: (Input -> (Int, Int) -> IO Char) -> Input -> IO ()
fillGrid getTrace grid = do
  modified <- newIORef True
  whileM $ do
    writeIORef modified False
    it <- getAssocs grid
    for_ it $ \(p, c) -> do
      when (c == '.') $ do
        trace <- getTrace grid p
        when (trace /= c) $ writeIORef modified True
        writeArray grid p trace
    readIORef modified
```

Now that the grid is filled, we can just compute the printing time by following the instructions: each type of trace has a base printing time to which we add its row number and 1000 times its column number:

```hs
getPrintingTime :: Char -> Int
getPrintingTime '\|' = 2
getPrintingTime '-' = 3
getPrintingTime 'F' = 5
getPrintingTime '7' = 7
getPrintingTime 'L' = 11
getPrintingTime 'J' = 13
getPrintingTime _   = 0

getPositionFactor :: (Int, Int) -> Int
getPositionFactor (i, j) = 1 + i + 1000 * j

getTotalPrintingTime :: Input -> IO Int
getTotalPrintingTime grid = do
  tiles <- getAssocs grid
  return $ sum . map (\(p, c) -> getPositionFactor p * getPrintingTime c) $ tiles

partOne :: Input -> IO Output
partOne grid = do
  fillGrid getSimpleTrace grid
  getTotalPrintingTime grid
```

## Part two

Now, all of that is really nice but... I still haven't fixed the board, have I?

The thing is, the traces are supposed to form a single closed loop. So, we need to find the shapes of each '.' so that it forms a path that goes through every tile exactly once. No more, no less... Oh, and that path needs to loop too...

Such path is called a [hamiltonian cycle](https://en.wikipedia.org/wiki/Hamiltonian_path). [Finding one](https://en.wikipedia.org/wiki/Hamiltonian_path_problem) is [NP-Complete](https://en.wikipedia.org/wiki/NP-completeness), which basically means that there is no polynomial-time algorithm for solving it (i.e: we're screwed)

My first try was to try and solve it anyway even with a slow algorithm (after all, maybe we're dealing with a nice input here). What I did (and for which I've long deleted the code, sorry \[it was an ugly mess anyway\]) was simple backtracking algorithm:

- I start at the top left corner, which I know has to be a 'F', and I follow along the wire going eastbound first.
- If the current tile doesn't make sense, I write the path I was taking as a wrong one, and I backtrace to the previous tile
  - Looping back without going through every tile first is a wrong path
  - Getting on a tile from an impossible direction is a wrong path (e.g falling onto an 'F' tile while going eastbound)
  - Obstruction tiles are obviously wrong tiles
- If the current tile I'm at is a known tile, I follow along, changing my direction depending on the shape (for example, if I'm going eastbound and I fall onto a '7' tile, then I now go southbound)
- If the current tile is a '.', I first see if I can deduce it's shape, in which case I write it down as this shape, otherwise I look at each possible shape (for example, if I was going southbound to get here, then this tile can be either '\|', 'L' or 'J'). For each possible shape:
  - I write the current tile as this shape, and I move on to the next tile.
  - If the path that I get with this shape is a right path I can stop here: I found the answer
- If none of the shapes gave me a right path, then I put back a '.' tile and I backtrack to the previous one.

This backtracking algorithm is kind of one of the best things I could do, but it is *REALLY SLOW* (in fact, as I am writing this, I have been running it for more than 24 hours without it finding any answer. It works on the examples though :3c)

To give you an idea: in the worst case scenario, for each '.' tile I am trying 3 different shape. The number of possible combination of shapes is therefore 3^n where n is the number of '.' tiles. So this algorithm should be O(3^n) at worst.

After filling the grid with deductible tiles, I still have 1986 '.' in my grid. So, I am trying at worst 3^1986, which is a meager `365436458342642741288930498852210953181812904795157258558834065579493880522176808858992493964456200965469136575241293972169037356477850608589437690709188891224867311515081360423103229077654595611913675936746490320010623153631248843095979885908878335904457144526368027260759697799802850365812248416813181034007280762770707150002505897064214637239807550446275286848498096288193470907986680689645980998571249396194929955241545466819686647488378410056071575290781868867881798451344150548172061695960249135367612399824861037262857907648585869576667575972795968881339410408982269557931059543814996462396770036054269953937831031726397149148278516293131557143232229709555859500251184138713683147150737575732382560973446325037107902049459183632094964218166830091435273942136523560859348971358989236594523459257864294213959564293574955774562443608552423284113421796387775361608558018657722993988451476010881542684867993146183083085664548967900480156534373129`. Not much eh :3c

Obviously, I was going to have to do better. Problem, the wikipedia page didn't give me anything that seemed actually reasonable either:
- Dynamic Programming might give me a O(n^2 2^n) solution, so only `27639480565050864242315941044630179264238826851241597015033670483503662018547005752149541743723259056318694457673558317390008745220704464025810746772870415205124654947936042085546672360923571290387603034576443004926920690017836328096164064016156203092445532458784051558388926532713686725760128221413482561061214943490043048093437668118984094205373006697624882250929163011123143456245960188344703719501232482844924717455500903078027208830000261594726231075539483358440257706921585088999453040486206389036953152652931507296316599731468397928823583684429120769436774350225235178545479496512878078684240543744` iterations (that's better for sure, but heck no)
- A Monte Carlo algorithm (which I kind of dig) would be a O(1.657ˆn), maybe reducible to O(1.415^n) if I find the input to be a bipartite graph (which I doubt it is, but idk), which would be in the latter case around `2.525163845299092e+299`, so something around `252516384529909200000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000`. Better still, but way too high.
- Backtracking could maybe be improved to O(1.251^n), so only `1.4223846312399856e+193` (I don't have to exand it, you get the idea: way too high)

So, obviously, trying to find a better algorithm might help for sure, but it wouldn't be sufficient.

If I can't improve the algorithm, maybe I can at least play on `n`: having less '.' means less iterations. Part 2 added a new constraint to our tiles: we need to be able
to form a single closed loop going through every tile.

This means that there is one new case where we might deduce the shape: if there is one connected neighbour, one blocked neighbour, and two unknown neighbours.

Consider the following:

```
?|#
#..
?.#
```

The middle tile is undecidable according to part 1, because it could either be a 'L' or a '\|'.

Now, let's zoom out a little bit:

```
?F-[----]-7
?|#[....]|
#..[....]|
?.#[....]|
?L-[----]J
```

(Here `[...]` means that there are more unknown tiles and `[---]` means that there are more known and connected tiles, but the important thing is that the `F`, `7`, `J` and `L` are all connected by a continuous wire of known tiles)

Then, we know that the middle tile cannot be a '\|'. If it were, then the bottom one would have to connect the `L` to the middle tile, closing the loop and leaving the right tile untouched:

```
#F-[----]-7
#|#[....]|
#|.[....]|
#|#[....]|
#L-[----]J
```

Ergo: we could consider the bottom tile as blocked, meaning that we're in a 'left and bottom are blocked' configuration, giving us the `L` shape.

Considering that there are either 0, 1 or 2 neighbours written as connected, and the same amount written as blocked (more than that would be an ill-formed input as each tile is connected to exactly two of its neighbours), and considering that we're already covering the case with 2 connected of 2 blocked neighbours, we only have to deal with the following cases:
- 4 unknown neighbours: we basically can't find anything more
- 3 unknown neighbours and 1 blocked: we basically can't find anything more
- 3 unknown neighbours and 1 connected: we could eliminate one neighbour from the connected ones using the `follow the wire` technique, but then we wouldn't be able to do more: we'd have 2 unknown neighbours, 1 blocked and 1 connected, but following the wire through the connected neighbour would just make us fall onto the blocked tile.
- 2 unknown neighbours, 1 blocked and 1 connected: we may find the shaped using the `follow the wire` technique.

So, that last case is the only one we can work with here. What I decided to do for now is to just add this `follow the wire` technique to the deducing function:

First of all, following the wire is just moving around with a direction, changing it when encountering a corner-shaped trace, until we arrive at a '.'
```hs
getNextStep :: (Int, Int) -> Char -> (Int, Int)
getNextStep (i, j) c
  | c `elem` "FJ" = (-j, -i)
  | c `elem` "L7" = (j, i)
  | otherwise = (i, j)

followWire :: Input -> (Int, Int) -> (Int, Int) -> IO (Int, Int)
followWire grid pos@(i, j) dir = do
  c <- readArray grid pos
  if c == '.'
    then return pos
    else let (di, dj) = getNextStep dir c in followWire grid (i + di, j + dj) (di, dj)
```

Then, when trying to deduce a shape:
- If it can be deduced already, there's nothing more to do
- Otherwise, if there is no more that 2 unknown neighbours (there can't be less, otherwise we would haved been able to deduce the shape), we follow the wire:
  - If following the wire leads us to one of the neighbours, we consider it blocked and we deduce the shape
  
```hs
getLoopTrace :: Input -> (Int, Int) -> IO Char
getLoopTrace grid (i, j) = do
  top <- getAt (i - 1, j) grid
  bottom <- getAt (i + 1, j) grid
  left <- getAt (i, j - 1) grid
  right <- getAt (i, j + 1) grid
  let connections = getConnectedDirections [top, bottom, left, right]
  let value = getValue connections
  if value /= '.' || length (filter (== Unknown) connections) >= 3
    then return value
    else do
      let dirs = zip [(-1, 0), (1, 0), (0, -1), (0, 1)] connections
      let dir@(di, dj) = fst $ findJust ((== Yes) . snd) dirs
      (i', j') <- followWire grid (i + di, j + dj) dir
      let connections' = map (\((di', dj'), con) -> if (i + di', j + dj') == (i', j') then No else con) dirs
      return (getValue connections')
```


Now, let's see how that reduces our number of unknown tiles:

```
➜  Advent-Of-Code git:(main) ✗ fgrep -o '.' res | wc -l
       0
```

...

Well, obviously... :3


Now, before you start believing I just found a solution to a NP problem: no, I didn't (yet :3c)

This is not a general solution, out input is just really nice.

For example, this doesn't solve this simple input:

```
F-...-7
|#..##|
L-...-J
```

```
➜  Advent-Of-Code git:(main) ✗ cabal run AOC2026 09 print sorry_mate
Day 09:
Part 1:
F-..--7
|#..##|
L-..--J
Part 2:
F-..--7
|#..##|
L-..--J
    Part print: 243.1 μs
Total:
    1.032 ms
``` 

A solution does exist for that input:
```
F-7F--7
|#LJ##|
L-----J
```

But a general algorithm for finding it with any input would be really slow (we discussed that earlier, I hope you followed! :3)

Now, let's finally solve this mess:

```hs
partTwo :: Input -> IO Output
partTwo grid = do
  fillGrid getLoopTrace grid
  getTotalPrintingTime grid
```

## Epilogue

Not only I still don't like ice cream, but I also have a headache now. The elves should really be more careful about not getting NP-Complete problems all the time! :p
