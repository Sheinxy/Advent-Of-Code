# Chapter 06: Lighting the field

## I've been to an airfield on a train with no name

Today's stop is an airfield. Kind of ironic considering that the weather is keeping the planes from flying.

We're here to collect some pixie dust, which is apparently very dangerous to handle. So, I'm once again doing
something else while the elves are collecting stuff (I'm starting to wonder if I really needed to be there!)

Fortunately, some elves are installing a new lighting system on the airfield, and they seem to be in dire need of help!

## Part one

The lighting system is quite simple, it's square grid of lights, like this:

```
4--9--2
|  |  |
1--6--5
|  |  |
3--8--7
```

The elves just want to know what the ID of the light in the middle is. Quite simple isn't it? Simply just take
the idea at coordinates (width / 2, width / 2)?

**WRONG**! Because see, the instructions detailing where each light ID is is stoopid. Instead of having a nice
grid map, we just have a list of adjacency lists for each point in the grid. Even worse, the lists aren't
complete (for example, we might have 4-9 in the input, but not 9-4; after all only one is needed am I right? :))

This is what we need to work with:

```
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
```

Fortunately, we can easily build an undirected graph with that. I am using the [algebraic-graphs](https://hackage-content.haskell.org/package/algebraic-graphs-0.8/docs/Algebra-Graph-Undirected.html) library for that
(I've never used it before, but I though I could give it a try)

```hs
getEdges x = let [k, l] = splitOn "-" x in map ((read k,) . read) (splitOn "," l)
g = edges . concatMap getEdges $ lines s
```

Now, how can we go about finding the middle point? Well, there is one thing we can easily know from a point with this graph: if it is a corner, a border or just an interior point:
- If it has 2 neighbours, it is a corner
- If it has 3 neighbours, it is a border
- If it has 4 neighbours, it is an interior point
- If it have any other number of neighbours, it is a liar.

One way we could find the middle point would be to launch [BFS traversal](https://en.wikipedia.org/wiki/Breadth-first_search) from
each corner of the square, take the points that are at the middle distance for each traversal. Only one point will be
at this middle distance for each corner. This solution works fine (_In fact, this was what I originally did__),
but we go do something better and faster (_and that would make part 2 easier_).

We could create our own coordinates for the square! In fact, by only labeling the coordinates of each border point and corner, we can find the middle point with just a shortest path search (another BFS): find the shortest path between
the center point of the left edge and the center point of the right edge. That path is a straight line with the middle point at its center.

Giving coordinates for the borders is simple: we take one arbitrary corner that we label (0, 0), and we walk along the border (the vertices with less than 4 neighbours), with an initial direction which we rotate when we're at a corner (vertex of degree 2). We stop when we fall back onto our original corner.

```hs
-- From a graph representing a square grid, label each vertex on the square's border with a coordinate
getSquareBorders :: Graph Int -> BorderMap
getSquareBorders g = walkEdge (Map.singleton topLeft (0, 0)) right (1, 0) (1, 0)
  where
    topLeft = head . map fst . filter ((==) 2 . length . snd) $ adjacencyList g
    right = head . toList $ neighbours topLeft g
    degrees = Map.fromList $ map (second length) $ adjacencyList g
    indegree k = fromJust $ Map.lookup k degrees
    walkEdge m n p@(x, y) d@(dx, dy) = case n' of
      Nothing   -> m'
      Just next -> walkEdge m' next p' d'
      where
        d' = if indegree n == 2 then (-dy, dx) else d -- turning at corners, otherwise keep the same direction
        p' = bimap (x +) (y +) d' -- Next position
        n' = find ((< 4) . indegree) . filter (`Map.notMember` m) . toList $ neighbours n g -- Next node
        m' = Map.insert n p m -- Labeling current node's position
```

Now we can get our full input: a graph and the coordinates of the square's border:
```hs
type BorderMap = Map.Map Int (Int, Int)

type Input = (Graph Int, BorderMap)

type Output = Int

parseInput :: String -> Input
parseInput s = (g, getSquareBorders g)
  where
    getEdges x = let [k, l] = splitOn "-" x in map ((read k,) . read) (splitOn "," l)
    g = edges . concatMap getEdges $ lines s
```

Now, to find the middle point, we take the center of the top border and the bottom border (we could have taken left and right, we just need two opposite borders), we find the shortest path between the two (I used [search-algorithms' bfs](https://hackage-content.haskell.org/package/search-algorithms-0.3.5/docs/Algorithm-Search.html#v:bfs)), and the middle point is the shortest path's center point.

```hs
partOne :: Input -> Output
partOne (g, borderMap) = shortestPath !! (length shortestPath `div` 2)
  where
    width = fst . maximum $ Map.elems borderMap
    center = width `div` 2
    v1 = fst . findJust ((== (center, 0)) . snd) $ Map.assocs borderMap
    v2 = fst . findJust ((== (center, width)) . snd) $ Map.assocs borderMap
    shortestPath = init . fromJust $ bfs (`neighbours` g) (== v2) v1
```

## Part two

And... Of course the elves have a different coordinates system than me :)

And... Of course they want to find the coordinates of a specific point :)

What an annoyance, but it's find. After all, it's just a question of [transformation matrices](https://en.wikipedia.org/wiki/Transformation_matrix).

Basically, we can rotate, flip, and translate our cordinates, which means we need to find the following transformation matrix:

![A very confusing Matrix](https://media.githubusercontent.com/media/Sheinxy/Advent-Of-Code/refs/heads/main/2026/writeups/Day06/transformation_matrix.png)

That might look scary, but you know what the great thing is here? We don't care about the specific parts of the matrix,
we just want to find the coefficient. We don't care about getting the rotational angle, the extact translation and the exact scaling factor.

Now, the next question is: How do we find that matrix? The answer is simple, we solve an equation.

We have three points which we know the transformed coordinate of, which I am going to call (xN', yN') where N is 1, 2, and 3. We first need to find the coordinates of that point in our coordinate system.

Finding the coordinates of a point in our coordinate system is quite simple:
- If it is a border point, we already have them
- Otherwise, if it is an interior point, we can derive the coordinate by finding the path to the closest border point.

That path to the closest border point is a straight line. Then we have four possiblities:
- That point is on the top border. Then then x coordinate of the point we're looking for is the same as the border point's, and the y coordinate is the length of the path.
- That point is on the bottom border. Then x coordinate is the same, and the y coordinate is the square's width minus the length of the path.
- That point is on the left border. Then the y coordinate is the same, and the x coordinate is the path's length.
- That point is on the right border. Then the y coordinate is the same, and the x coodinate the width of the square minus the length of the path.

```hs
-- Get the coordinates of a given vertex
getPointCoordinates :: Input -> Int -> (Int, Int)
getPointCoordinates (g, borderMap) n
  | n `Map.member` borderMap = fromJust $ Map.lookup n borderMap
  | otherwise = if bx `elem` [0, width] then (bx + delta, by) else (bx, by + delta)
  where
    width = fst . maximum $ Map.elems borderMap
    pathToEdge = fromJust $ bfs (`neighbours` g) (`Map.member` borderMap) n
    pathLen = length pathToEdge
    delta = if bx == width || by == width then -pathLen else pathLen
    (bx, by) = fromJust $ Map.lookup (last pathToEdge) borderMap
```

Now, we want to find the matrix `M`, such that `MP = P'`, where `P` is `(x, y, 1)` and `P'` is `(x', y', 1)`.

If we were to write down the full system of equation, we would end up with the following clean matrix equation:

`X' = MX`, where:

`X'` is the concatenation of each `P'`
```
( x1' x2' x3' )
( y1' y2' y3' )
( 1   1   1   )
```

and `X` the concatenation of each `P`:
```
( x1 x2 x3 )
( y1 y2 y3 )
( 1  1  1  )
```

This system can easily be solved:
`M = X'X^-1` !

We can use the [matrix library](https://hackage-content.haskell.org/package/matrix-0.3.6.4/docs/Data-Matrix.html#t:Matrix) in order to compute the inverse matrix:

```hs
partTwo :: Input -> String
partTwo input = show x2026' ++ "," ++ show y2026'
  where
    (x1, y1) = both toRational $ getPointCoordinates input 1
    (x2, y2) = both toRational $ getPointCoordinates input 2
    (x3, y3) = both toRational $ getPointCoordinates input 3
    (x2026, y2026) = both toRational $ getPointCoordinates input 2026
    (x1', y1') = (47, 30)
    (x2', y2') = (29, 59)
    (x3', y3') = (56, 35)
    originalPosMatrix = case Matrix.inverse $ Matrix.fromList 3 3 [x1, x2, x3, y1, y2, y3, 1, 1, 1] of
      Left _  -> error "No inverse"
      Right m -> m
    transitionMatrix = Matrix.multStd (Matrix.fromList 3 3 [x1', x2', x3', y1', y2', y3', 1, 1, 1]) originalPosMatrix
    (x2026', y2026') = case Matrix.toList $ Matrix.multStd transitionMatrix (Matrix.fromList 3 1 [x2026, y2026, 1]) of
      [x :% 1, y :% 1, 1 :% 1] -> both fromIntegral (x, y) :: (Int, Int)
      _ -> error "Non-integer coordinates, that is not valid"
```

This might be a bit much to read, so let me [break it down for you](https://www.youtube.com/watch?v=cQSPgIlI3pQ):

This part is just getting the coordinates of all of our points. The first four are the coordinates in our coordinate system for points 1, 2, 3 and 2026 (the one we really want to find)
and the next three are the coordinates of 1, 2 and 3 in the target system.
```hs
    (x1, y1) = both toRational $ getPointCoordinates input 1
    (x2, y2) = both toRational $ getPointCoordinates input 2
    (x3, y3) = both toRational $ getPointCoordinates input 3
    (x2026, y2026) = both toRational $ getPointCoordinates input 2026
    (x1', y1') = (47, 30)
    (x2', y2') = (29, 59)
    (x3', y3') = (56, 35)
```

Next we get the inverse of our matrix `X` (`X^-1`):

```hs
originalPosMatrix = case Matrix.inverse $ Matrix.fromList 3 3 [x1, x2, x3, y1, y2, y3, 1, 1, 1] of
  Left _  -> error "No inverse"
  Right m -> m
```

And we multiply this by our target matrix `X'` to get our transformation matrix `M`:
```hs
transitionMatrix = Matrix.multStd (Matrix.fromList 3 3 [x1', x2', x3', y1', y2', y3', 1, 1, 1]) originalPosMatrix
```

Now, we can just compute `MP` with `P` our coordinates of point 2026 (and 1 as the third coordinate, we're dealing with translations here!) to get the coordinates in the elves' system.

```hs
(x2026', y2026') = case Matrix.toList $ Matrix.multStd transitionMatrix (Matrix.fromList 3 1 [x2026, y2026, 1]) of
  [x :% 1, y :% 1, 1 :% 1] -> both fromIntegral (x, y) :: (Int, Int)
  _ -> error "Non-integer coordinates, that is not valid"
```

_I'm getting the output as a string instead of an (Int, Int) because I need to submit it without the parenthesis..._

## Chapter Epilogue

I love maths. :)
