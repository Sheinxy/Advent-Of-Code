# Final Chapter: Santa's workshop

## Hi, I'm the delivery boy!

Final stop: Santa's workshop. I've been tasked with delivering everything to the receiving departement, which is at the back of the workshop.

Problem: I don't know where it is.

Solution: I've been handed a map.

Problem: Santa's workshop isn't a normal workshop. It uses weird space-warping technology to be huge, like really huge.

The map I've been handed describes room in the following format:

```
Room "T":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##
```

Basically, each room has a unique name (one single character), and two schematics:
- A recursive mode, which describes a room as an assembly of multiple other rooms
- A mundane mode, which is the smallest building block to assemble rooms with the mundane mode.

I'm going to represent each mode as a mapping between a position and a char:
- For mundane mode, the char is the type of tile at that position
- For recursive mode, its the room that should be expanded at that position

```hs
data Room = Room {recursive :: Map (Int, Int) Char, mundane :: Map (Int, Int) Char} deriving (Show)

type Input = Map Char Room

parseInput :: String -> Input
parseInput = fromList . parseRooms . splitOn "\n\n"
  where
    parseRooms [] = []
    parseRooms (name : recursiveMap : mundaneMap : xs) = room : parseRooms xs'
      where
        xs' = dropWhile null xs
        room =
          ( dropWhile (== '\n') name !! 6,
            Room
              (fromList . index2D $ lines recursiveMap)
              (fromList . index2D $ lines mundaneMap)
          )
    parseRooms _ = error "Expecting three parts to describe a room"
```

Now, I want to find the shortest path to go from the left side of room T to its right side. The thing being that
we have 8 recursive modes expansions before expanding to the more basic mundane mode.

Trying to expand the final map would be really costly, so that's out of the question.
However, doing a shortest-path search on the non-expanded grid isn't that costly, the real problem is knowing
how costly going from one tile to another is.

That is actually not that hard, let's focus on the no recursive expansion as an example, any other expansion afterwards would follow the same principle:

```
Room "T":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##
```

Here, knowing how costly it is to go from the first 'T' (in the first column) to the second 'T' (in the second column)
is simply knowing how costly it is to traverse room 'T' from left to right.

Similarly, if we get to that second 'T', we're now on its left side. If we want to go to the upper '9', it's just the cost of going from the left side of the mundane 'T' to its top side. Going to the upper '2' afterwards is simply getting the mundane cost of room '9' to go from its bottom side to its top side.

Getting the cost to traverse a room in recursive mode from one side to another is simply just running a bunch of [breadth-first searches](https://en.wikipedia.org/wiki/Breadth-first_search) with its different starting and ending openings (there are only four of them, one on each side):

```hs
data Direction = Left' | Right' | Top | Bottom deriving (Show, Eq, Ord)

type CostMap = Map (Direction, Direction) (Maybe Int)

mundanePathLen :: Room -> CostMap
mundanePathLen room = fromList pathLens
  where
    m = mundane room
    (maxI, maxJ) = (maximum . map fst . keys $ m, maximum . map snd . keys $ m)
    -- There is only a single opening along its fours outer walls, always in the middle of each wall.
    dirs =
      [ (Left', (maxI `div` 2, 0)),
        (Right', (maxI `div` 2, maxJ)),
        (Top, (0, maxJ `div` 2)),
        (Bottom, (maxI, maxJ `div` 2))
      ]
    -- Could be improved as path a -> b is the same as b -> a in reverse, no need to compute it twice.
    paths = [(a, b) | a <- dirs, b <- dirs, a /= b]
    pathLens = map (\((d1, p1), (d2, p2)) -> ((d1, d2), length <$> getPathTo p2 p1)) paths
    getPathTo p = bfs neighbours (== p)
      where
        neighbours (i, j) = filter isWalkable [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]
        isWalkable pos = (== '.') $ findWithDefault '#' pos m
```

Now, this idea will still work if we recurse one more time. The only difference now is that in order to compute the cost for going from one tile to another, we need to do a shortest-path search for each pair of sides of the mundane mode. There are going to be a few key differences here:
- The cost from going from one tile to another is going to be more than 1. With only one recursion, it is the cost that we computed on the mundane mode. With another recursion, it is the cost that will be computed in recursion mode with the costs computed in mundane mode. And so on, and so forth.
- In recursive mode, there is more than one starting tile on each edge: we need to search for every starting tile on every edge.
- In recursive mode, ending on a side tile isn't enough, we need to end on the right edge of a side tile, meaning that we have one last traversal to do. For example, if we're checking how to go from the left side to the right side, getting to a room on the right side isn't all: we need to traverse that room to get on its right side.

Computing a shortest path with costs can be done using [dijkstra's algorithm](https://en.wikipedia.org/wiki/Dijkstra%27s_algorithm), which can be found in the [search-algorithm library](https://hackage-content.haskell.org/package/search-algorithms-0.3.5/docs/Algorithm-Search.html#v:dijkstraAssoc)

I'm using the assoc version to compute the next state and its cost at the same time.

I'm not going to explain every line of code in detail (it's a bit of a mess, and I can't be bothered with making it cleaner), but here's the jist of it:
- For each possible pair of edges (a, b), I run multiple dijkstras: one for each tile of edge a and I want to get on the tiles of edge b.
- We I go from a tile to another, I need to mind two things:
  1. I leave the current tile, meaning that I have 1 more step to do to get there
  2. If I go from Left to Right, then I am now on the Left edge of the next tile.
- If I'm on the target edge, I should try to traverse the room one more time to get to the complete edge of the room. In that case, there is no need to add 1 to the cost.
- The shortest path to go from one edge of the room to the other one will be the shortest cost we get when running dijkstra on every tile on the starting edge.

```hs
recursivePathLen :: Room -> Map Char CostMap -> CostMap
recursivePathLen room costs = fromList pathLens
  where
    r = recursive room
    ks = keys r
    (maxI, maxJ) = (maximum . map fst $ ks, maximum . map snd $ ks)
    dirs =
      [ (Left', Set.fromList . filter ((== 0) . snd) $ ks),
        (Right', Set.fromList . filter ((== maxJ) . snd) $ ks),
        (Top, Set.fromList . filter ((== 0) . fst) $ ks),
        (Bottom, Set.fromList . filter ((== maxI) . fst) $ ks)
      ]
    -- Could be improved as path a -> b is the same as b -> a in reverse, no need to compute it twice.
    paths = [(a, b) | a <- dirs, b <- dirs, a /= b]
    pathLens = map (\((d1, p1), (d2, p2)) -> ((d1, d2), getPathTo d1 d2 p2 p1)) paths
    getPathTo startDir endDir ends =
      safeOnList minimum
        . catMaybes
        . Set.toList
        . Set.map (\x -> fst <$> dijkstraAssoc neighbours isEnd (startDir, x))
      where
        isEnd (d, p) = d == endDir && p `Set.member` ends
        neighbours (dir, pos@(i, j))
          | pos `Set.notMember` ends = withCost
          | otherwise = withCost'
          where
            currentCosts = costs ! (r ! pos)
            nexts =
              filter ((/= dir) . fst) $
                filter
                  ((`Map.member` r) . snd)
                  [(Bottom, (i + 1, j)), (Top, (i - 1, j)), (Right', (i, j + 1)), (Left', (i, j - 1))]
            withCost =
              map (second ((+ 1) . fromJust))
                . filter (isJust . snd)
                $ map (\(d, p) -> ((reverseDir d, p), currentCosts ! (dir, d))) nexts
            -- Edge-case: when we're on one of the ending rooms we need to move to the edge of that room
            lastNext = (endDir, pos)
            lastState = (lastNext, currentCosts ! (dir, endDir))
            withCost' = case snd lastState of
              Nothing -> withCost
              _ -> second fromJust lastState : withCost
```

Now, we can just iterate this computation and update the costs 8 times before computing it once more to get our answer:
```hs
partOne :: Input -> Output
partOne rooms = fromJust $ recursivePathLen (rooms ! 'T') recursiveCosts ! (Left', Right')
  where
    mundaneCosts = Map.map mundanePathLen rooms
    recursiveCosts = iterate (\x -> Map.map (`recursivePathLen` x) rooms) mundaneCosts !! 8
```

The runtime isn't really fast (about 2.4 seconds). I could divide it by 2 by simply only computing half the edges-pairs (as the path cost is reflexive, going from Left to Right is the same length as going from Right to Left), but I can't be bothered with that :p

## Epilogue

Now that I'm finally able to find my way through the workshop, everything seems way simpler.

I walk through the different rooms, seeing elves hard at work, but running short on supplies: we arrived at the right time.

Arriving at the back of the workshop, I can finally accomplish my goal: delivering the supplies. The elves quickly thank me, and get back to work.

I feel a sense of relief: Christmas is saved once again, and I still have a few days to enjoy my vacations. I wonder if there are good hotels in the north pole... :3

# Author's notes

## Thanks

Hi! Sheinxy here!

Thank you for reading all these write-ups. I hope you had as much fun reading them that I had solving the puzzles and writing these!

This year felt a bit (way) harder than last year, I didn't even finish on time (today's december 20th D:). But it may also be due to the fact that I way busier and had less free time and I finally arrived to a point where I need sleep to survive (sorry guys, I no longer am part of the night owls insomniacs...)

Now's the part where I ramble about myself and whatnot, so you can stop here if you don't care :p

## Nostalgia

The day that I am writing this final write-up feels a bit nostalgic to me. It marks the 10 year anniversary of when I learned C# all by myself (with online courses) for fun during Christmas vacations. It feels so long ago, and at the same time it feels like it was just yesterday. It's often what I consider one of the turning points in my life: would I have studied computer science if I haven't done that? Would I have been doing the Advent of Code every year? What would my life be now without it? I don't know, and wondering what could have been is always entertaining to some extent :3c

Now, there something that makes me even more nostalgic for that time of fun and learning, and I kind of felt the need to rant about it here...

## The big rant about LLMs (I'm sorry, I had to get this out of my system)

I haven't used LLMs at all during this advent of code. I wrote all the code by myself, found solutions to the problems all by myself, looked up different functions and libraries all by myself, and wrote all these write-ups all by myself.

Sure, maybe this sometimes led to clunky code, unoptimized solutions. Sure, my writeups often have poor syntax, typos and broken english.

Sure, I would have probably been faster using LLMs.

Sure... But it wouldn't have been me. The code that you can find here. The write-ups. The solutions. The ideas. They're all me. They all reflect me. How can I grow as a person what I create isn't a reflexion of myself?

In the past years, I sometimes used LLMs, mainly to re-word and reformat some write-ups. I have decided that I would no longer do that. When I write something, it's because I wanted to say it. I don't want something else to say it for me. I don't want something else to think of a solution for me: I want it to be my solution. I don't want some code to be written for me: I want it to be my code, written in my way, with my style, my quirks. I don't want some kind of "uniformisation".

Plus, what would I get from using LLMs here?
- If I use them to solve the puzzle, then why am I even trying to solve a puzzle in the first place? I might as well ask someone for the solution.
- If I use them to correct my write-up, how will I learn to better express myself?

And, if I could rant even further about LLMs, to a more global scale not just regarding the Advent of Code:

The current state of the IT world makes me sad. We're living at a time where LLMs have taken a huge place. If you look at an open source project: LLMs are heavily used in PRs, in reviews, they slowly (not that slowly) feel like they're becoming the ones "making decisions" and "solving problems". I see people online use LLMs and claim they're able to achieve so much more than they could do before.

This makes me sad for a few reasons:
- The reason I fell in love with computer science, the reason I learned C# 10 years ago, the reason I started making small games 12 years ago: I love solving problems, I love understanding the depths of how things work.
- I studied computer science thinking that I could turn this things I love doing, and I'm not too bad at doing, into what I'd do with my life. But now, if it's becoming useless to do these things, why did I make it more than just a hobby? If, at some point in the future, I am no longer allowed to work on solving things by myself, if I'm forced to basically let the word-generating machine find solutions for me, will I still be able to find joy in what I do?
- It made me realise that a lot of people actually don't really care about solving problems when they code. They code because they want to create some final product. I create something because I want to solve the problems that come with making it. I feel a bit like a weirdo now that I see that.

I guess the TL;DR here is that what I value is the journey, not the destination, and I feel like LLMs are really popular because they help shortening the journey to get to the destination. And I feel like I'm a bit alone in valuying the journey. That makes me sad.

For now, [Imma do my own thing](https://www.youtube.com/watch?v=AdaDtrcN3-4), but I'll have to admit that I'm a bit anxious about whether I'll still be able to do the things I enjoy in a few years...

I don't really know how to express all these feelings. I don't know how anyone reading this will perceive what I'm trying to say.

I'm not even trying to change anyone's mind about all of this. I guess all I'm trying to do is to say that: If anyone reading this feels similar towards the current state of the world, towards LLMs and everything, you're not alone. If what you love about coding isn't getting to a final product, but solving the problems along the way, you're not alone.

## On a more positive notes

No matter what happens in the future, I'll always be able to code, solve problems, dive deep into complex systems and understanding how they work etc. as a hobby. And I probably will never stop!

This was my seventh year doing the Advent of Code, fifth completing it, I'm still having fun, I still love computer science, I still love coding.

This year I've also worked on some personal project, mainly one [IRC client called TinIRC](https://github.com/Sheinxy/TinIRC/tree/main). It's made in Haskell, it's a TUI client, and I had a blast making it!

I've still have a few projects in mind, for example I have a NES emulator that I still need to finish. So stay tuned for more adventures in Haskell! I'm not stopping now, probably never will!

## Goodbye

Anyway, sorry for rambling about LLMs for so long, I just felt like this was the right place and the right time (after all, I always end my AoC writeups on a more personal note. This time was probably just a bit more personal than usual).

I wish everyone reading this a lovely Christmas. I love you all, take care of yourselves.

Bye! 🐈‍⬛❤️
