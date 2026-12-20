module Day12.Main (day12) where

import AOC (submit)
import AOC.Utils
import Algorithm.Search (bfs, dijkstraAssoc)
import Data.Bifunctor
import Data.List.Split (splitOn)
import Data.Map (Map, findWithDefault, fromList, keys, (!))
import qualified Data.Map as Map
import Data.Maybe
import qualified Data.Set as Set

data Room = Room {recursive :: Map (Int, Int) Char, mundane :: Map (Int, Int) Char} deriving (Show)

type Input = Map Char Room

type Output = Int

data Direction = Left' | Right' | Top | Bottom deriving (Show, Eq, Ord)

reverseDir :: Direction -> Direction
reverseDir Left' = Right'
reverseDir Top = Bottom
reverseDir Right' = Left'
reverseDir Bottom = Top

type CostMap = Map (Direction, Direction) (Maybe Int)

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
        isWalkable pos = (== '.') $ findWithDefault '#' pos r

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
            currentCosts = costs ! (m ! pos)
            nexts =
              filter ((/= dir) . fst) $
                filter
                  ((`Map.member` m) . snd)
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

partOne :: Input -> Output
partOne rooms = fromJust $ recursivePathLen (rooms ! 'T') recursiveCosts ! (Left', Right')
  where
    mundaneCosts = Map.map mundanePathLen rooms
    recursiveCosts = iterate (\x -> Map.map (`recursivePathLen` x) rooms) mundaneCosts !! 8

partTwo :: Input -> String
partTwo = const "Merry Christmas <3"

day12 :: String -> String -> IO ()
day12 "parse" = print . parseInput
day12 "one" = print . partOne . parseInput
day12 "two" = print . partTwo . parseInput
day12 "sone" = submit 2026 12 1 . show . partOne . parseInput
day12 "stwo" = submit 2026 12 2 . show . partTwo . parseInput
day12 _ = error "Undefined part"
