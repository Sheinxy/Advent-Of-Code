module Day10.Main (day10) where

import           AOC                         (submit)
import           AOC.Utils                   (index2D)
import           Algorithm.Search            (aStar, bfs)
import           Control.Parallel.Strategies (parMap, rseq)
import           Data.List                   (transpose)
import           Data.List.Split             (splitOn)
import qualified Data.Map                    as Map
import           Data.Maybe                  (fromJust)
import           Data.Set                    hiding (filter, foldr, map)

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

computeRegion :: Region -> Int
computeRegion (starts, walkable, ends) = sum . map (length . fromJust . computeRobot) $ starts
  where
    computeRobot = bfs neighbours (`elem` ends)
      where
        neighbours (i, j) = filter (`member` walkable) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]

partOne :: Input -> Output
partOne = product . map computeRegion

distancePrecompute :: Set (Int, Int) -> (Int, Int) -> Map.Map (Int, Int) Int -> Map.Map (Int, Int) Int
distancePrecompute walkable s distances = go 0 s (Map.insert s 0 distances)
  where
    go depth n m = foldr (go (depth + 1)) m' neighs
      where
        neighs = filter (`Map.notMember` m) $ neighbours n
        m' = foldr (\k -> Map.insert k (depth + 1)) m neighs
    neighbours (i, j) = filter (`member` walkable) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]

computeBroadcastedRegion :: Region -> Int
computeBroadcastedRegion (starts, walkable, ends) = fst . fromJust $ aStar move (\_ _ -> 1) heuristic isDone starts
  where
    distances = foldr (distancePrecompute walkable) Map.empty ends
    moveFrom prev next = if next `member` walkable then next else prev
    moveRobot (i, j) = map (moveFrom (i, j)) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]
    move = transpose . map moveRobot
    heuristic = maximum . map (distances Map.!)
    isDone = and . zipWith (==) ends

partTwo :: Input -> Output
partTwo = product . parMap rseq computeBroadcastedRegion

day10 :: String -> String -> IO ()
day10 "parse" = print . parseInput
day10 "one"   = print . partOne . parseInput
day10 "two"   = print . partTwo . parseInput
day10 "sone"  = submit 2026 10 1 . show . partOne . parseInput
day10 "stwo"  = submit 2026 10 2 . show . partTwo . parseInput
day10 _       = error "Undefined part"
