{-# LANGUAGE TupleSections #-}

module Day06.Main (day06) where

import           AOC                      (submit)
import           Algebra.Graph.Undirected hiding (empty, size)
import           Algorithm.Search         (bfs)
import           Data.Bifunctor           (bimap, second)
import           Data.List                (find)
import           Data.List.Split          (splitOn)
import qualified Data.Map                 as Map
import qualified Data.Matrix              as Matrix
import           Data.Maybe               (fromJust)
import           Data.Set                 hiding (filter, foldl, foldr, map)
import           Data.Tuple.Extra         (both)
import           GHC.Real                 (Ratio ((:%)))
import           Safe                     (findJust)

type BorderMap = Map.Map Int (Int, Int)

type Input = (Graph Int, BorderMap)

type Output = Int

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
        d' = if indegree n == 2 then (-dy, dx) else d
        p' = bimap (x +) (y +) d'
        n' = find ((< 4) . indegree) . filter (`Map.notMember` m) . toList $ neighbours n g
        m' = Map.insert n p m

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

parseInput :: String -> Input
parseInput s = (g, getSquareBorders g)
  where
    getEdges x = let [k, l] = splitOn "-" x in map ((read k,) . read) (splitOn "," l)
    g = edges . concatMap getEdges $ lines s

partOne :: Input -> Output
partOne (g, borderMap) = shortestPath !! (length shortestPath `div` 2)
  where
    width = fst . maximum $ Map.elems borderMap
    center = width `div` 2
    v1 = fst . findJust ((== (center, 0)) . snd) $ Map.assocs borderMap
    v2 = fst . findJust ((== (center, width)) . snd) $ Map.assocs borderMap
    shortestPath = init . fromJust $ bfs (`neighbours` g) (== v2) v1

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

day06 :: String -> String -> IO ()
day06 "parse" = print . parseInput
day06 "one"   = print . partOne . parseInput
day06 "two"   = print . partTwo . parseInput
day06 "sone"  = submit 2026 6 1 . show . partOne . parseInput
day06 "stwo"  = submit 2026 6 2 . partTwo . parseInput
day06 _       = error "Undefined part"
