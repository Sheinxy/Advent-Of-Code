module Day03.Main (day03) where

import           AOC           (submit)
import           AOC.Utils     (getOrderedPairs, index2D)
import           Data.Function (on)
import           Data.List     (groupBy)
import           Data.Set      (Set, fromList, member)

type Input = [(Int, Int)]

type Output = Int

parseInput :: String -> Input
parseInput = map fst . filter ((==) '#' . snd) . index2D . lines

-- From the top left and top right corners of a square, get all the corners
getSquareOtherCorners :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
getSquareOtherCorners (i1, j1) (i2, j2) = [(i1 + dj, j1 - di), (i2 + dj, j2 - di)]
  where
    di = i2 - i1
    dj = j2 - j1

isValidSquare :: Set (Int, Int) -> ((Int, Int), (Int, Int)) -> Bool
isValidSquare input = all (`member` input) . uncurry getSquareOtherCorners

partOne :: Input -> Output
partOne input = length (concatMap (filter (isValidSquare inputSet) . getOrderedPairs) rows)
  where
    inputSet = fromList input
    rows = groupBy ((==) `on` fst) input

partTwo :: Input -> Output
partTwo input = (length . filter (isValidSquare inputSet) . getOrderedPairs $ input) `div` 2
  where
    inputSet = fromList input

day03 :: String -> String -> IO ()
day03 "parse" = print . parseInput
day03 "one"   = print . partOne . parseInput
day03 "two"   = print . partTwo . parseInput
day03 "sone"  = submit 2026 3 1 . show . partOne . parseInput
day03 "stwo"  = submit 2026 3 2 . show . partTwo . parseInput
day03 _       = error "Undefined part"
