module Day05.Main (day05) where

import AOC (submit)
import AOC.Utils (combinationsTo)
import Data.Function ((&))
import Data.List (nub)
import Data.List.Split (splitOn)
import Data.Set hiding (filter, foldl, foldr, map)
import Data.Text (pack, replace, unpack)
import Numeric (showOct)

type Input = [Operation]

type Output = Int

type Operation = (Int -> Int)

getOperation :: String -> Operation
getOperation ('[' : "oct]") = read . (`showOct` "")
getOperation ('[' : "bksp]") = (`div` 10)
getOperation ('[' : '*' : num) = (* read (init num))
getOperation ('[' : '/' : num) = (`div` read (init num))
getOperation ('[' : xs)
  | '-' `elem` xs = let [a, b] = map pack $ splitOn "->" (init xs) in read . unpack . replace a b . pack . show
  | otherwise = \x -> x * 10 + read (init xs)
getOperation _ = error "Unsupported operation"

parseInput :: String -> Input
parseInput = map getOperation . splitOn " "

partOne :: Input -> Output
partOne = sum . nub . map (foldl (&) 0) . combinationsTo 3

partTwo :: Input -> Int
partTwo input = sum . toList $ dfs 0 (singleton 0)
  where
    dfs n seen = foldr dfs seen' nexts
      where
        nexts = filter (`notMember` seen) . filter (< 10000) $ map ($ n) input
        seen' = foldr insert seen nexts

day05 :: String -> String -> IO ()
day05 "one" = print . partOne . parseInput
day05 "two" = print . partTwo . parseInput
day05 "sone" = submit 2026 5 1 . show . partOne . parseInput
day05 "stwo" = submit 2026 5 2 . show . partTwo . parseInput
day05 _ = error "Undefined part"
