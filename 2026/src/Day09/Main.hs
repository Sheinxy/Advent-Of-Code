module Day09.Main (day09) where

import           AOC                 (submit)
import           AOC.Utils           (between)
import           Control.Monad       (when, (<=<))
import           Control.Monad.Extra (whileM)
import           Data.Array.IO
import           Data.Foldable       (for_)
import           Data.IORef
import           Safe                (findJust)

type Input = IOArray (Int, Int) Char

type Output = Int

data Trilean = Yes | No | Unknown deriving (Eq, Show)

parseInput :: String -> IO Input
parseInput s = newListArray ((0, 0), (height - 1, width - 1)) $ concat rows
  where
    rows = lines s
    (height, width) = (length rows, length $ head rows)

getAt :: (Int, Int) -> Input -> IO Char
getAt (i, j) grid = do
  ((minI, minJ), (maxI, maxJ)) <- getBounds grid
  if between i minI maxI && between j minJ maxJ
    then
      readArray grid (i, j)
    else
      return '#'

connectedTo :: Char -> String -> Trilean
connectedTo '.' _ = Unknown
connectedTo c e
  | c `elem` e = Yes
  | otherwise = No

getConnectedDirections :: [Char] -> [Trilean]
getConnectedDirections = zipWith ($) [(`connectedTo` "F|7"), (`connectedTo` "L|J"), (`connectedTo` "F-L"), (`connectedTo` "J-7")]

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
  [Yes, Yes, _, _] -> '|'
  [_, _, No, No]   -> '|'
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

getPrintingTime :: Char -> Int
getPrintingTime '|' = 2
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

partTwo :: Input -> IO Output
partTwo grid = do
  fillGrid getLoopTrace grid
  getTotalPrintingTime grid

printArray :: Input -> IO ()
printArray grid = do
  (_, (_, maxJ)) <- getBounds grid
  it <- getAssocs grid
  for_ it $ \(p, c) -> do
    if snd p == maxJ then putStrLn [c] else putChar c

printing :: Input -> IO ()
printing grid = do
  putStrLn "Part 1:"
  fillGrid getSimpleTrace grid
  printArray grid
  putStrLn "Part 2:"
  fillGrid getLoopTrace grid
  printArray grid

day09 :: String -> String -> IO ()
day09 "parse" = printArray <=< parseInput
day09 "one"   = print <=< partOne <=< parseInput
day09 "two"   = print <=< partTwo <=< parseInput
day09 "sone"  = submit 2026 9 1 . show <=< partOne <=< parseInput
day09 "stwo"  = submit 2026 9 2 . show <=< partTwo <=< parseInput
day09 "print" = printing <=< parseInput
day09 _       = error "Undefined part"
