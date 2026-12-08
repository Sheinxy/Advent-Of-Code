{-# LANGUAGE LambdaCase #-}

module Day07.Main (day07) where

import           AOC                   (submit)
import           Control.Monad         (when, (<=<))
import           Data.Bifunctor        (bimap)
import           Data.Foldable         (for_)
import           Data.Function.Memoize (memoFix)
import           Data.Functor          ((<&>))
import           Data.List             (intercalate, nub)
import           Data.List.Extra       (groupSort)
import           Data.Map              hiding (filter, map)
import qualified Data.Map              as Map (lookup)
import           Data.Maybe            (fromJust)
import           Data.SBV
import           Day07.Parser
import           GHC.Data.Maybe        (firstJusts)
import           GHC.Real              (Ratio ((:%)))

type Input = Map String [Position]

type Output = String

parseInput :: String -> Input
parseInput = fromList . groupSort . map parsePosition . lines

getCoordinates :: Input -> String -> Maybe (Int, Int)
getCoordinates instructions = memoFix go
  where
    go f l = case Data.Map.lookup l instructions of
      Nothing -> Nothing
      Just ps -> firstJusts $ map get ps
      where
        get (Absolute p) = Just p
        get (Relative (dx, dy) l') = f l' <&> bimap (dx +) (dy +)
        get (Between l1 l2) = do
          (x1, y1) <- f l1
          (x2, y2) <- f l2
          return ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

partOne :: Input -> Output
partOne instructions = case getCoordinates instructions "SHOVEL" of
  Nothing     -> error "SHOVEL not found or dependent on an unknown label"
  Just (x, y) -> show x ++ "," ++ show y

satSolve :: [String] -> [(String, [Position])] -> IO SatResult
satSolve nodes constrains = sat $ do
  xs <- sReals (map ('x' :) nodes)
  ys <- sReals (map ('y' :) nodes)

  let xMap = fromList $ zip nodes xs
  let yMap = fromList $ zip nodes ys
  for_ constrains $ \(k, cs) -> do
    let xk = fromJust $ Map.lookup k xMap
    let yk = fromJust $ Map.lookup k yMap
    for_ cs $ \case
      Absolute (x, y) -> do
        constrain $ xk .== fromIntegral x
        constrain $ yk .== fromIntegral y
      Relative (dx, dy) n -> do
        let xn = fromJust $ Map.lookup n xMap
        let yn = fromJust $ Map.lookup n yMap
        constrain $ xk .== xn + fromIntegral dx
        constrain $ yk .== yn + fromIntegral dy
      Between n1 n2 -> do
        let xn1 = fromJust $ Map.lookup n1 xMap
        let yn1 = fromJust $ Map.lookup n1 yMap
        let xn2 = fromJust $ Map.lookup n2 xMap
        let yn2 = fromJust $ Map.lookup n2 yMap
        constrain $ 2 * xk .== xn1 + xn2
        constrain $ 2 * yk .== yn1 + yn2

getDependance :: Position -> [String]
getDependance (Absolute _)    = []
getDependance (Relative _ p)  = [p]
getDependance (Between p1 p2) = [p1, p2]

partTwo :: Input -> IO String
partTwo instructions = do
  res <- satSolve nodes positions
  let x = toRational $ fromJust ("xX" `getModelValue` res :: Maybe AlgReal)
  let y = toRational $ fromJust ("yX" `getModelValue` res :: Maybe AlgReal)
  case (x, y) of
    (xi :% 1, yi :% 1) -> return (show xi ++ "," ++ show yi)
    _                  -> error "Non integer result"
  where
    positions = assocs instructions
    nodes = nub $ map fst positions ++ concatMap (concatMap getDependance . snd) positions

printGraph :: Input -> IO ()
printGraph instructions = do
  putStrLn "graph {"
  for_ (assocs instructions) $ \(k, e) -> do
    putStrLn (k ++ getAssocs e ++ ";")
    when (any isAbsolute e) $ putStrLn (k ++ " [style = filled, fillcolor = blue];")
  putStrLn "SHOVEL [style = filled, fillcolor = red];"
  putStrLn "X [style = filled, fillcolor = green];"
  putStrLn "}"
  where
    getAssocs xs = case intercalate "," $ concatMap getDependance xs of
      [] -> ""
      r  -> " -- " ++ r
    isAbsolute (Absolute _) = True
    isAbsolute _            = False

day07 :: String -> String -> IO ()
day07 "parse" = print . parseInput
day07 "one"   = print . partOne . parseInput
day07 "two"   = print <=< partTwo . parseInput
day07 "print" = printGraph . parseInput
day07 "sone"  = submit 2026 7 1 . partOne . parseInput
day07 "stwo"  = submit 2026 7 2 <=< partTwo . parseInput
day07 _       = error "Undefined part"
