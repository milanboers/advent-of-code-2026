module Main (main) where

import Data.Foldable (maximumBy)
import Data.List (elemIndex)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Ord (comparing)

waypoints :: String
waypoints = "roygbv"

waypointsLength :: Int
waypointsLength = length waypoints

distance :: Int -> Int -> Int
distance p idx = case (idx - p) `mod` waypointsLength of
  0 -> waypointsLength
  n -> n

steps :: Int -> [(Int, Int)] -> Int
steps _ [] = 0
steps p freqs = maxD + steps maxIdx newFreqs
  where
    ds = [(idx, distance p idx) | (idx, _) <- freqs]
    (maxIdx, maxD) = maximumBy (comparing snd) ds
    newFreqs = [(idx, newF) | (idx, f) <- freqs, let newF = if idx == maxIdx then f - 1 else f, newF > 0]

findAnswer :: String -> Int
findAnswer xs = steps 0 freqs
  where
    freqs = Map.toList $ Map.fromListWith (+) [(fromJust $ elemIndex x waypoints, 1) | x <- xs]

main :: IO ()
main = do
  contents <- getLine
  print $ findAnswer contents
