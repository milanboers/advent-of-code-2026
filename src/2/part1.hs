module Main (main) where

import Data.List (elemIndex)
import Data.Maybe (fromJust)

waypoints :: String
waypoints = "roygbv"

waypointsLength :: Int
waypointsLength = length waypoints

distance :: Int -> Int -> Int
distance p idx = case (idx - p) `mod` waypointsLength of
  0 -> waypointsLength
  n -> n

steps :: Int -> [Int] -> Int
steps _ [] = 0
steps p (idx : idxs) = distance p idx + steps idx idxs

findAnswer :: String -> Int
findAnswer xs = steps 0 (indices xs)
  where
    indices = map (fromJust . (`elemIndex` waypoints))

main :: IO ()
main = do
  contents <- getLine
  print $ findAnswer contents
