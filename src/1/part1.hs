module Main (main) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))

freqMap :: [Int] -> Map Int Int
freqMap ids = Map.fromListWith (+) [(x, 1) | x <- ids]

findAnswer :: [Int] -> Int
findAnswer = product . take 3 . map fst . sortOn (Down . snd) . Map.toList . freqMap

main :: IO ()
main = do
  contents <- getContents
  let input = map read $ lines contents
  print $ findAnswer input
