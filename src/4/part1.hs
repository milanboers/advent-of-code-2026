import Control.Monad (foldM)
import Data.Foldable (find)
import Data.List.Split (chunksOf)
import Data.Maybe (fromJust, isJust)

merge :: String -> String -> Maybe String
merge "" xs = Just xs
merge xs "" = Just xs
merge (x1 : xs1) (x2 : xs2) | x1 == x2 = (x1 :) <$> merge xs1 xs2
merge ('?' : xs1) (x2 : xs2) = (x2 :) <$> merge xs1 xs2
merge (x1 : xs1) ('?' : xs2) = (x1 :) <$> merge xs1 xs2
merge _ _ = Nothing

mergeAll :: [String] -> Maybe String
mergeAll = foldM merge ""

isPossible :: String -> Int -> Bool
isPossible barcode i = isJust . mergeAll . chunksOf i $ barcode

minPossible :: String -> Int
minPossible barcode = fromJust $ find (isPossible barcode) [1 ..]

findAnswer :: [String] -> Int
findAnswer = sum . map minPossible

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  print $ findAnswer input
