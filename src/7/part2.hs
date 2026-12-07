import Data.List (elemIndex)
import Data.List.Split (splitOn)
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Numeric.LinearAlgebra (Matrix, linearSolveLS)
import Numeric.LinearAlgebra.HMatrix qualified as HMatrix

data Instruction
  = At (Int, Int)
  | From String (Int, Int)
  | Between String String
  deriving (Show, Eq)

labels :: Instruction -> Set String
labels (From x _) = Set.singleton x
labels (Between x y) = Set.fromList [x, y]
labels _ = Set.empty

toMatrixRows :: [String] -> [(String, Instruction)] -> [[Double]]
toMatrixRows _ [] = []
toMatrixRows cols ((var, ins) : inss) =
  (vals ++ pad ++ [fromIntegral rhsX])
    : (pad ++ vals ++ [fromIntegral rhsY])
    : toMatrixRows cols inss
  where
    pad = replicate (length vals) 0
    (vals, (rhsX, rhsY)) = case ins of
      (At (x, y)) ->
        ([if col == var then 1 else 0 | col <- cols], (x, y))
      (From o (x, y)) ->
        ([if col == var then 1 else if col == o then -1 else 0 | col <- cols], (x, y))
      (Between o1 o2) ->
        ([if col == var then 2 else (if (col == o1) || (col == o2) then (-1) else 0) | col <- cols], (0, 0))

readVariable :: [String] -> Matrix Double -> String -> (Int, Int)
readVariable vars m v = (round $ m `HMatrix.atIndex` (xi, 0), round $ m `HMatrix.atIndex` (yi, 0))
  where
    xi = fromJust $ elemIndex v vars
    yi = length vars + xi

findAnswer :: [(String, Instruction)] -> (Int, Int)
findAnswer inss = readVariable vars solved "X"
  where
    vars = Set.toAscList $ Set.unions [Set.insert label ls | (label, ins) <- inss, let ls = labels ins]
    m = HMatrix.fromLists $ toMatrixRows vars inss
    m' = HMatrix.takeColumns (HMatrix.cols m - 1) m
    rhsM = HMatrix.dropColumns (HMatrix.cols m - 1) m
    solved = linearSolveLS m' rhsM

readSigned :: String -> Int
readSigned ('+' : xs) = read xs
readSigned xs = read xs

parseLoc :: String -> (Int, Int)
parseLoc xs = case splitOn "," xs of
  [x, y] -> (readSigned x, readSigned y)
  _ -> error "invalid location"

parseLine :: [String] -> (String, Instruction)
parseLine [x, "is", "at", locS] = (x, At $ parseLoc locS)
parseLine [x, "is", posS, "from", y] = (x, From y $ parseLoc posS)
parseLine [x, "is", "between", y, "and", z] = (x, Between y z)
parseLine _ = error "invalid line"

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let instructions = map (parseLine . words) input
  print $ findAnswer instructions
