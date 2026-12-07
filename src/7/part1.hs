import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Map.Strict (Map, (!))

data Instruction
  = At (Int, Int)
  | From String (Int, Int)
  | Between String String
  deriving (Show, Eq)

resolve :: Map String Instruction -> String -> (Int, Int)
resolve insMap label = case insMap ! label of
  At l -> l
  From o (dx, dy) ->
    let (ox, oy) = resolve insMap o
     in (ox + dx, oy + dy)
  Between o1 o2 ->
    let (o1x, o1y) = resolve insMap o1
        (o2x, o2y) = resolve insMap o2
     in ((o1x + o2x) `div` 2, (o1y + o2y) `div` 2)

findAnswer :: Map String Instruction -> (Int, Int)
findAnswer insMap = resolve insMap "SHOVEL"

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
  print $ findAnswer $ Map.fromList instructions
