data RawInstruction = Add Int | Sub Int deriving (Show, Eq)

data Condition = Lt Int | Gt Int deriving (Show, Eq)

type Instruction = (RawInstruction, Maybe Condition)

conditionHolds :: Condition -> Int -> Bool
conditionHolds (Lt x) acc = acc < x
conditionHolds (Gt x) acc = acc > x

runInstruction :: Int -> Instruction -> Int
runInstruction acc (_, Just cond) | not $ conditionHolds cond acc = acc
runInstruction acc (Add x, _) = acc + x
runInstruction acc (Sub x, _) = x - acc

findAnswer :: [Instruction] -> Int
findAnswer = foldl' runInstruction 2026

parseRawInstruction :: [String] -> RawInstruction
parseRawInstruction ["acc", "=", "acc", "+", xs] = Add $ read xs
parseRawInstruction ["acc", "=", xs, "-", "acc"] = Sub $ read xs
parseRawInstruction _ = error "invalid raw instruction"

parseCondition :: [String] -> Maybe Condition
parseCondition ["if", "acc", "<", xs] = Just . Lt $ read xs
parseCondition ["if", "acc", ">", xs] = Just . Gt $ read xs
parseCondition _ = Nothing

parseInstruction :: [String] -> Instruction
parseInstruction xs =
  let (ri, c) = break (== "if") xs
   in (parseRawInstruction ri, parseCondition c)

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let instructions = map (parseInstruction . words) input
  print $ findAnswer instructions
