import Data.List (sort)
import Data.Maybe (catMaybes)

data RawInstruction = Add Int | Sub Int deriving (Show, Eq)

data Condition = Lt Int | Gt Int deriving (Show, Eq)

type Instruction = (RawInstruction, Maybe Condition)

type Range = (Int, Int)

keepTrue :: Condition -> Range -> Maybe Range
keepTrue (Lt at) (l, _) | l >= at = Nothing
keepTrue (Lt at) (l, h) = Just (l, min (at - 1) h)
keepTrue (Gt at) (_, h) | h <= at = Nothing
keepTrue (Gt at) (l, h) = Just (max (at + 1) l, h)

keepFalse :: Condition -> Range -> Maybe Range
keepFalse (Lt at) = keepTrue (Gt (at - 1))
keepFalse (Gt at) = keepTrue (Lt (at + 1))

undo :: RawInstruction -> Range -> Range
undo (Add x) (l, h) = (l - x, h - x)
undo (Sub x) (l, h) = (x - h, x - l)

runBack :: Instruction -> Range -> [Range]
runBack (ri, Nothing) r = [undo ri r]
runBack (ri, Just cond) r = catMaybes [keepFalse cond r, keepTrue cond $ undo ri r]

mergeRanges :: [Range] -> [Range]
mergeRanges ((l1, h1) : (l2, h2) : rs) | l2 <= h1 + 1 = mergeRanges ((l1, h2) : rs)
mergeRanges (r : rs) = r : mergeRanges rs
mergeRanges [] = []

runBackRanges :: Instruction -> [Range] -> [Range]
runBackRanges i = mergeRanges . sort . concatMap (runBack i)

rangeSize :: Range -> Int
rangeSize (l, h) = h - l + 1

findAnswer :: [Instruction] -> Int
findAnswer = sum . map rangeSize . foldr runBackRanges [(2026, 2026)]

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
