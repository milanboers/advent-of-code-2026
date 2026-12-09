import Data.Map.Strict (Map, (!))
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)

type Field = ((Int, Int), Map (Int, Int) Char) -- (bounds, pos -> value)

adjacent :: [(Int, Int)]
adjacent = [(1, 0), (-1, 0), (0, 1), (0, -1)]

applyDelta :: (Int, Int) -> (Int, Int) -> (Int, Int)
applyDelta (r, c) (dr, dc) = (r + dr, c + dc)

inBounds :: Field -> (Int, Int) -> Bool
inBounds ((nr, nc), _) (r, c) = r >= 1 && c >= 1 && r <= nr && c <= nc

connectsTo' :: Char -> [(Int, Int)]
connectsTo' '|' = [(-1, 0), (1, 0)]
connectsTo' '-' = [(0, -1), (0, 1)]
connectsTo' 'F' = [(1, 0), (0, 1)]
connectsTo' '7' = [(1, 0), (0, -1)]
connectsTo' 'L' = [(-1, 0), (0, 1)]
connectsTo' 'J' = [(-1, 0), (0, -1)]
connectsTo' '.' = []
connectsTo' '#' = []
connectsTo' _ = error "invalid trace"

connectsTo :: Field -> (Int, Int) -> [(Int, Int)]
connectsTo f p | not (inBounds f p) = []
connectsTo (_, m) p = map (applyDelta p) . connectsTo' $ m ! p

couldConnectTo' :: Char -> [(Int, Int)]
couldConnectTo' '.' = adjacent
couldConnectTo' x = connectsTo' x

couldConnectTo :: Field -> (Int, Int) -> [(Int, Int)]
couldConnectTo f p | not (inBounds f p) = []
couldConnectTo (_, m) p = map (applyDelta p) . couldConnectTo' $ m ! p

couldPlace :: Field -> (Int, Int) -> Char -> Bool
couldPlace (bounds, m) p x = outgoingCorrect && incomingCorrect
  where
    fWithX = (bounds, Map.insert p x m)
    -- all connections from x (outgoing) must be possible
    outgoingCorrect = all ((p `elem`) . couldConnectTo fWithX) $ connectsTo fWithX p
    -- for all adjacents op, if it connects to p, p must also connect to op
    incomingCorrect =
      and
        [ op `elem` connectsTo fWithX p
        | d <- adjacent,
          let op = applyDelta p d,
          p `elem` connectsTo fWithX op
        ]

place :: Field -> (Int, Int) -> Maybe Char
place f p = case filter (couldPlace f p) ['|', '-', 'F', '7', 'L', 'J'] of
  [x] -> Just x
  [] -> error "no possible traces"
  _ -> Nothing -- multiple possible

fill :: Field -> Field
fill f@(b@(nr, nc), m) = if m == newM then (b, newM) else fill (b, newM)
  where
    filled = [((r, c), x) | r <- [1 .. nr], c <- [1 .. nc], m ! (r, c) == '.', x <- maybeToList $ place f (r, c)]
    newM = foldl' (\m' (p, x) -> Map.insert p x m') m filled

printTime' :: Char -> Int
printTime' '.' = 0
printTime' '#' = 0
printTime' '|' = 2
printTime' '-' = 3
printTime' 'F' = 5
printTime' '7' = 7
printTime' 'L' = 11
printTime' 'J' = 13
printTime' _ = error "invalid tile"

printTime :: Field -> Int
printTime = sum . Map.mapWithKey (\(r, c) x -> printTime' x * (r + (c - 1) * 1000)) . snd

findAnswer :: Field -> Int
findAnswer = printTime . fill

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let bounds = case input of
        (r : _) -> (length input, length r)
        [] -> error "empty field"
  let m = Map.fromList [((ri, ci), x) | (ri, r) <- zip [1 ..] input, (ci, x) <- zip [1 ..] r]
  print $ findAnswer (bounds, m)
