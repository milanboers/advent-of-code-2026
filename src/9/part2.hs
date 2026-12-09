import Control.Applicative ((<|>))
import Data.List (find)
import Data.Map.Strict (Map, (!))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as Set

type Field = ((Int, Int), Map (Int, Int) [Char]) -- (bounds, pos -> possible values)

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
connectsTo' '#' = []
connectsTo' _ = error "invalid trace"

connectsTo :: Field -> (Int, Int) -> [(Int, Int)]
connectsTo f p | not (inBounds f p) = []
connectsTo (_, m) p =
  Set.toList
    . foldl1 Set.intersection
    . map (Set.fromList . map (applyDelta p) . connectsTo')
    $ m ! p

couldConnectTo' :: Char -> [(Int, Int)]
couldConnectTo' '.' = adjacent
couldConnectTo' x = connectsTo' x

couldConnectTo :: Field -> (Int, Int) -> [(Int, Int)]
couldConnectTo f p | not (inBounds f p) = []
couldConnectTo (_, m) p =
  Set.toList
    . Set.unions
    . map (Set.fromList . map (applyDelta p) . couldConnectTo')
    $ m ! p

couldPlace :: Field -> (Int, Int) -> Char -> Bool
couldPlace (bounds, m) p x = outgoingCorrect && incomingCorrect
  where
    fWithX = (bounds, Map.insert p [x] m)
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

place :: Field -> (Int, Int) -> [Char]
place f@(_, m) p = filter (couldPlace f p) (m ! p)

fill :: Field -> Maybe Field
fill f@(b@(nr, nc), m)
  | any (null . snd) filled = Nothing -- there are tiles without options. reject
  | m == newM = Just (b, newM) -- cannot fill any further
  | otherwise = fill (b, newM)
  where
    filled = [((r, c), place f (r, c)) | r <- [1 .. nr], c <- [1 .. nc], length (m ! (r, c)) > 1]
    newM = foldl' (\m' (p, x) -> Map.insert p x m') m filled

traceWire' :: Field -> Set (Int, Int) -> (Int, Int) -> (Int, Int) -> (Int, Int) -> (Set (Int, Int), Bool)
traceWire' _ seen start _ curr | curr == start = (seen, True)
traceWire' f seen start prev curr = case find (/= prev) (connectsTo f curr) of
  Just next -> traceWire' f newSeen start curr next
  Nothing -> (newSeen, False)
  where
    newSeen = Set.insert curr seen

traceWire :: Field -> (Int, Int) -> (Set (Int, Int), Bool)
traceWire f start = case connectsTo f start of
  [nb, _] -> traceWire' f (Set.singleton start) start start nb
  _ -> (Set.singleton start, False)

hasLoop' :: Field -> Set (Int, Int) -> Maybe Int
hasLoop' _ unseen | Set.null unseen = Nothing
hasLoop' f unseen = if isLoop then Just (Set.size seen) else hasLoop' f newUnseen
  where
    x = Set.findMin unseen
    (seen, isLoop) = traceWire f x
    newUnseen = unseen `Set.difference` seen

hasLoop :: Field -> Maybe Bool -- found + full or not
hasLoop f@(_, m) = (== numTiles) <$> hasLoop' f filledTiles
  where
    numTiles = Map.size $ Map.filter (\v' -> v' /= ['#']) m
    filledTiles = Map.keysSet . Map.filter (\v' -> v' /= ['#'] && length v' == 1) $ m

fillFull :: Field -> Maybe Field
fillFull f = case fill f of
  Nothing -> Nothing
  Just f'@(b, m) -> case hasLoop f' of
    Just True -> Just f' -- full loop found
    Just False -> Nothing -- partial loop found. reject
    Nothing -> case Map.lookupMin $ Map.filter (\v' -> length v' > 1) m of -- no loops. fill arbitrary ambiguous tile & recurse
      Just (k, first : rest) -> fillFull (b, Map.insert k [first] m) <|> fillFull (b, Map.insert k rest m)
      _ -> Nothing

printTime' :: Char -> Int
printTime' '#' = 0
printTime' '|' = 2
printTime' '-' = 3
printTime' 'F' = 5
printTime' '7' = 7
printTime' 'L' = 11
printTime' 'J' = 13
printTime' _ = error "invalid tile"

printTime :: Field -> Int
printTime (_, m) = sum [printTime' x * (r + (c - 1) * 1000) | ((r, c), xs) <- Map.toList m, x <- xs]

findAnswer :: Field -> Int
findAnswer = printTime . fromJust . fillFull

expandDot :: Char -> [Char]
expandDot '.' = "|-F7LJ"
expandDot x = [x]

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let bounds = case input of
        (r : _) -> (length input, length r)
        [] -> error "empty field"
  let m = Map.fromList [((ri, ci), expandDot x) | (ri, r) <- zip [1 ..] input, (ci, x) <- zip [1 ..] r]
  print $ findAnswer (bounds, m)
