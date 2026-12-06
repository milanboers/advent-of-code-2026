import Data.Bifunctor (Bifunctor (second))
import Data.List (sort)
import Data.List.Split (splitOn)
import Data.Map (Map)
import Data.Map.Strict ((!))
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

type Network = Map Int (Set Int)

findDist :: Network -> Int -> Set Int -> Set Int -> Int -> Int
findDist _ target seen _ i | target `Set.member` seen = i
findDist net target seen currs i = findDist net target newSeen newCurrs (i + 1)
  where
    newCurrs = Set.unions (Set.map (net !) currs) `Set.difference` seen
    newSeen = Set.union seen newCurrs

bfsDist :: Network -> Int -> Int -> Int
bfsDist net from to = findDist net to (Set.singleton from) (Set.singleton from) 0

findCorners :: Network -> Set Int
findCorners = Map.keysSet . Map.filter ((== 2) . Set.size)

possibleCoords' :: (Int, Int) -> Int -> Set (Int, Int)
possibleCoords' (ox, oy) d = Set.fromList [(ox + dx, oy + dy) | dx <- [-d .. d], let r = d - abs dx, dy <- [-r, r]]

possibleCoords :: Network -> Int -> [(Int, (Int, Int))] -> Set (Int, Int)
possibleCoords net target = foldl1 Set.intersection . map (\(id', p) -> possibleCoords' p (bfsDist net target id'))

isSquare :: [(Int, Int)] -> Bool
isSquare points@[(c1x, c1y), (c2x, c2y), (c3x, c3y), (c4x, c4y)] =
  (maxX - minX) == (maxY - minY)
    && sort points == [(minX, minY), (minX, maxY), (maxX, minY), (maxX, maxY)]
  where
    minX = minimum [c1x, c2x, c3x, c4x]
    maxX = maximum [c1x, c2x, c3x, c4x]
    minY = minimum [c1y, c2y, c3y, c4y]
    maxY = maximum [c1y, c2y, c3y, c4y]
isSquare _ = False

correctCorners :: [(Int, Set (Int, Int))] -> [(Int, (Int, Int))]
correctCorners [(c1, c1cs), (c2, c2cs), (c3, c3cs), (c4, c4cs)] =
  case [ [(c1, c1c), (c2, c2c), (c3, c3c), (c4, c4c)]
       | c1c <- Set.toList c1cs,
         c2c <- Set.toList c2cs,
         c3c <- Set.toList c3cs,
         c4c <- Set.toList c4cs,
         isSquare [c1c, c2c, c3c, c4c]
       ] of
    [x] -> x
    _ -> error "no single square placement found"
correctCorners _ = error "not 4 corners"

findAnswer :: Network -> (Int, Int)
findAnswer net = Set.findMin targetCoords
  where
    -- anchors = [(1, (11, 20)), (2, (10, 22)), (3, (12, 20))]
    -- target = 7
    anchors = [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]
    target = 2026

    cornersCandidates = [(corner, possibleCoords net corner anchors) | corner <- Set.toList $ findCorners net]
    corners = correctCorners cornersCandidates
    newAnchors = anchors ++ corners
    targetCoords = possibleCoords net target newAnchors

parseLight :: String -> [(Int, Int)]
parseLight xs =
  [ x
  | let (l', cs') = break ('-' ==) xs,
    let l = read l',
    c' <- splitOn "," $ drop 1 cs',
    let c = read c',
    x <- [(l, c), (c, l)]
  ]

parseNet :: [String] -> Network
parseNet = Map.fromListWith Set.union . map (second Set.singleton) . concatMap parseLight

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let net = parseNet input
  print $ findAnswer net
