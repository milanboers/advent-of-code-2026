import Data.Bifunctor (Bifunctor (second))
import Data.List.Split (splitOn)
import Data.Map (Map)
import Data.Map.Strict ((!))
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

type Network = Map Int (Set Int)

findCenter :: Network -> Set Int -> Set Int -> Int
findCenter _ _ currs | Set.size currs == 1 = Set.findMin currs
findCenter net seen currs = findCenter net newSeen newCurrs
  where
    newCurrs = Set.unions (Set.map (net !) currs) `Set.difference` seen
    newSeen = Set.union seen newCurrs

findCorners :: Network -> Set Int
findCorners = Map.keysSet . Map.filter ((== 2) . Set.size)

findAnswer :: Network -> Int
findAnswer net = findCenter net corners corners
  where
    corners = findCorners net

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
