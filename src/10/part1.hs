import Data.List.Split (splitOn)
import Data.Set (Set)
import Data.Set qualified as Set

type Region = (Set (Int, Int), Set (Int, Int), Set (Int, Int)) -- crystals, robots, shelters

nbs :: Region -> (Int, Int) -> Set (Int, Int)
nbs (cs, _, _) (r, c) = Set.fromList $ filter (`Set.notMember` cs) [(r - 1, c), (r + 1, c), (r, c - 1), (r, c + 1)]

findShelter :: Region -> Set (Int, Int) -> Set (Int, Int) -> Int
findShelter (_, _, ss) _ currs | not $ Set.disjoint ss currs = 0
findShelter region seen currs = 1 + findShelter region newSeen newCurrs
  where
    newCurrs = Set.unions (Set.map (nbs region) currs) `Set.difference` seen
    newSeen = seen `Set.union` newCurrs

findShelters :: Region -> Int
findShelters region@(_, rs, _) = sum . map ((\r -> findShelter region r r) . Set.singleton) $ Set.toList rs

findAnswer :: [Region] -> Int
findAnswer = product . map findShelters

parseRegion :: [String] -> Region
parseRegion xs = (crystals, robots, shelters)
  where
    coords = [((r, c), x) | (r, line) <- zip [1 ..] xs, (c, x) <- zip [1 ..] line]
    crystals = Set.fromList [(r, c) | ((r, c), x) <- coords, x == '#']
    robots = Set.fromList [(r, c) | ((r, c), x) <- coords, x == '@']
    shelters = Set.fromList [(r, c) | ((r, c), x) <- coords, x == 'S']

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let regions = splitOn [""] input
  print $ findAnswer $ map parseRegion regions
