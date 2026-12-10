import Data.List (sortOn)
import Data.List.Split (splitOn)
import Data.Set (Set)
import Data.Set qualified as Set

type Region = (Set (Int, Int), Set (Int, Int), Set (Int, Int)) -- crystals, robots, shelters

type State = Set (Int, Int) -- robot positions

maxStates :: Int
maxStates = 50000

move :: Region -> (Int, Int) -> (Int, Int) -> (Int, Int)
move (cs, _, _) (dr, dc) (r, c) = if newPos `Set.notMember` cs then newPos else (r, c)
  where
    newPos = (r + dr, c + dc)

newState :: Region -> (Int, Int) -> State -> State
newState region d = Set.map (move region d)

newStates :: Region -> State -> Set State
newStates region s = Set.fromList [newState region d s | d <- [(-1, 0), (1, 0), (0, -1), (0, 1)]]

mhd :: (Int, Int) -> (Int, Int) -> Int
mhd (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

scoreRobot :: Region -> (Int, Int) -> Int
scoreRobot (_, _, ss) p = minimum . map (mhd p) $ Set.toList ss

score :: Region -> State -> Int
score region = sum . map (scoreRobot region) . Set.toList

prune :: Region -> Set State -> Set State
prune region = Set.fromList . take maxStates . sortOn (score region) . Set.toList

findShelter :: Region -> Set State -> Set State -> Int
findShelter (_, _, ss) _ currs | ss `Set.member` currs = 0
findShelter region seen currs = 1 + findShelter region newSeen newCurrs
  where
    newCurrs' = Set.unions (Set.map (newStates region) currs) `Set.difference` seen
    newCurrs = prune region newCurrs'
    newSeen = seen `Set.union` newCurrs

findShelters :: Region -> Int
findShelters region@(_, rs, _) = findShelter region (Set.singleton rs) (Set.singleton rs)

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
