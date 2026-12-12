import Algorithm.Search (dijkstra)
import Data.List.Split (splitOn)
import Data.Map.Strict (Map, (!))
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set

type Room = (Map (Int, Int) Char, Set (Int, Int), Int) -- template, walls, room size

type RoomDistances = Map (Dir, Dir) Int

type Side = ((Int, Int), Dir) -- (pos, dir)

type RoomNetwork = Map Side (Map Side Int) -- side -> (side -> distance)

data Dir = L | R | U | D deriving (Show, Eq, Ord)

centerCombinations :: Int -> [(Side, Side)]
centerCombinations b = [(c1, c2) | c1 <- centers, c2 <- centers, c1 /= c2]
  where
    mid = (b + 1) `div` 2
    centers =
      [ ((1, mid), U),
        ((mid, 1), L),
        ((mid, b), R),
        ((b, mid), D)
      ]

inBounds :: Int -> (Int, Int) -> Bool
inBounds b (r, c) = r > 0 && c > 0 && r <= b && c <= b

nbs :: Room -> (Int, Int) -> Set (Int, Int)
nbs (_, walls, b) (r, c) =
  Set.fromList
    [ p
    | p <- [(r - 1, c), (r + 1, c), (r, c - 1), (r, c + 1)],
      inBounds b p,
      p `Set.notMember` walls
    ]

initRoomDist :: Room -> (Int, Int) -> Set (Int, Int) -> Set (Int, Int) -> Maybe Int
initRoomDist _ target _ currs | target `Set.member` currs = Just 0
initRoomDist _ _ _ currs | Set.null currs = Nothing
initRoomDist room target seen currs = (1 +) <$> initRoomDist room target newSeen newCurrs
  where
    newCurrs = Set.unions (Set.map (nbs room) currs) `Set.difference` seen
    newSeen = seen `Set.union` newCurrs

initRoomDists :: Room -> RoomDistances
initRoomDists room@(_, _, b) =
  Map.fromList
    [ ((dir1, dir2), d + 1)
    | ((p1, dir1), (p2, dir2)) <- centerCombinations b,
      d <- maybeToList $ initRoomDist room p1 (Set.singleton p2) (Set.singleton p2)
    ]

normalizeSide :: Side -> Side
normalizeSide ((r, c), R) = ((r, c + 1), L)
normalizeSide ((r, c), D) = ((r + 1, c), U)
normalizeSide (x, s) = (x, s)

toNetwork :: Map Char RoomDistances -> Room -> RoomNetwork
toNetwork ds (template, _, _) =
  Map.fromListWith
    Map.union
    [ (s1, Map.singleton s2 d)
    | (p, roomType) <- Map.toList template,
      ((dir1, dir2), d) <- Map.toList (ds ! roomType),
      let s1 = normalizeSide (p, dir1),
      let s2 = normalizeSide (p, dir2)
    ]

adjacentSides :: RoomNetwork -> Side -> Set Side
adjacentSides net from = maybe Set.empty Map.keysSet (Map.lookup from net)

distance :: RoomNetwork -> Side -> Side -> Maybe Int
distance net from to =
  fst
    <$> dijkstra
      (adjacentSides net)
      (\s1 s2 -> (net ! s1) ! s2)
      (== to)
      from

levelUpRoomDists :: Room -> RoomNetwork -> RoomDistances
levelUpRoomDists (_, _, b) net =
  Map.fromList
    [ ((dir1, dir2), d)
    | ((p1, dir1), (p2, dir2)) <- centerCombinations b,
      d <- maybeToList $ distance net (normalizeSide (p1, dir1)) (normalizeSide (p2, dir2))
    ]

levelUpDists :: Map Char Room -> Map Char RoomDistances -> Map Char RoomDistances
levelUpDists rooms ds = Map.map (\room -> levelUpRoomDists room $ toNetwork ds room) rooms

findAnswer :: Map Char Room -> Int
findAnswer rooms = (finalds ! 'T') ! (L, R) - 1
  where
    initDists = Map.map initRoomDists rooms
    finalds = iterate (levelUpDists rooms) initDists !! (8 + 1)

parseTitle :: String -> Char
parseTitle ['R', 'o', 'o', 'm', ' ', '"', x, '"', ':'] = x
parseTitle _ = error "invalid title"

parseTemplate :: [String] -> Map (Int, Int) Char
parseTemplate xs = Map.fromList [((r, c), x) | (r, row) <- zip [1 ..] xs, (c, x) <- zip [1 ..] row]

parseWalls :: [String] -> Set (Int, Int)
parseWalls xs = Set.fromList [(r, c) | (r, row) <- zip [1 ..] xs, (c, x) <- zip [1 ..] row, x == '#']

parse :: [String] -> (Char, Room)
parse xs = case splitOn [""] xs of
  ([title] : [template, shape]) -> (parseTitle title, (parseTemplate template, parseWalls shape, length shape))
  _ -> error "invalid room"

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let rooms = Map.fromList $ map parse $ splitOn ["", ""] input
  print $ findAnswer rooms
