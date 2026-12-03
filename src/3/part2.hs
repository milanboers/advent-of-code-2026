import Data.Set qualified as Set

findAnswer :: [(Int, Int)] -> Int
findAnswer trees =
  sum
    [ 1
    | (t1i, t1j) <- trees,
      (t2i, t2j) <- trees,
      t1i <= t2i,
      t1j < t2j,
      let di = t2i - t1i,
      let dj = t2j - t1j,
      (t1i + dj, t1j - di) `Set.member` treesSet,
      (t2i + dj, t2j - di) `Set.member` treesSet
    ]
  where
    treesSet = Set.fromList trees

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let trees = [(i, j) | (i, row) <- zip [0 ..] input, (j, x) <- zip [0 ..] row, x == '#']
  print $ findAnswer trees
