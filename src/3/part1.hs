import Data.Set qualified as Set

findAnswer :: [(Int, Int)] -> Int
findAnswer trees =
  sum
    [ 1
    | t1@(t1i, t1j) <- trees,
      t2@(t2i, t2j) <- trees,
      t1 < t2,
      t1i == t2i,
      let d = t2j - t1j,
      (t1i + d, t1j) `Set.member` treesSet,
      (t2i + d, t2j) `Set.member` treesSet
    ]
  where
    treesSet = Set.fromList trees

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let trees = [(i, j) | (i, row) <- zip [0 ..] input, (j, x) <- zip [0 ..] row, x == '#']
  print $ findAnswer trees
