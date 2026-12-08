findChar :: String -> Int -> Char
findChar seed p | p < length seed = seed !! p
findChar seed p = findChar seed prevP
  where
    step = 1 + floor ((sqrt (8 * fromIntegral (p - length seed) + 1 :: Double) - 1) / 2)
    pOffset = 1 + p - (length seed + (step * (step - 1) `div` 2))
    prevP = step + step - pOffset - 1

findAnswer :: String -> Int -> Int -> String
findAnswer seed start len = map (findChar seed) [start .. (start + len - 1)]

main :: IO ()
main = do
  contents <- getContents
  let input = lines contents
  let (seed, start, len) = case map (last . words) input of
        [l1, l2, l3] -> (l1, read l2 - 1 + 100000000000000, read l3)
        _ -> error "incorrect input"
  print $ findAnswer seed start len
