import Data.Char (digitToInt, intToDigit)
import Data.Set (Set)
import Data.Set qualified as Set
import Numeric (showOct)

data Button = App Int | Mul Int | Div Int | Rep Int Int | Oct | Bksp deriving (Eq, Ord, Show)

parseButton :: String -> Button
parseButton ('[' : x : "]") = App (digitToInt x)
parseButton ('[' : '*' : x : "]") = Mul (digitToInt x)
parseButton ('[' : '/' : x : "]") = Div (digitToInt x)
parseButton ('[' : x : '-' : '>' : y : "]") = Rep (digitToInt x) (digitToInt y)
parseButton "[oct]" = Oct
parseButton "[bksp]" = Bksp
parseButton _ = error "invalid button"

pressButton :: Int -> Button -> Int
pressButton s (App x) = 10 * s + x
pressButton s (Mul x) = s * x
pressButton s (Div x) = s `div` x
pressButton s (Rep x y) = read [if c == intToDigit x then intToDigit y else c | c <- show s]
pressButton s Oct = read $ showOct s ""
pressButton s Bksp = s `div` 10

pressButtons :: Int -> Set Button -> Set Int
pressButtons s = Set.takeWhileAntitone (< 10000) . Set.map (pressButton s)

bfs :: Set Button -> Set Int -> Set Int -> Set Int
bfs buttons seen currs = if Set.null newCurrs then seen else bfs buttons newSeen newCurrs
  where
    newCurrs = Set.difference (Set.unions (Set.map (`pressButtons` buttons) currs)) seen
    newSeen = Set.union seen newCurrs

findAnswer :: Set Button -> Int
findAnswer buttons = sum $ bfs buttons start start
  where
    start = Set.singleton 0

main :: IO ()
main = do
  contents <- getLine
  let input = words contents
  let buttons = Set.fromList $ map parseButton input
  print $ findAnswer buttons
