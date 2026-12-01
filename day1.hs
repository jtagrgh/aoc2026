import Data.List (sortOn)
import Data.Map.Strict qualified as Map

wordFreq :: String -> [(Int, Int)]
wordFreq contents =
  let pairs = map (\w -> (read w, 1)) (words contents)
      freqMap = Map.fromListWith (+) pairs
   in sortOn snd (Map.toList freqMap)

main :: IO ()
main = do
  contents <- readFile "day1.in"
  let freqs = wordFreq contents
      top3 = product (map fst (take 3 freqs))
      bot3 = product (map fst (take 3 (reverse freqs)))
  print (top3, bot3)
