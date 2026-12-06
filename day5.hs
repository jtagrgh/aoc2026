import Control.Monad (replicateM)
import Data.List (nub)
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Debug.Trace (trace, traceShowId, traceShowWith)
import Numeric (showOct)

data Instruction
  = Append Char
  | Multiply Int
  | Divide Int
  | Replace Char Char
  | Oct
  | Backspace
  deriving (Show)

apply :: String -> Instruction -> String
apply "0" (Append ch) = [ch]
apply xs (Append ch) = xs ++ [ch]
apply xs (Multiply n) = show $ (read xs) * n
apply xs (Divide n) = show $ (read xs) `div` n
apply xs (Replace a b) = map (\c -> if c == a then b else c) xs
apply xs Oct = showOct (read xs) ""
apply (x : []) Backspace = "0"
apply s@(x : xs) Backspace = init s

parse :: String -> Maybe Instruction
parse ('*' : xs) = Just (Multiply (read xs))
parse ('/' : xs) = Just (Divide (read xs))
parse ('o' : xs) = Just (Oct)
parse ('b' : xs) = Just (Backspace)
parse (x : '-' : '>' : y : ys) = Just (Replace x y)
parse (x : xs) = Just (Append x)
parse _ = Nothing

clean :: String -> String
clean (x : xs) = init xs

instructions :: String -> [Instruction]
instructions contents = map (fromJust . parse . clean) (words contents)

applySeq :: [Instruction] -> String
applySeq xs = foldl' apply "0" xs

sumNubs :: [String] -> Int
sumNubs xs = sum $ nub $ map read xs

insUptoN :: Int -> String -> [[Instruction]]
insUptoN n xs = (replicateM n (instructions xs))

part1 :: String -> Int
part1 contents = sumNubs $ map applySeq (insUptoN 3 contents)

applySeq2 :: [Instruction] -> String
applySeq2 xs = go "0" xs
  where
    go acc [] = acc
    go acc (x : xs) =
      let acc' = apply acc x
       in if length acc' > 4 then acc else go acc' xs

dfs :: [Instruction] -> Int -> Set String -> String -> Instruction -> Set String
dfs ops d codes acc op
  | d == 4 = codes
  | length acc' > 4 = codes
  | acc' == acc = codes
  | Set.member acc' codes = codes
  | otherwise = foldl' dfs' codes' ops
  where
    acc' = apply acc op
    codes' = Set.insert acc' codes
    d' = d + 1
    dfs' cs op' = (dfs ops d' cs acc' op')

part2 :: String -> Int
part2 contents = sum $ map read $ Set.toList $ dfs ops 0 Set.empty "" (Append '0')
  where
    ops = instructions contents

main :: IO ()
main = do
  contents <- readFile "day5.in"
  let ans1 = part1 contents
      ans2 = part2 contents
  print (ans1, ans2)