import Data.List (elemIndex, intercalate, permutations, sortOn)
import Data.Text.Internal.Read (IParser (runP))
import Debug.Trace (trace)

initPattern :: String = drop 1 (cycle "roygbv")

runProgram :: String -> String -> Int
runProgram "" _ = 0
runProgram _ "" = 0
runProgram program@(x : xs) path@(y : ys)
  | x == y = runProgram xs ys + 1
  | otherwise = runProgram (x : xs) ys + 1

part1 :: String -> Int
part1 program = runProgram program initPattern

part2 :: String -> Int
part2 program = maximum $ map dist progs
  where
    dist p = runProgram p initPattern
    sortProg p = sortOn (`elemIndex` p) program
    progs = map sortProg (permutations "roygbv")

main :: IO ()
main = do
  contents <- readFile "day2.in"
  let ans1 = part1 contents
      ans2 = part2 contents
  print (ans1, ans2)
