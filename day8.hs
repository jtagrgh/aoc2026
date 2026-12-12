import Data.List (find)
import Data.Maybe (fromJust)
import Debug.Trace (traceShowId)
import Text.Show (ShowS, showString)

-- pass :: Int -> String -> String
-- pass min seed = go 0 seed
--   where
--     go :: Int -> ShowS -> ShowS
--     go n s =
--       if length s >= min
--         then s
--         else go (n + 1) (s . reverse (take n (drop (n - 1) s)))

buildPass :: Int -> (String -> String) -> St  

-- pass :: Int -> String -> String
-- pass steps seed = go
--   where
--     go :: Int -> [String] -> [String]
--     go step xs = if step == steps then xs
--       else go (step + 1)  : stringAt step xs

part1 :: String -> Int -> Int -> String
part1 seed n len = take len (drop (n - 1) p)
  where
    p = pass (n + len) seed

count :: Int -> String -> Char -> [Int]
count n seed c = map snd $ filter ((==) c . fst) $ zip (pass n seed) [0 ..]

diffs :: [Int] -> [Int]
diffs xs = map (\(a, b) -> b - a) (zip xs (drop 1 xs))

stepsToReach :: Int -> Int
stepsToReach n = go 1 0
  where
    go m k = if k >= n then m else go (m + 1) (k + m)

gap :: Int -> [Int]
gap m = go 1 m
  where
    go k m = m + k : go (k + 1) (m + k)

passSteps :: Int -> String -> String
passSteps maxN = go 1
  where
    go n s =
      if n == maxN + 1
        then s
        else go (n + 1) (s ++ reverse (take n (drop (n - 1) s)))

takeLast :: Int -> [a] -> [a]
takeLast n xs = drop (length xs - n) xs

nAtN :: Int -> String -> String
nAtN n seed = takeLast n $ passSteps n seed

-- main :: IO ()
-- main = do
--   let seed = "abcde"
--       base = 100000000000000
--       magic = fst . fromJust $ find ((<=) base . snd) $ zip [1 ..] (gap 8)
--       [key] = drop (magic - 2) $ take (magic - 1) $ zip [1 ..] (gap 8)
--   print $ key

-- print $ length $ pass (base - snd key + 60 + fst key) seed

-- print $  zip [snd key ..] (nAtN (fst key) "abcde")

-- main = print $ drop (magic - 2) $ take magic $ zip [1 ..] (gap 8)