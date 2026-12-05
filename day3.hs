import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)

colorMap :: Map.Map Char Int = Map.fromList (zip "roygbv" [0 ..])

makeKey :: String -> Int -> [Int]
makeKey barcode n = reverse $ f (take n barcode) [] 10
  where
    f [] xs k = xs
    f (b : bs) xs k = case Map.lookup b colorMap of
      Nothing -> f bs (k : xs) (k + 1)
      Just m -> f bs (m : xs) k

unique :: String -> Bool
unique xs = and (zipWith (==) xs (drop 1 xs))

tryKey :: String -> [Int] -> Bool
tryKey barcode key =
  all unique $
    map (filter (/= '?')) $
      Map.elems $
        Map.fromListWith (++) $
          map (\(k, v) -> (k, [v])) $
            zip (cycle key) barcode

minKey :: String -> Maybe [Int]
minKey barcode = find (tryKey barcode) (map (makeKey barcode) [1 .. length barcode])

minKeyLength :: String -> Int
minKeyLength barcode = length $ fromJust $ minKey barcode

part1 :: [String] -> Int
part1 barcodes = sum $ map minKeyLength barcodes

part2 :: [String] -> Int
part2 barcodes = minKeyLength (concat barcodes)

main :: IO ()
main = do
  contents <- readFile "day3.in"
  let barcodes = lines contents
      ans1 = part1 barcodes
      ans2 = part2 barcodes
  print (ans1, ans2)