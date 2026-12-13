import Data.List (tails)

makePw :: String -> String
makePw seed = pw
  where
    chunks = zipWith (\i xs -> reverse (take i xs)) [1 ..] (tails pw)
    pw = seed ++ concat chunks

parse input =
  let [seed, start, len] = map (last . words) (lines input)
   in (seed, read start, read len)

placed seed max = go 0 (length seed)
  where
    go i n = if n >= max then (i, n) else go (i + 1) (n + i)

findPw big (seed, start, len) = take len $ drop pwStart chunk
  where
    realStart = start + big
    (n, realLen) = placed seed realStart
    pw = take (2 * n) $ makePw seed
    chunk = reverse $ take n $ drop (n - 1) pw
    chunkStart = realLen - n - 1
    pwStart = (realStart - 1) - chunkStart

part1 = findPw 0

part2 = findPw 100000000000000

main = do
  args <- parse <$> readFile "day8.in"
  print (part1 args, part2 args)