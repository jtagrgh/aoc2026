{- cabal:
build-depends: base, containers
default-language: GHC2021
-}

import Data.List (nub, sort)
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)

type Grid a = (M.Map (Int, Int) a)

checkSquare :: Grid Bool -> Int -> (Int, Int) -> Bool
checkSquare grid w (x, y) =
  all
    check
    [ (x, y),
      (x + w, y),
      (x, y + w),
      (x + w, y + w)
    ]
  where
    check k = M.findWithDefault False k grid

checkSquaresOfWidth :: Grid Bool -> Int -> Int -> Int
checkSquaresOfWidth grid tw w = length $ filter id $ map (checkSquare grid w) (indexes tw)

indexes :: Int -> [(Int, Int)]
indexes w = [(c, r) | r <- [0 .. w], c <- [0 .. w]]

countSquares :: Grid Bool -> Int -> Int
countSquares grid tw = sum $ map (checkSquaresOfWidth grid tw) [1 .. tw]

toGrid :: [[Char]] -> Grid Char
toGrid rows =
  M.fromList
    [ ((c, r), ch)
      | (r, row) <- zip [0 ..] rows,
        (c, ch) <- zip [0 ..] row
    ]

parse input = (grid, width)
  where
    grid = M.map (== '#') (toGrid $ lines input)
    width = length $ takeWhile (/= '\n') input

part1 (grid, width) = countSquares grid width

checkSq grid (x, y) len r =
  if all (\pos -> M.findWithDefault False pos grid) corners
    then Just corners
    else Nothing
  where
    tl = (x + r, y)
    tr = (x + len, y + r)
    br = (x + len - r, y + len)
    bl = (x, y + len - r)
    corners = sort [tl, tr, br, bl]

cntSqs grid width = length $ nub $ concatMap corners (M.keys grid)
  where
    corners pos = concatMap (sqs pos) [1 .. width]
    sqs pos len = filter (not . null) $ mapMaybe (checkSq grid pos len) [0 .. len]

part2 (grid, width) = cntSqs grid width

main = do
  args <- parse <$> readFile "day3.in"
  print (part1 args, part2 args)
