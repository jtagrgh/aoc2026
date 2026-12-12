import Data.Map.Strict qualified as M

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

main :: IO ()
main = do
  contents <- readFile "day3.in"
  let width = length $ takeWhile (/= '\n') contents
      grid :: Grid Bool = M.map (== '#') (toGrid $ lines contents)
      total = countSquares grid width
  print total
