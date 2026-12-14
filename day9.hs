import Data.Foldable (asum)
import Data.Function (on)
import Data.List (delete, find, groupBy, nub, sortOn, (\\))
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust, fromMaybe, mapMaybe)
import Debug.Trace (trace, traceShowId)

parse input =
  M.fromList
    [ ((x, y), ch)
      | (y, row) <- zip [0 ..] (lines input),
        (x, ch) <- zip [0 ..] row
    ]

data Dir = U | D | L | R

-- # . | - F 7 L J

cantPlace grid (x, y) =
  nub $
    cantPlace' (findSafe grid (x, y - 1)) U
      ++ cantPlace' (findSafe grid (x, y + 1)) D
      ++ cantPlace' (findSafe grid (x - 1, y)) L
      ++ cantPlace' (findSafe grid (x + 1, y)) R
  where
    findSafe grid pos = M.findWithDefault '#' pos grid

cantPlace' ch dir = case ch of
  '.' -> []
  '#' -> case dir of U -> feedU; D -> feedD; L -> feedL; R -> feedR
  '|' -> case dir of U -> blockU; D -> blockD; L -> feedL; R -> feedR
  '-' -> case dir of U -> feedU; D -> feedD; L -> blockL; R -> blockR
  'F' -> case dir of U -> blockU; D -> feedD; L -> blockL; R -> feedR
  '7' -> case dir of U -> blockU; D -> feedD; L -> feedL; R -> blockR
  'L' -> case dir of U -> feedU; D -> blockD; L -> blockL; R -> feedR
  'J' -> case dir of U -> feedU; D -> blockD; L -> feedL; R -> blockR
  where
    feedU = "|LJ"
    feedD = "|F7"
    feedL = "-7J"
    feedR = "-FL"
    blockU = "-F7"
    blockD = "-LJ"
    blockR = "|7J"
    blockL = "|FL"

canPlace grid pos = case M.lookup pos grid of
  Nothing -> []
  Just ch -> if ch == '.' then "|-F7LJ" \\ cantPlace grid pos else []

nbs grid pos@(x, y) = case M.lookup pos grid of
  Nothing -> []
  Just ch -> case ch of
    '|' -> [(x, y - 1), (x, y + 1)]
    '-' -> [(x - 1, y), (x + 1, y)]
    'F' -> [(x + 1, y), (x, y + 1)]
    '7' -> [(x - 1, y), (x, y + 1)]
    'L' -> [(x, y - 1), (x + 1, y)]
    'J' -> [(x - 1, y), (x, y - 1)]
    _ -> []

trans grid = if grid' == grid then grid else trans grid'
  where
    grid' = M.mapWithKey (\pos ch -> fromMaybe ch (placeIf pos)) grid
    placeIf pos = case canPlace grid pos of
      [ch] -> Just ch
      _ -> Nothing

part1 grid = sum $ map (\(pos, ch) -> printCost ch * posFactor pos) (M.toList grid')
  where
    grid' = trans grid
    posFactor (x, y) = 1 + y + 1000 * x
    printCost ch =
      case ch of '|' -> 2; '-' -> 3; 'F' -> 5; '7' -> 7; 'L' -> 11; 'J' -> 13; _ -> 0

path grid = go []
  where
    go vis pos' = case nbs grid pos' \\ vis of
      (pos : _) -> pos : go (pos : vis) pos
      _ -> []

loop grid start = go 1 [start] start
  where
    go n vis pos = case nbs grid pos \\ vis of
      (pos' : _) -> go (n + 1) (pos' : vis) pos'
      [] -> (n, start `elem` nbs grid pos)

gridSize grid = M.size (M.filter ('#' /=) grid)

badLoop grid pos = case loop grid pos of
  (size, True) -> size /= gridSize grid
  (_, False) -> False

dfs grid =
  -- if trace (printGrid (Just grid)) finished
  if finished
    then Just grid
    else case grids of
      Nothing -> Nothing
      Just grids -> asum [dfs grid' | grid' <- grids]
  where
    -- finished = and . M.elems $ M.map ('.' /=) grid
    -- finished = True
    finished = length (path grid (0, 0)) == M.size (M.filter ('#' /=) grid)
    updatedGrid pos ch = M.adjust (const ch) pos grid
    xs = sortOn (length . snd) $ M.toList $ M.filter (not . null) $ M.mapWithKey (\k v -> canPlace grid k) grid
    grids = case xs of
      [] -> Nothing
      ((pos, opts) : _) ->
        Just $
          map (trans . updatedGrid pos) $
            filter (\ch -> not $ badLoop (updatedGrid pos ch) pos) opts

printGrid (Just grid) = unlines $ map (map snd) $ groupBy ((==) `on` (snd . fst)) $ sortOn (snd . fst) $ M.toList grid
printGrid Nothing = "Nothing\n"

main = do
  grid <- parse <$> readFile "day9.in"
  print $ dfs grid