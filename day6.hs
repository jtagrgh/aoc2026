{-# OPTIONS_GHC -Wno-x-partial #-}

import Data.List (find, intersect, nub)
import Data.List.Split (splitOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as S

type Graph = Map String (Set String)

type Edges = Set String

type Edge = (String, [String])

parseLine :: String -> Maybe [Edge]
parseLine line = case ( case splitOn "-" line of
                          (x : y : ys) -> Just (x : (splitOn "," y))
                          _ -> Nothing
                      ) of
  Just (x : xs) -> Just $ concatMap (\(u, v) -> [(u, [v]), (v, [u])]) $ zip (cycle [x]) xs
  otherwise -> Nothing

makeGraph :: String -> Graph
makeGraph contents =
  M.map (\xs -> S.fromList xs) $
    M.fromListWith (++) $
      concatMap (fromJust . parseLine) (lines contents)

nbs :: Graph -> String -> Edges
nbs graph key = M.findWithDefault S.empty key graph

nbOk :: Graph -> String -> String -> String -> Bool
nbOk graph u v w = S.null $ S.delete v $ S.intersection (nbs graph u) (nbs graph w)

lenToWall :: Graph -> String -> String -> String -> Int
lenToWall graph u v w =
  if nbOk graph u v w
    then foldl' (\acc n -> acc + (lenToWall graph v w n)) 1 (nbs graph w)
    else 0

isCenter :: Graph -> String -> Bool
isCenter graph u =
  (\lens -> (length lens) == 4 && (length (nub lens)) == 1) $
    map (lenToWall graph "" u) (S.toList $ nbs graph u)

part1 :: String -> String
part1 contents = fromJust $ (\g -> find (isCenter g) (M.keys g)) (makeGraph contents)

type Point = (String, (Int, Int))

data Direction = U | D | L | R

findNb :: Graph -> String -> String -> Maybe String
findNb graph u v = find (nbOk graph u v) (S.toList (nbs graph v))

pathList :: Graph -> String -> String -> [String]
pathList graph u v = u : go u (Just v)
  where
    go u Nothing = []
    go u (Just v) = v : go v (findNb graph u v)

allPathsFromPoint :: Graph -> String -> [[String]]
allPathsFromPoint graph u = map (pathList graph u) (S.toList $ nbs graph u)

modPos :: Direction -> (Int, Int) -> (Int, Int)
modPos U (x, y) = (x, y - 1)
modPos D (x, y) = (x, y + 1)
modPos L (x, y) = (x - 1, y)
modPos R (x, y) = (x + 1, y)

numPath :: Direction -> [String] -> (Int, Int) -> [Point]
numPath _ [] _ = []
numPath d (p : ps) pos = (p, pos) : numPath d ps (modPos d pos)

pathIntersections :: [String] -> [[String]] -> Int
pathIntersections path otherPaths = length $ filter (not . null) $ map (intersect path) otherPaths

findPath :: Int -> [[String]] -> [[String]] -> [String]
findPath n paths others = fromJust $ find (\p -> pathIntersections p others == n) paths

part2 :: String -> (Int, Int)
part2 contents = (ptX, ptY)
  where
    graph = (makeGraph contents)
    p1Paths = allPathsFromPoint graph "1"
    p2Paths = allPathsFromPoint graph "2"
    p3Paths = allPathsFromPoint graph "3"
    p1Down = findPath 2 p1Paths (p2Paths ++ p3Paths)
    p1Up = findPath 0 p1Paths (p2Paths ++ p3Paths)
    p3Left = findPath 2 p3Paths (p1Paths ++ p2Paths)
    p3Right = findPath 0 p3Paths (p1Paths ++ p2Paths)
    ptPaths = allPathsFromPoint graph "2026"
    ptIntersections p = pathIntersections p ptPaths
    ptPos =
      if ptIntersections p1Down == 1 && ptIntersections p3Right == 1
        then
          "Bottom right"
        else
          if ptIntersections p1Down == 1 && ptIntersections p3Left == 1
            then "Bottom left"
            else
              if ptIntersections p1Up == 1 && ptIntersections p3Left == 1
                then "Top left"
                else "Top right"
    ptUpPath = findPath 1 ptPaths [p3Left]
    ptRightPath = findPath 1 ptPaths [p1Down]
    p3LeftNumbed = numPath L p3Left (56, 35)
    p1DownNumbed = numPath D p1Down (47, 30)
    ptUpKey = head $ intersect ptUpPath p3Left
    ptRightKey = head $ intersect ptRightPath p1Down
    ptX = fst . snd $ fromJust $ find ((== ptUpKey) . fst) p3LeftNumbed
    ptY = snd . snd $ fromJust $ find ((== ptRightKey) . fst) p1DownNumbed

main :: IO ()
main = do
  contents <- readFile "day6.in"
  let ans1 = part1 contents
      ans2 = part2 contents
  print (ans1, ans2)