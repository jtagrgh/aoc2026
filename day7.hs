import Control.Monad (forM, forM_)
import Data.List (nub)
import Data.List.Split (splitOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Data.SBV hiding (Relation)

type Id = String

type Pos = (Int, Int)

data Relation = At Int Int | From Id Int Int | Between Id Id
  deriving (Show)

parseNum :: String -> Int
parseNum ('-' : xs) = -(read xs)
parseNum ('+' : xs) = read xs
parseNum (xs) = read xs

parseLine :: String -> Maybe (Id, Relation)
parseLine line = case words line of
  (id : _ : "at" : pos : _) -> case splitOn "," pos of
    [x, y] -> Just (id, At (parseNum x) (parseNum y))
    _ -> Nothing
  (id : _ : "between" : a : "and" : b : _) -> Just (id, Between a b)
  (id : _ : pos : "from" : a : _) -> case splitOn "," pos of
    [x, y] -> Just (id, From a (parseNum x) (parseNum y))
    _ -> Nothing
  _ -> Nothing

between :: Pos -> Pos -> Pos
between (ax, ay) (bx, by) = ((ax + bx) `div` 2, (ay + by) `div` 2)

isAt :: Relation -> Bool
isAt (At _ _) = True
isAt _ = False

resolve :: Map Id Pos -> (Id, Relation) -> Maybe (Id, Pos)
resolve _ (id, (At x y)) = Just (id, (x, y))
resolve ps (id, (From a x y)) = case M.lookup a ps of
  Nothing -> Nothing
  Just (x', y') -> Just (id, (x' + x, y' + y))
resolve ps (id, (Between a b)) = case (M.lookup a ps, M.lookup b ps) of
  (Just ap, Just bp) -> Just (id, (between ap bp))
  _ -> Nothing

findId :: Id -> Map Id Pos -> [(Id, Relation)] -> Pos
findId id ps rs = case M.lookup id ps of
  Just pos -> pos
  Nothing -> findId id ps' rs
    where
      ps' = M.union ps (M.fromList . catMaybes $ map (resolve ps) rs)

findShovel :: [(Id, Relation)] -> Pos
findShovel rs = findId "SHOVEL" M.empty rs

relations :: String -> [(Id, Relation)]
relations contents = catMaybes $ (map parseLine $ lines contents)

part1 :: String -> Pos
part1 contents = findShovel $ relations contents

makeVars :: [Id] -> Symbolic (Map String (SReal, SReal))
makeVars ids = do
  pairs <- forM ids $ \id -> do
    x <- sReal (id ++ "_x")
    y <- sReal (id ++ "_y")
    return (id, (x, y))
  return (M.fromList pairs)

problem :: [(Id, Relation)] -> Predicate
problem rs = do
  vars <- makeVars ids
  forM_ rs $ \(id, rel) -> do
    let (xv, yv) = vars M.! id
    case rel of
      At x y -> do
        constrain $ xv .== fromIntegral x
        constrain $ yv .== fromIntegral y
      From id2 x y -> do
        let (x2v, y2v) = vars M.! id2
        constrain $ xv .== x2v + fromIntegral x
        constrain $ yv .== y2v + fromIntegral y
      Between id2 id3 -> do
        let (x2v, y2v) = vars M.! id2
            (x3v, y3v) = vars M.! id3
        constrain $ xv .== (x2v + x3v) / 2
        constrain $ yv .== (y2v + y3v) / 2
  return sTrue
  where
    ids = nub $ concatMap relIds rs

part2 :: SatResult -> String
part2 res = case (getModelValue "X_x" res :: Maybe AlgReal, getModelValue "X_y" res :: Maybe AlgReal) of
  (Just x, Just y) -> show $ (x, y)

relIds :: (Id, Relation) -> [Id]
relIds (id, rel) =
  [id] ++ case rel of
    From id' _ _ -> [id']
    Between id' id'' -> [id', id'']
    _ -> []

main :: IO ()
main = do
  contents <- readFile "day7.in"
  let rs = relations contents
  res <- sat (problem rs)
  print (part1 contents, part2 res)
