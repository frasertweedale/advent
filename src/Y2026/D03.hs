module Y2026.D03 (solutions) where

import Util.Map (Map)
import qualified Util.Map as Map

solutions :: [IO ()]
solutions = [s test1, s test2]

s :: ((Loc, Loc) -> Bool) -> IO ()
s test = getContents >>= print . countSquares test . lines

type Loc = (Int, Int) -- ^ (y, x)

type Trees = Map Loc ()

addLine :: (Int, String) -> Trees -> Trees
addLine (y, xs) m = foldr (addCell y) m (zip [0..] xs)

addCell :: Int -> (Int, Char) -> Trees -> Trees
addCell y (x, c) m
  | c == '#'  = Map.insert (y, x) () m
  | otherwise = m

countSquares :: ((Loc,Loc) -> Bool) -> [String] -> Int
countSquares test = go . foldr addLine Map.empty . zip [0..]
  where
  go m =
    sum
    $ fmap (checkSquare test m)
    $ spans
    $ Map.keys m

spans :: [a] -> [(a, a)]
spans [] = []
spans (h:t) = fmap (h,) t <> spans t

-- | Edge horizontal only
--
test1 :: (Loc, Loc) -> Bool
test1 = (\((y1,_),(y2,_)) -> y2 == y1)

-- | Edge angle in interval (3π/2,2π]
--
test2 :: (Loc, Loc) -> Bool
test2 = (\((y1,x1),(y2,x2)) -> y2 >= y1 && x2 > x1)

-- | Check whether there is a square with the given
-- span as its "top" (horizonal) or "upper-right" edge.
--
-- The predicate checks candidacy, e.g. to exclude
-- particular rotations.
--
-- The given locations are assumed to be in the map,
-- so we only need to calculate and check for the
-- two remaining locations.
--
checkSquare :: ((Loc, Loc) -> Bool) -> Trees -> (Loc, Loc) -> Int
checkSquare test m locs@((y1,x1),(y2,x2))
  | test locs
  , Map.member (y1 + dx, x1 - dy) m
  , Map.member (y2 + dx, x2 - dy) m
  = 1
  | otherwise
  = 0
  where
    dx = x2 - x1
    dy = y2 - y1
