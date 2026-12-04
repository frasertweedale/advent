module Y2026.D03 (solutions) where

import Data.List.NonEmpty (groupWith, toList)
import Util.Map (Map)
import qualified Util.Map as Map

solutions :: [IO ()]
solutions = [s1]

s1 :: IO ()
s1 = getContents >>= print . countSquares . lines

type Loc = (Int, Int) -- ^ (y, x)

type Trees = Map Loc ()

addLine :: (Int, String) -> Trees -> Trees
addLine (y, xs) m = foldr (addCell y) m (zip [0..] xs)

addCell :: Int -> (Int, Char) -> Trees -> Trees
addCell y (x, c) m
  | c == '#'  = Map.insert (y, x) () m
  | otherwise = m

countSquares :: [String] -> Int
countSquares = go . foldr addLine Map.empty . zip [0..]
  where
  go m =
    sum
    $ fmap (checkSpan m)
    $ groupWith fst (Map.keys m) >>= (spans . toList)

spans :: [a] -> [(a, a)]
spans [] = []
spans (h:t) = fmap (h,) t <> spans t

-- | Check whether there is a square with the given
-- span as its top edge.
--
-- It is assumed that the span locations given are in
-- the tree, so we only need to check the remaining 2
-- coords.
--
checkSpan :: Trees -> (Loc, Loc) -> Int
checkSpan m ((y1,x1),(y2,x2))
  | y1 == y2
  , Map.member (y1 + d, x1) m
  , Map.member (y1 + d, x2) m
  = 1
  | otherwise
  = 0
  where d = x2 - x1
