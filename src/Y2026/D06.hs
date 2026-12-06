module Y2026.D06 (solutions) where

import Data.List (intersect, nub)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromJust, fromMaybe)


import Util.Map as Map
import Util.Parser

solutions :: [IO ()]
solutions = [s]

parse :: String -> (Int, NonEmpty Int)
parse = fst . fromJust . runParser p
  where
  p = (,) <$> int <* char '-' <*> int `sepBy` char ','

s :: IO ()
s =
  print
  . findCenter
  . foldr addLinks Map.empty
  . fmap parse . lines
  =<< getContents
  where
    addLinks (x,ys) m =
      foldr (\y -> Map.insertWith (<>) x [y] . Map.insertWith (<>) y [x]) m ys

-- Approach:
--
-- 1. find corners
-- 2. BFS to calculate distances to all nodes from each corner
-- 3. determine maximum distance (diagonal) and half it to get
--    distance to center node.
-- 4. in each distance map, select nodes with the middle
--    distance (this gives diagonals)
-- 5. intersect the diagonals; the single result is the center.
--
findCenter :: Map Int [Int] -> Int
findCenter m =
  foldr1 intersect midDists !! 0
  where
    corners = fmap fst . filter ((== 2) . length . snd) $ Map.toList m
    dists = fmap (distances m) corners
    midDist = maximum (snd <$> Map.toList (dists !! 0)) `div` 2
    midDists = fmap (fmap fst . filter ((== midDist) . snd) . Map.toList) dists

-- | Calculate distance from given node to all other nodes
--
distances :: Map Int [Int] -> Int -> Map Int Int
distances m start = go 0 [start] Map.empty
  where
  go :: Int -> [Int] -> Map Int Int -> Map Int Int
  go n cur r =
    let
      r' = foldr (\k -> Map.insert k n) r cur
      next = nub (cur >>= \k -> filter (not . flip Map.member r') . nub $ fromMaybe [] (Map.lookup k m))
    in
      case next of
        []  -> r'
        _   -> go (n + 1) next r'
