{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# OPTIONS_GHC -Wno-x-partial #-}

module Y2026.D06 (solutions) where

import Data.List (intersect, nub)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromJust, fromMaybe)

import Util.Map as Map
import Util.Parser

solutions :: [IO ()]
solutions = [s findCenter', s findCoords]

parse :: String -> (Int, NonEmpty Int)
parse = fst . fromJust . runParser p
  where
  p = (,) <$> int <* char '-' <*> int `sepBy` char ','

s :: (Map Int [Int] -> String) -> IO ()
s f =
  putStrLn
  . f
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
findCenter' :: Map Int [Int] -> String
findCenter' = show . findCenter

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

-- | Approach:
--
-- 1. Find a corner (don't matter which)
-- 2. Walk the edges of the grid, away from the corner,
--    to determine two grid-edge paths
-- 3. For nodes 2026 and one of {1,2,3}, calculate distances and
--    find the min distance to any of the nodes on each grid-edge.
--    (dx,dy)[{1,2,3}->edge] and (dx,dy)[2026->edge) let's us work
--    out (dx,dy)[{1,2,3}->2026].
-- 4. Use known location of {1,2,3} and (dx,dy)[{1,2,3}->2026] to
--    calculate candidate location of node 2026.  We don't know the
--    rotations or flips, so we don't know whether we have
--    (±dx,±dy) or (±dy,±dx), so generate /candidate/ locations
--    based on the all possibilities of direction and rotation
--    (8 per {1,2,3}).
-- 5. Intersect the candidates to find node 2026 location.
--    Two known locations are sufficient; we don't need all 3.
--
findCoords :: Map Int [Int] -> String
findCoords m = show x2026 <> "," <> show y2026
  where
    locs = [(1, (47,30)), (2, (29,59)), (3, (56,35))]
    dists2026 = distances m 2026

    -- 1. find corner
    corners = filter ((== 2) . length . snd) $ Map.toList m
    (corner0, [next1,next2]) = head corners

    -- 2. walk two edges
    edge0 = edgeWalk next1 [corner0]
    edge1 = edgeWalk next2 [corner0]

    -- 3. find shortest distances to edges
    edgeDist dists edge = minimum $ fromJust . flip Map.lookup dists <$> edge

    d_2026_edge0 = edgeDist dists2026 edge0
    d_2026_edge1 = edgeDist dists2026 edge1

    -- 4. Generate candidate locations based on relative distance.
    --    There are 8 possibilities: (±dx,±dy) or (±dy,±dx)
    cands (k, (x,y)) =
      let
        dists = distances m k
        d0 = abs $ edgeDist dists edge0 - d_2026_edge0
        d1 = abs $ edgeDist dists edge1 - d_2026_edge1
      in
        [ (x - d0, y - d1), (x - d0, y + d1), (x + d0, y - d1), (x + d0, y + d1)
        , (x - d1, y - d0), (x - d1, y + d0), (x + d1, y - d0), (x + d1, y + d0) ]

    -- 5. Intersect candidates.  Should be exactly 1, which is the location.
    [(x2026,y2026)] = foldr1 intersect $ fmap cands $ [head locs, last locs]

    -- | Walk along an edge, until we hit a corner
    edgeWalk cur r
      | cur `elem` fmap fst corners = r'
      | otherwise                   = edgeWalk next r'
      where
        r' = cur:r
        [next] =
          -- only visit neighbours on an edge (< 4 adj)
          filter ((< 4) . length . fromMaybe [] . flip Map.lookup m)
          -- don't visit neighbours we've already seen
          $ filter (`notElem` r')
          $ fromMaybe [] (Map.lookup cur m)
