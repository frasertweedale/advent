module Y2026.D01 (solutions) where

import Data.List (sort)
import Data.Tuple (swap)

import qualified Util.Map as Map

solutions :: [IO ()]
solutions = [s]

s :: IO ()
s = getContents >>= print . go . lines

go =
  (product :: [Int] -> Int)
  . fmap (read . snd)
  . take 3
  . reverse
  . sort
  . fmap swap
  . Map.toList
  . foldr (\k m -> Map.insertWith (+) k (1 :: Int) m) Map.empty
