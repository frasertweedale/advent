module Y2026.D01 (solutions) where

import Data.List (sort)
import Data.Tuple (swap)

import qualified Util.Map as Map

solutions :: [IO ()]
solutions = [s Desc, s Asc]

data SortOrder = Asc | Desc

s :: SortOrder -> IO ()
s order = getContents >>= print . go order . lines

go order =
  (product :: [Int] -> Int)
  . fmap (read . snd)
  . take 3
  . (case order of Asc -> id ; Desc -> reverse)
  . sort
  . fmap swap
  . Map.toList
  . foldr (\k m -> Map.insertWith (+) k (1 :: Int) m) Map.empty
