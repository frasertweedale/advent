module Y2026.D02 (solutions) where

import Data.List (sortOn)

solutions :: [IO ()]
solutions = [s id, s (sortOn sortValue)]

s :: (String -> String) -> IO ()
s f = getContents >>= print . go f

alphabet :: [Char]
alphabet = "roygbv"

tape :: [(Int, Char)]
tape = zip [0..] (cycle alphabet)

go f = id
  fst
  . head
  . foldl' (\z c -> dropWhile ((/= c) . snd) (drop 1 z)) tape
  . f
  . filter (`elem` alphabet)

-- The optimal order of instructions for max distance
-- is r*v*b*g*y*o*.
sortValue :: Char -> Int
sortValue c = case c of
  'r' -> 0
  'v' -> 1
  'b' -> 2
  'g' -> 3
  'y' -> 4
  'o' -> 5
  _   -> 6
