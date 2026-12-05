module Y2026.D04 (solutions) where

import Data.List (nub, uncons)
import Data.Maybe (catMaybes)

solutions :: [IO ()]
solutions = [s id, s (pure . concat)]

s :: ([String] -> [String]) -> IO ()
s f = getContents >>= print . sum . fmap instructionSize . f . lines

chunk :: Int -> [a] -> [[a]]
chunk _ [] = []
chunk n xs = take n xs : chunk n (drop n xs)

instructionSize :: String -> Int
instructionSize s = go 1
  where
  go n
    | checkChunks (chunk n s)
    = n
    | otherwise
    = go (n + 1)

checkChunks :: [String] -> Bool
checkChunks chunks | all null chunks = True
checkChunks chunks =
  let
    (hs, ts) = unzip . catMaybes $ fmap uncons chunks
  in
    length (nub (filter (/= '?') hs)) <= 1
    && checkChunks ts
