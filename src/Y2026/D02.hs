module Y2026.D02 (solutions) where

solutions :: [IO ()]
solutions = [s]

s :: IO ()
s = getContents >>= print . go

alphabet :: [Char]
alphabet = "roygbv"

tape :: [(Int, Char)]
tape = zip [0..] (cycle alphabet)

go = id
  fst
  . head
  . foldl' (\z c -> dropWhile ((/= c) . snd) (drop 1 z)) tape
  . filter (`elem` alphabet)
