module Y2026.D04 (solutions) where

import Data.List (sortOn)

solutions :: [IO ()]
solutions = [s]

s :: IO ()
s = getContents >>= print . sum . fmap (length . fill) . lines

fill :: String -> String
fill pat = go "" pat
  where
  go cand []
    = cand
  go cand t
    | match cand t
    = cand
  go cand ('?':t)
    = head $ sortOn length $ fmap (\c -> go (cand <> [c]) t) "roygbv"
  go cand (h:t)
    = go (cand <> [h]) t

match :: String -> String -> Bool
match []   _        = False
match cand template = go (cycle cand) template
  where
  go _       []                               = True
  go (fh:ft) (th:tt) | th == '?' || th == fh  = go ft tt
  go _       _                                = False
