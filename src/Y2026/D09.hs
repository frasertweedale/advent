module Y2026.D09 (solutions) where

import Data.List (intersect)

import Util.Map as Map

solutions :: [IO ()]
solutions = [f]

f :: IO ()
f =
  print . dur
  . resolve
  . foldr
      (\(y,l) m -> foldr (\(x,c) -> Map.insert (y,x) (toCell c)) m (zip [0..] l))
      Map.empty
  . zip [0..] . lines
  =<< getContents

dur :: Map (Int,Int) Cell -> Int
dur = sum . fmap cellDur . Map.toList
  where
  cellDur ((y,x), c) = baseDur c * (1 + y + x * 1000)

baseDur :: Cell -> Int
baseDur c = case c of
  Obstruction -> 0
  Damaged     -> 0
  UD          -> 2
  LR          -> 3
  RD          -> 5
  LD          -> 7
  RU          -> 11
  LU          -> 13

resolve :: Map (Int,Int) Cell -> Map (Int,Int) Cell
resolve m
  | null new  = m
  | otherwise = resolve (foldr (uncurry Map.insert) m new)
  where
    new = resolvePass m

data Vibe = Yeah | Nah | Hmm
  deriving (Eq, Show)

-- | Single pass of the resolve algorithm.  Return updates.
--
resolvePass :: Map (Int, Int) Cell -> [((Int,Int), Cell)]
resolvePass m = foldMap step $ Map.toList m
  where
    step (loc, c) = case (c, candidates m loc) of
      (Damaged, l@[_])  -> (loc,) <$> l
      _                 -> []

-- | Find what the given cell could be by examining its neighbours
--
-- The actual value of the given cell is disregarded.
--
candidates :: Map (Int,Int) Cell -> (Int,Int) -> [Cell]
candidates m (y,x) = foldr1 intersect [u, d, l, r]
  where
    ok
      :: [Cell]       -- ^ cells that are valid connected neighbours
      -> [Cell]       -- ^ types that this cell could be if connected to neighbour
      -> Maybe Cell   -- ^ the neighbour (or Nothing if at edge)
      -> [Cell]       -- ^ the types that this cell could be
    allCands = [UD, LU, RU, LD, RD, LR]
    ok valid cands look = case look of
      Nothing           -> cands'  -- same as obstruction
      Just Obstruction  -> cands'
      Just Damaged      -> allCands
      Just c            -> if c `elem` valid then cands else cands'
      where
        cands' = filter (`notElem` cands) allCands

    u = ok [UD, LD, RD] [UD, LU, RU] $ Map.lookup (y - 1, x    ) m
    d = ok [UD, LU, RU] [UD, LD, RD] $ Map.lookup (y + 1, x    ) m
    l = ok [LR, RU, RD] [LR, LU, LD] $ Map.lookup (y,     x - 1) m
    r = ok [LR, LU, LD] [LR, RU, RD] $ Map.lookup (y,     x + 1) m


data Cell
  = Obstruction
  | Damaged
  | UD
  | LR
  | LU
  | LD
  | RU
  | RD
  deriving (Eq, Show)

toCell :: Char -> Cell
toCell c = case c of
  '#' -> Obstruction
  '.' -> Damaged
  '|' -> UD
  '-' -> LR
  'F' -> RD
  '7' -> LD
  'L' -> RU
  'J' -> LU
  _   -> error "invalid character in input"

showBoard :: Map (Int,Int) Cell -> String
showBoard m =
  let
    w = maximum (snd <$> Map.keys m) + 1
    s = printCell . snd <$> Map.toList m
  in
    unlines $ chunk w s

printCell :: Cell -> Char
printCell c = case c of
  Obstruction -> '#'
  Damaged     -> '.'
  UD          -> '|'
  LR          -> '-'
  RD          -> 'F'
  LD          -> '7'
  RU          -> 'L'
  LU          -> 'J'

chunk :: Int -> String -> [String]
chunk n s = case s of
  [] -> []
  _  -> take n s : chunk n (drop n s)
