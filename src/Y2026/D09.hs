module Y2026.D09 (solutions) where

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
    step (loc@(y,x), v) = case v of
      Damaged ->
        let
          ok :: [Cell] -> Maybe Cell -> Vibe
          ok valid = maybe Nah vibeCheck
            where
              vibeCheck Damaged             = Hmm
              vibeCheck c | c `elem` valid  = Yeah
              vibeCheck _                   = Nah

          u = ok [UD, LD, RD] $ Map.lookup (y - 1, x    ) m
          d = ok [UD, LU, RU] $ Map.lookup (y + 1, x    ) m
          l = ok [LR, RU, RD] $ Map.lookup (y,     x - 1) m
          r = ok [LR, LU, LD] $ Map.lookup (y,     x + 1) m
        in
          if length (filter (== Yeah) [u,d,l,r]) == 2
             || length (filter (== Nah) [u,d,l,r]) == 2
          then
            case (u, d, l, r) of
              (Yeah, Yeah, _,    _   ) -> [(loc, UD)]
              (_,    _,    Nah,  Nah ) -> [(loc, UD)]

              (Yeah, _,    Yeah, _   ) -> [(loc, LU)]
              (_,    Nah,  _,    Nah ) -> [(loc, LU)]

              (Yeah, _,    _,    Yeah) -> [(loc, RU)]
              (_,    Nah,  Nah,  _   ) -> [(loc, RU)]

              (_,    Yeah, Yeah, _   ) -> [(loc, LD)]
              (Nah,  _,    _,    Nah ) -> [(loc, LD)]

              (_,    Yeah, _,    Yeah) -> [(loc, RD)]
              (Nah,  _,    Nah,  _   ) -> [(loc, RD)]

              (_,    _,    Yeah, Yeah) -> [(loc, LR)]
              (Nah,  Nah,  _,    _   ) -> [(loc, LR)]

              _                           -> []
          else
            []

      _ -> []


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
