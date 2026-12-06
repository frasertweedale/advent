module Y2026.D05 (solutions) where

import Data.Maybe (fromJust)

import Util.Map as Map
import Util.Parser

solutions :: [IO ()]
solutions = [s (< 3), s (const True)]

data Op
  = Push Int
  | Mul Int
  | Div Int
  | Subst Int Int
  | Oct
  | Bksp
  deriving (Show)

applyOp :: Op -> Int -> Int
applyOp = \case
  Push d      -> \n -> n * 10 + d
  Mul m       -> (* m)
  Div m       -> (`div` m)
  Subst d d'  -> replaceDigit d d'
  Oct         -> toOct
  Bksp        -> (`div` 10)

s :: (Int -> Bool) -> IO ()
s test =
  print
  . sum
  . Map.keys
  . go test 0 (Map.insert 0 () Map.empty)
  . fmap parse . words
  =<< getContents

go :: (Int -> Bool) -> Int -> Map Int () -> [Op] -> Map Int ()
go test i m _ | not (test i) = m
go test i m ops
  | all (`member` m) newKeys
  = m
  | otherwise
  = go test (i + 1) (foldr (\k -> Map.insert k ()) m newKeys) ops
  where
    newKeys = filter (< 10000) $ fmap applyOp ops <*> Map.keys m


parse :: String -> Op
parse = fst . fromJust . runParser (char '[' *> parseOp <* char ']')
  where
  parseOp =
    liftA2 Subst (int <* string "->") int
    <|> Push <$> int
    <|> Mul <$ char '*' <*> int
    <|> Div <$ char '/' <*> int
    <|> Oct <$ string "oct"
    <|> Bksp <$ string "bksp"

replaceDigit :: Int -> Int -> Int -> Int
replaceDigit d d' n
  | r == 0    = n0'
  | otherwise = replaceDigit d d' r * 10 + n0'
  where
    (r, n0) = n `divMod` 10
    n0' | n0 == d   = d'
        | otherwise = n0

toOct :: Int -> Int
toOct 0 = 0
toOct n =
  let (m, r) = n `divMod` 8
  in r + 10 * toOct m
