module Y2026.D05 (solutions) where

import Data.List
import Data.Maybe (fromJust)

import Util.Parser

solutions :: [IO ()]
solutions = [s]

data Op
  = NoOp
  | Push Int
  | Mul Int
  | Div Int
  | Subst Int Int
  | Oct
  | Bksp
  deriving (Show)

applyOp :: Op -> Int -> Int
applyOp = \case
  NoOp        -> id
  Push d      -> \n -> n * 10 + d
  Mul m       -> (* m)
  Div m       -> (`div` m)
  Subst d d'  -> replaceDigit d d'
  Oct         -> toOct
  Bksp        -> (`div` 10)

s :: IO ()
s =
  print
  . sum
  . nub
  . fmap (\(op1,op2,op3) -> (applyOp op3 . applyOp op2 . applyOp op1 $ 0))
  . (\l -> let l' = NoOp:l in (,,) <$> l' <*> l' <*> l')
  . fmap parse . words
  =<< getContents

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
