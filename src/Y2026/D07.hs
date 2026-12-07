module Y2026.D07 (solutions) where

import Data.Char (isUpper)
import Data.Maybe (fromJust)

import Util.Map as Map
import Util.Parser

solutions :: [IO ()]
solutions = [s]

s :: IO ()
s =
  (\(x,y) -> putStrLn $ show x <> "," <> show y)
  . go "SHOVEL"
  . Map.fromList
  . fmap parse . lines
  =<< getContents
  where
    parse = fst . fromJust . runParser parseInstruction

go :: String -> Map String Instruction -> (Int,Int)
go k m = case fromJust (Map.lookup k m) of
  Abs x y       -> (x, y)
  Rel dx dy k0  -> (\(x0, y0) -> (x0 + dx, y0 + dy)) (go k0 m)
  Mid k1 k2     ->
    let (x1, y1) = go k1 m ; (x2, y2) = go k2 m
    in ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

data Instruction
  = Abs Int Int
  | Rel Int Int String
  | Mid String String
  deriving (Show)

parseInstruction :: Parser (String, Instruction)
parseInstruction =
  (,) <$> label <* string " is " <*> instr <* endOfInput
  where
    label = many (satisfy isUpper)
    instr =
      Abs <$ string "at " <*> int <* char ',' <*> int
      <|> Rel <$> offset <* char ',' <*> offset <* string " from " <*> label
      <|> Mid <$ string "between " <*> label <* string " and " <*> label
    offset =
      negate <$ char '-' <*> int
      <|> char '+' *> int

