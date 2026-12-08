module Y2026.D08 (solutions) where

import Data.Char (isSpace)
import Data.Maybe (fromJust)

import Util.Parser

solutions :: [IO ()]
solutions = [f]

f :: IO ()
f = do
  input <- getContents
  let (seed, off, len) = fst . fromJust $ runParser parse input
  putStrLn $ take len . drop (off - 1) $ expand 1 seed
  where
    parse =
      (,,)
      <$> (string "Seed: " *> many (satisfy (not . isSpace)) <* char '\n')
      <*> (string "Password start: " *> int <* char '\n')
      <*> (string "Password length: " *> int <* char '\n')

expand :: Int -> String -> String
expand _ "" = ""  -- can't happen
expand n s@(h:t) =
  let
    sub = take n s
  in
    h : expand (n + 1) (t <> reverse sub)
