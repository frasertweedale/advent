module Y2026.D08 (solutions) where

import Data.Foldable (for_)
import Data.Char (isSpace)
import Data.Maybe (fromJust)

import Foreign.Ptr
import Foreign.Storable
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Internal as B

import Util.Parser

solutions :: [IO ()]
solutions =   [f 0, f 100000000000000]

{-

Approach: Due to arithmetic progression and how the next
chunk is selected from the existing data, we only need to
populate ~ @2 * sqrt (2 * n)@ of the string.  We then
sample the relevant "windows" on the constructed string
to build the result string.

For efficiency, we must build the ByteString using raw
memory operations.

-}

f :: Int -> IO ()
f n = do
  input <- getContents
  let
    (seed, off, len) = fst . fromJust $ runParser parse input
    off' = n + off

  filled <- fill (off' + len) seed
  C.putStrLn $ sample seed off' len filled

  where
    parse =
      (,,)
      <$> (string "Seed: " *> many (satisfy (not . isSpace)) <* char '\n')
      <*> (string "Password start: " *> int <* char '\n')
      <*> (string "Password length: " *> int <* char '\n')

-- | Length of /expanded/ string at a given number of steps
--
lengthForSteps :: String -> Int -> Int
lengthForSteps seed i = i * (i + 1) `div` 2 + length seed

-- | Number of steps required to achieve a given /expanded/ length
--
nSteps :: Int -> String -> Int
nSteps limit seed =
  let
    go z | lengthForSteps seed z >= limit = z
         | otherwise                      = go (z + 1)
  in
    go 0

fill :: Int -> String -> IO B.ByteString
fill limit seed = B.create bufferLen $ \ptr -> do
  for_ (zip [0..] seed) (\(i,c) -> poke (ptr `plusPtr` i) (B.c2w c))

  for_ [1..steps] $ \i -> do
    let n = lengthForSteps seed (i - 1) -- current length
    B.c_reverse (ptr `plusPtr` n) (ptr `plusPtr` (i - 1)) (fromIntegral i)

  where
    -- minimum width containing windows for reading password
    w = nSteps limit seed * 2 - 1

    -- num steps required to generate all windows
    steps = nSteps w seed

    -- length of buffer needed to contain all windows
    bufferLen = lengthForSteps seed steps



sample :: String -> Int -> Int -> B.ByteString -> B.ByteString
sample seed off len s = foldMap r [0..nSteps (off + len) seed]
  where
    window 0 = B.take (length seed) s
    window i = B.reverse . B.take i . B.drop (i - 1) $ s

    r :: Int -> B.ByteString
    r i | n' < off
        = mempty
        | n' >= off + len
        = B.take (min len (off - 1 + len - (n' - i))) . B.drop (i - (n' - (off - 1))) $ window i
        | otherwise
        = B.drop (i - (n' - (off - 1))) $ window i
        where
          n' = lengthForSteps seed i
