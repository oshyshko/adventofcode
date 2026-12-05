module Y26.D04 where

import Imports
import Util

solve1, solve2 :: String -> Int
solve1 = sum . map mask . lines
solve2 = mask . intercalate "" . lines

mask :: String -> Int
mask s =
    [1..length s]
    & map tryMask
    & asum
    & fmap length
    & fromMaybe 0
  where
    tryMask :: Int -> Maybe String
    tryMask x =
        let r = x - length s `rem` x
            pad = if x == r then [] else replicate r '?'
        in s ++ pad & chunksOf x & fold1M (zipWithM f)

f :: Char -> Char -> Maybe Char
f  x  '?'   = Just x
f '?'  y    = Just y
f  x   y    = if x == y then Just x else Nothing
